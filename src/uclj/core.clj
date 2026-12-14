(ns uclj.core
  (:gen-class)
  (:import [clojure.lang Gateway Var LazySeq]
           [java.lang Number]
           [java.io StringWriter]
           [java.util.concurrent.atomic AtomicReferenceArray]))

(set! *warn-on-reflection* true)

(def namespaces-to-require
  '[[clojure.core]
    [clojure.core.async :as async]
    [clojure.core.logic :as logic]
    [clojure.core.memoize :as memo]
    [clojure.core.cache :as cache]
                                        ;clojure.data
                                        ;clojure.datafy
    [clojure.data.csv :as csv]
    [clojure.data.json :as json]
    [clojure.data.priority-map :refer [priority-map]]
    [clojure.data.xml :as xml]
    [clojure.edn :as edn]
    [clojure.java.io :as io]
    [clojure.math.combinatorics :as combo]
    [clojure.pprint :as pprint :refer [pprint pp]]
    [clojure.set :as set]
    [clojure.spec.alpha]
    [clojure.stacktrace :as stacktrace]
    [clojure.string :as s]
    [clojure.test :refer [deftest testing is are]]
    [clojure.test.check :as check]
    [clojure.tools.cli :as cli]
    [clojure.tools.trace :as trace]
    [clojure.walk :as walk]
    [clojure.zip :as zip]])

(run! require namespaces-to-require)


;; Maps f over all elements of coll. Does not change type of collection.
(defn- map-coll [f coll]
  (into (empty coll) (map (if (map? coll) (fn [[a b]] [(f a) (f b)]) f)) coll))

;; resolves to class or nil or throws exception
(defn symbol->class [sym]
  (assert (symbol? sym))
  (doto (ns-resolve *ns* sym)
    (some-> (-> class? (assert (str "Cannot resolve to class " sym))))))

(declare seq->eval-node)
(defn- special-form? [s] (contains? (methods seq->eval-node) s))

(defn- add-env [&env sym]
  ;; to ensure content of &env will be symbol->LocalBinding mapping
  (assert (map? &env))
  (assert (symbol? sym) (str "Not symbol: " (pr-str sym) " of " (type sym)))
  (let [local-binding (Gateway/localBinding 0 sym nil false)]
    (assoc &env sym local-binding)))

(defn- macro? [sym]
  (when (symbol? sym)
    (when-let [r (resolve sym)]
      (.isMacro ^clojure.lang.Var r))))

(defn- expand-macro [&env [sym & args :as form]]
  (apply (resolve sym) form &env args))

(defn- macroexpand-1-code [&env exp]
  ; (println :env &env exp)
  (cond (and (seq? exp) (special-form? (first exp))) exp

        ;; (Type/staticmethod 1 2 3) -> (. Type staticmethod 1 2 3)
        (and (seq? exp)
             (symbol? (first exp))
             (namespace (first exp))
             (symbol->class (symbol (namespace (first exp)))))
        (list* '.
                (symbol (namespace (first exp)))
                (symbol (name (first exp)))
                (next exp))

        ;; (.method x 1 2 3) -> (. x method 1 2 3)
        (and (seq? exp)
             (symbol? (first exp))
             (.startsWith (name (first exp)) ".")
             (not (#{"." ".."} (name (first exp)))))
        (list* '.
                (second exp)
                (symbol (namespace (first exp)) (.substring (name (first exp)) 1))
                (nnext exp))

        ;; (ctor. 1 2 3) -> (new ctor 1 2 3)
        (and (seq? exp)
             (symbol? (first exp))
             (.endsWith (name (first exp)) ".")
             (not (#{"." ".."} (name (first exp)))))
        (list* 'new
                (symbol (namespace (first exp))
                        (.substring (name (first exp)) 0 (dec (count (name (first exp))))))
                (next exp))

        (and (seq? exp) (macro? (first exp)))        (expand-macro &env exp)
        :else                                        exp))

(defn- macroexpand-code [&env exp]
  (let [e (macroexpand-1-code &env exp)]
    (if (identical? e exp)
      exp
      (recur &env e))))

;; return seq of (fn-name ([args*] bodies*)+)
(defn- parsed-fn [[_ & bodies]]
  (let [fname (when (symbol? (first bodies)) (first bodies))
        bodies (if fname (next bodies) bodies)
        bodies (if (vector? (first bodies)) (list bodies) bodies)]
    (cons fname bodies)))

(defn macroexpand-all-code [exp]
  ((fn iter [&env exp]
     (let [expanded (macroexpand-code &env exp)]
       (cond
         (seq? expanded)
         (case (first expanded)
           quote expanded

           letfn*
           (let [&env (reduce add-env &env (take-nth 2 (second expanded)))]
             (map (partial iter &env) expanded))

           def
           (list* 'def (with-meta (second expanded) (iter &env (meta (second expanded))))
                       (map (partial iter &env) (nnext expanded)))

           (loop* let*)
           (let [_ (assert (vector? (second expanded)))
                 [bindings-vec &env]
                 (reduce (fn r [[bindings-vec &env] [k v]]
                           (assert (map? &env))
                           [(conj bindings-vec k (iter &env v))
                            (add-env &env k)])
                         [[] &env]
                         (partition 2 (second expanded)))]
             (list* (first expanded)
                    bindings-vec
                    (map (partial iter &env) (nnext expanded))))

           fn*
           (let [[fname & bodies] (parsed-fn expanded)
                 &env             (if fname (add-env &env fname) &env)]
             (with-meta
               (concat '[fn*]
                     (when fname [fname])
                     (for [[args & bodies] bodies
                           :let [&env (reduce add-env &env args)]]
                       (list* args (map (partial iter &env) bodies))))
               (meta exp)))

           ;; else
           (with-meta (map (partial iter &env) expanded) (meta exp)))

         (or (vector? expanded) (set? expanded) (map? expanded))
         (map-coll #(iter &env %) expanded)

         :else ;; scalars
         expanded)))
   {} exp))

(definterface EvalNode
  (evalme [^"[Ljava.lang.Object;" bindings]))

(defmacro evalme [node bindings]
  (with-meta `(.evalme ~(vary-meta node assoc :tag `EvalNode) ~bindings) (meta &form)))

(def ^java.util.Map exception-stack (java.util.Collections/synchronizedMap (new java.util.WeakHashMap)))

(defmacro with-err-report [loc expr]
  `(try ~expr
     (catch Throwable t#
       (when-let [loc# ~loc]
         (.compute exception-stack t# (reify java.util.function.BiFunction (apply [_# _# v#] (cons loc# v#)))))
       (throw t#))))

(defmacro gen-eval-node
  ([m body] `(with-meta (gen-eval-node ~body) ~m))
  ([body] `(reify EvalNode (evalme [_ ~'&b] (let [~(quote #^objects &b) ~'&b] ~body)))))

(declare ->eval-node)

;; &a is a hash-map of identity-symbol to index in local bindings.
(defmulti seq->eval-node (fn [iden->idx recur-indices form] (first form))
                         :default ::default)

;; return list of lists
(defn- var->arglists [v]
  (assert (var? v))
  (when (fn? @v)
    (seq (for [args (:arglists (meta v))]
           (if (= '& (last (butlast args)))
             (concat (repeatedly (- (count args) 2) gensym) '[& variadic])
             (repeatedly (count args) gensym))))))

(def custom-var-impls (atom {}))
(defmacro custom-var! [v val] `(swap! custom-var-impls assoc ~v ~val))

(custom-var! #'clojure.core/load-reader
  (fn [rdr]
    (with-open [rdr (new clojure.lang.LineNumberingPushbackReader rdr)]
      (->> (repeatedly #(read {:eof ::eof} rdr))
           (take-while (partial not= ::eof))
           (map (@custom-var-impls #'clojure.core/eval))
           (last)))))

(custom-var! #'clojure.core/load-file
  (fn [fname]
    (binding [*file* fname]
      ((@custom-var-impls #'clojure.core/load-reader) (io/reader (io/file fname))))))

(custom-var! #'clojure.core/load
  (fn [& bodies] (throw (new RuntimeException "UCLJ does not yet support clojure.core/load!")))
  #_(fn [& paths]
    (doseq [^String path paths]
      (let [root-resource (fn [lib] (str \/ (.. (name lib) (replace \- \_) (replace \. \/))))
            root-directory (fn [lib] (let [d (root-resource lib)] (subs d 0 (.lastIndexOf (str d) "/"))))
            ^String path (if (.startsWith path "/")
                            path
                            (str (root-directory (ns-name *ns*)) \/ path))
            res (or (io/resource (str path ".clj")) (io/resource (str path ".cljc")))]
        (assert res "No resource found!")
        ((@custom-var-impls #'clojure.core/load-reader) (io/reader res))))))

(custom-var! #'clojure.core/compile
  (fn [_] (throw (new RuntimeException "UCLJ does not support clojure.core/compile!"))))

(custom-var! #'clojure.core/load-string
  (fn [s] ((@custom-var-impls #'clojure.core/load-reader) (java.io.StringReader. s))))

;; Due to the closed-world assumption, we cannot instantiate array of any types.
(custom-var! #'clojure.core/into-array
  (fn ([xs]   (dorun xs) (try (into-array xs)   (catch IllegalArgumentException _ (into-array Object xs))))
      ([x xs] (dorun xs) (try (into-array x xs) (catch IllegalArgumentException _ (into-array Object xs))))))

(declare var-set-reset!)
(custom-var! #'clojure.core/in-ns
  (fn [new-ns]
    (alter-meta! (var *ns*) assoc :dynamic true)
    (var-set-reset! (var *ns*) (create-ns new-ns))))

;; Emits a clojure (let[]) expression in which values in let-vals are bound to new local vars
;; and body is result of calling body-fn with the generated var names.
(defn- gen-let-form [let-vals body-fn]
  (assert (seq? let-vals))
  (let [let-vars (repeatedly (count let-vals) gensym)]
    (list 'let*
          (vec (interleave let-vars let-vals))
          (apply body-fn let-vars))))

(defn- invoke-node [form-meta f args]
  (let [[a1 a2 a3 a4 a5 a6 a7 a8 a9 a10 a11 a12 a13 a14 a15] args]
    #eval `(case (count ~'args)
             ~@(let [a-symbol #(symbol (str 'a %))]
                 (mapcat seq (for [i (range 16)]
                               [i (list 'gen-eval-node
                                        (gen-let-form (cons (with-meta '(evalme f &b) {:tag 'clojure.lang.IFn}) (for [j (range 1 (inc i))] (list 'evalme (a-symbol j) '&b)))
                                                      (fn [f & as] (list 'with-err-report 'form-meta (list* '.invoke f as)))))])))
             ;; else
             (gen-eval-node (apply (evalme ~'f ~'&b) (mapv (fn [e#] (evalme e# ~'&b)) ~'args))))))

;; invocation of core functions is inlined for all arities
(def clojure-core-inlined-fns
  #eval `(hash-map
          ~@(mapcat seq
                    (for [ns    namespaces-to-require
                          :let  [ns (if (vector? ns) (first ns) ns)]
                          v     (vals (ns-publics ns))
                          :when (not (#{#'clojure.core/aget #'clojure.core/aclone ;; suppress reflection warning
                                        #'clojure.core/alength #'clojure.core/aset} v))
                          :when (not (@custom-var-impls v))
                          :when (not (:macro (meta v)))
                          :let [arglists (var->arglists v)
                                +meta    (gensym)] ;; symbol will reference metadata of original form
                          :when arglists]
                      [v (list* 'fn*
                                (symbol (str (name (symbol v)) "-inlined"))
                                (for [args arglists]
                                  (if (= 'variadic (last args))
                                    ;; variadic: invoke directly with the actual number of arguments instead of apply
                                    (list (vec (cons +meta args)) (list 'invoke-node +meta (list 'gen-eval-node (symbol v))
                                                                        (list* 'clojure.core/list* (concat (butlast (butlast args)) [(last args)]))))
                                    (list (vec (cons +meta args)) (list 'gen-eval-node
                                                                        (gen-let-form (for [a args] (list 'evalme a '&b))
                                                                                      (fn [& arg-forms] (list 'with-err-report +meta (list* (symbol v) arg-forms)))))))))]))))

(defmethod seq->eval-node ::default seq-eval-call [&a _ s]
  (if (empty? s)
    (gen-eval-node ())
    (let [[f & args :as f+arglists] (map (partial ->eval-node &a nil) s)
          form-meta (::source-meta (meta s))
          form-meta (when form-meta (assoc form-meta :file *file*))]
      (dorun args)
      (if-let [call-factory (clojure-core-inlined-fns (::var (meta f)))]
        (apply call-factory form-meta args)
        (invoke-node form-meta f args)))))

(defn- constant-node [value] (gen-eval-node {::constant? true} value))

(defmethod seq->eval-node 'quote seq-eval-quote [_ _ [_ quoted]] (constant-node quoted))

(defmethod seq->eval-node 'if seq-eval-if [&a recur-indices [_ condition then else-form]]
  (let [condition (->eval-node &a recur-indices condition)
        then      (->eval-node &a recur-indices then)
        else      (->eval-node &a recur-indices else-form)]
    (if (some? else-form) ;; shortcut: if else branch is missing then no need to call
      (gen-eval-node (if (evalme condition &b) (evalme then &b) (evalme else &b)))
      (gen-eval-node (if (evalme condition &b) (evalme then &b))))))

(defmethod seq->eval-node 'def seq-eval-def [&a _ [_ def-name & def-bodies]]
  (let [[docstring def-value] (if (= 2 (count def-bodies))
                                def-bodies
                                [nil (first def-bodies)])
        var-object ^clojure.lang.Var (intern *ns* def-name)
        value-node (->eval-node &a nil def-value)
        var-meta   (if docstring (assoc (meta def-name) :doc docstring) (meta def-name))
        meta-nodes (map-coll #(->eval-node &a nil %) var-meta)]
    (gen-eval-node
     (let [m (map-coll #(evalme % &b) meta-nodes)]
       (.setMeta var-object m)
       (when (:dynamic m)
         (.setDynamic var-object))
       (when (not-empty def-bodies)
         (.bindRoot var-object (evalme value-node &b)))
       var-object))))

(defmethod seq->eval-node 'case* seq-eval-case
  [&a recur-indices [_ value shift mask default-value imap _switch-type _mode skip-check]]
  ;; (case* ~ge ~shift ~mask ~default ~imap ~switch-type :int)
  ;; switch-type: sparse vs compact
  ;; mode: ints hashes identity
  ;; - ints: if all keys are integers between MIN and MAX values
  ;; - hash-identity: if all keys are keywords
  ;; - hash-equiv: objects
  (let [imap (zipmap (keys imap)
                     (for [[h branch] (vals imap)]
                       [h (->eval-node &a recur-indices branch)]))
        default-value (->eval-node &a recur-indices default-value)
        value-node    (->eval-node &a recur-indices value)]
    (gen-eval-node
     (let [ev (evalme value-node &b)
           eh (clojure.lang.Util/hash ev)
           th (if (zero? mask) eh (bit-and (bit-shift-right eh shift) mask))]
       (if-let [[h branch] (get imap th)]
         (if (and skip-check (not (skip-check th)))
           (if (= eh h)
             (evalme branch &b)
             (evalme default-value &b))
           (evalme branch &b))
         (evalme default-value &b))))))

(defmethod seq->eval-node 'do seq-eval-do [iden->idx recur-indices [_ & bodies]]
  (let [bodies (concat (map (partial ->eval-node iden->idx nil) (butlast bodies))
                       (list (->eval-node iden->idx recur-indices (last bodies))))
        [b1 b2 b3 b4 b5 b6 b7 b8 b9] bodies]
    #eval `(case (count ~'bodies)
             1 (first ~'bodies)
             ~@(let [b-symbol #(symbol (str 'b %))]
                 (mapcat seq
                         (for [i (range 2 10)]
                           [i (list 'gen-eval-node
                                    (list* 'do (for [j (range 1 (inc i))]
                                                 (list 'evalme (b-symbol j) '&b))))])))
             ;; else
             (let [butlast-body# (doall (butlast ~'bodies))
                   last-body#    (last ~'bodies)]
               (gen-eval-node (do (doseq [x# butlast-body#] (evalme x# ~'&b))
                                  (evalme last-body# ~'&b)))))))


  ;; resolve class by name. put it in namespace. return class object
(defmethod seq->eval-node 'clojure.core/import* [_ _ [_ classname]]
  (assert (string? classname))
  (gen-eval-node
    (if-let [cls (symbol->class (symbol classname))]
      (doto cls (->> (.importClass *ns*))) ;; nincs hozzaadva :scream:
      (throw (new RuntimeException "Cannot import class.")))))

(defn- gen-fn-form [n fixed-body variadic-body]
  (let [as (vec (repeatedly n gensym))
        r  (gensym "rest")]
    `(fn ~@(for [i (range (inc n)) :let [ps (subvec as 0 i)]] `(~ps ~(fixed-body ps)))
         ([~@as & ~r] ~(variadic-body as r)))))

(defmethod seq->eval-node 'letfn* seq-eval-letfn [iden->idx recur-indices [_ bindings & bodies :as form]]
  (let [promises (for [[k f] (partition 2 bindings)]
                   [(-> k meta ::symbol-identity iden->idx int)
                    (->eval-node iden->idx nil f)])
        body-node (->eval-node iden->idx recur-indices (list* 'do bodies))]
    (gen-eval-node
     (let [vs (mapv (fn [[idx]]
                      (let [v (volatile! nil)]
                        (aset &b idx #eval (gen-fn-form 20
                                                        (fn [ps] `(.invoke ^clojure.lang.IFn @~'v ~@ps))
                                                        (fn [as r] `(apply @~'v ~@as ~r))))
                        v))
                    promises)]
       (doseq [[[idx node] v] (map vector promises vs)]
         (aset &b idx (vreset! v (evalme node &b))))
       (evalme body-node &b)))))

(defn- eval-fn-body [err-meta body-node invocation-array]
  (with-err-report err-meta
    (loop []
      (let [result (evalme body-node invocation-array)]
        (if (identical? ::recur result) (recur) result)))))

(defn- copy-enclosed! [^objects dst ^objects src ^ints idxs]
  (dotimes [i (alength idxs)]
    (aset dst i (aget src (aget idxs i))))
  dst)

(defn- frame-size [enclosed-array-size syms]
  (if syms (+ (count syms) enclosed-array-size) -1))

(defn- invoke-seq [fname ^objects enclosed arity->body-node arity->symbols required args]
  (let [n (clojure.lang.RT/boundedLength (seq args) (apply max 20 (or required 0) (keys (dissoc arity->body-node :variadic))))
        k (if (contains? arity->body-node n) n :variadic)
        _ (when (and (= :variadic k) (not (and required (<= required n))))
            (throw (clojure.lang.ArityException. n (str *ns* "/" (or fname "fn")))))
        args (if (= :variadic k) (concat (take required args) [(seq (drop required args))]) args)
        inv  (java.util.Arrays/copyOf enclosed (int (frame-size (alength enclosed) (arity->symbols k))))]
    (doseq [[i a] (map-indexed vector args)]
      (aset inv (+ (alength enclosed) i) a))
    (eval-fn-body {:fn (or fname "fn$anonymous") :ns *ns*} (arity->body-node k) inv)))

;; max-arity: [0-20]
(defmacro ^:private make-fn-body-upto-arity [max-arity fname symbol-used new-idx->old-idx arity->body-node arity->symbols-introduced required]
  (assert (and (integer? max-arity) (symbol? symbol-used)))
  (let [arities     (range (inc max-arity))
        body-syms   (mapv #(gensym (str "body" %)) arities)
        size-syms   (mapv #(gensym (str "size" %)) arities)
        [body-vararg size-vararg inv] (repeatedly 3 gensym)
        make-arity-body (fn [set-args args-form body-sym size-sym]
                          `(if (neg? ~size-sym)
                             (invoke-seq ~'fname ~'enclosed-array ~arity->body-node ~arity->symbols-introduced ~required ~args-form)
                             (let [~inv (java.util.Arrays/copyOf ~'enclosed-array ~size-sym)]
                                 ~@(map-indexed (fn [j arg] `(aset ~inv (+ ~j ~'enclosed-array-size) ~arg)) set-args)
                                 (eval-fn-body ~'err-meta ~body-sym ~inv))))]
    `(let [~'enclosed-array-size (int (if ~fname (inc (count ~symbol-used)) (count ~symbol-used)))
           ~body-vararg          (:variadic ~arity->body-node)
           ~size-vararg          (int (if (= ~required ~max-arity) (frame-size ~'enclosed-array-size (:variadic ~arity->symbols-introduced)) -1))
           ~'err-meta            {:fn (or ~fname "fn$anonymous") :ns *ns*}
           ~body-syms            (map ~arity->body-node (range))
           ~size-syms            (map (fn [k#] (frame-size ~'enclosed-array-size (~arity->symbols-introduced k#))) (range))
           ~@(mapcat (fn [s] [s `(int ~s)]) size-syms)]
       (gen-eval-node
         (let [~(with-meta 'enclosed-array {:tag 'objects}) (copy-enclosed! (object-array ~'enclosed-array-size) ~'&b ~new-idx->old-idx)]
           (doto ~(gen-fn-form max-arity
                               (fn [ps] (make-arity-body ps `(list ~@ps) (body-syms (count ps)) (size-syms (count ps))))
                               (fn [as r] (make-arity-body (conj as r) `(list* ~@as ~r) body-vararg size-vararg)))
             (cond->> ~fname (aset #^objects ~'enclosed-array (dec ~'enclosed-array-size)))))))))


(defn- make-fn-body [fname symbol-used arity->body-node arity->symbols-introduced iden->idx vararg-arity]
  (let [new-idx->old-idx (int-array (map iden->idx symbol-used))]
    #eval `(case (int (min 20 (apply max (or ~'vararg-arity 0) (keys (dissoc ~'arity->body-node :variadic)))))
             ~@(mapcat seq (for [i (range 21)]
                             [i (list 'do (list 'make-fn-body-upto-arity i 'fname 'symbol-used 'new-idx->old-idx 'arity->body-node 'arity->symbols-introduced 'vararg-arity))])))))

(defmethod seq->eval-node 'fn* seq-eval-fn [iden->idx recur-indices form]
  (assert (meta form))
  (let [[fname & bodies]          (parsed-fn form)
        symbol-used               (::symbol-used (meta form)) ;; set of all lexical bindings enclosed in the fn
        arity->def                (reduce (fn [m [args & bodies :as def]] (assoc m (if (some #{'&} args) :variadic (count args)) def)) {} bodies)
        arity->symbols-introduced (into {} (for [[k v] arity->def] [k (::fn-sym-introduced (meta v))]))
        vararg-arity              (when-let [[args] (arity->def :variadic)] (- (count args) 2))
        arity->body-node          (into {}
                                        (for [[arity [args & bodies :as def]] arity->def
                                              :let [iden->idx (zipmap (concat symbol-used
                                                                              (when-let [sym (::fn-sym-own (meta def))] [sym])
                                                                              (::fn-sym-introduced (meta def)))
                                                                      (range))
                                                    recur-indices (mapv iden->idx (::symbol-loop (meta def)))]]
                                          [arity (->eval-node iden->idx recur-indices (list* 'do bodies))]))
        meta-node                 (some->> (::meta-exp (meta form)) (->eval-node iden->idx nil))]
    (cond-> (make-fn-body fname symbol-used arity->body-node arity->symbols-introduced iden->idx vararg-arity)
      meta-node (-> (evalme &b) (with-meta (evalme meta-node &b)) (gen-eval-node)))))

(def ^:const max-let-bindings 32)

(defmethod seq->eval-node 'let* seq-eval-let [iden->idx recur-indices [_ bindings & bodies :as form]]
  (cond
    ;; can merge (let*) forms
    (and (= 1 (count bodies))
         (< (count bindings) (* 2 max-let-bindings))
         (seq? (first bodies)) (= 'let* (ffirst bodies)))
    (recur iden->idx recur-indices (list* 'let*
                                          (into bindings (second (first bodies)))
                                          (nnext (first bodies))))
    ;; it must have at most max-let-bindings binding vars
    (> (count bindings) (* 2 max-let-bindings))
    (recur iden->idx recur-indices
           (list 'let*
                 (vec (take (* 2 max-let-bindings) bindings))
                 (list* 'let*
                        (vec (drop (* 2 max-let-bindings) bindings))
                        bodies)))
    :else
    #eval `(let [[~@(for [i (range max-let-bindings)] [(symbol (str 'idx- i)) (symbol (str 'node- i))])]
                 (for [[k# v#] (partition 2 ~'bindings)]
                   [(int (~'iden->idx (::symbol-identity (meta k#))))
                    (->eval-node ~'iden->idx nil v#)])
                 ~'body-node (seq->eval-node ~'iden->idx ~'recur-indices (list* 'do ~'bodies))]
             (case (count ~'bindings)
               ~@(let [idx-symbols  (mapv #(symbol (str 'idx- %)) (range max-let-bindings))
                       node-symbols (mapv #(symbol (str 'node- %)) (range max-let-bindings))]
                   (mapcat seq
                           (for [i (range (inc max-let-bindings))]
                             [(* 2 i)
                              `(let [~@(mapcat (fn [s] [s `(int ~s)]) (take i idx-symbols))]
                                 (gen-eval-node
                                  (do ~@(for [i (range i)]
                                          `(aset ~'&b ~(idx-symbols i) (evalme ~(node-symbols i) ~'&b)))
                                      (evalme ~'body-node ~'&b))))])))))))

(def ^:const max-loop-bindings 24)
(defmethod seq->eval-node 'loop* seq-eval-loop [iden->idx _ [_ bindings & bodies :as def]]
  (assert (even? (count bindings)))
  (assert (vector? (::symbol-loop (meta def))))
  (assert (every? symbol? (::symbol-loop (meta def))))
  (let [bindings-nodes                  (for [[_ v] (partition 2 bindings)] (->eval-node iden->idx nil v))
        recur-indices                   (mapv iden->idx (::symbol-loop (meta def)))
        body-node                       (seq->eval-node iden->idx recur-indices (list* 'do bodies))]
    #eval `(case (count ~'bindings)
             ~@(let [idx-symbols  (mapv #(symbol (str 'idx %)) (range max-loop-bindings))
                     node-symbols (mapv #(symbol (str 'node %)) (range max-loop-bindings))]
                 (mapcat seq
                         (for [i (range (inc max-loop-bindings))]
                           [(* 2 i)
                            `(let [[~@(take i node-symbols)] ~'bindings-nodes
                                   [~@(take i idx-symbols)]  ~'recur-indices
                                   ~@(mapcat (fn [s] [s `(int ~s)]) (take i idx-symbols))]
                               (gen-eval-node
                                (do ~@(for [i (range i)]
                                        `(aset ~'&b ~(idx-symbols i) (evalme ~(node-symbols i) ~'&b)))
                                    (loop []
                                      (let [result# (evalme ~'body-node ~'&b)]
                                        (if (identical? ::recur result#)
                                          (recur)
                                          result#))))))]))))))

(defmethod seq->eval-node 'new seq-eval-new [&a recur-indices [_ class-name & args]]
  (let [clz (symbol->class class-name)
        _   (assert clz (str "Unexpected class name: " class-name))
        [arg0 :as args] (map (partial ->eval-node &a nil) args)]
    (case class-name
      ;; inline direct calls
      clojure.lang.LazySeq (gen-eval-node (new clojure.lang.LazySeq (evalme arg0 &b)))

      ;; else
      (gen-eval-node
       (let [args (for [a args] (evalme a &b))]
         (clojure.lang.Reflector/invokeConstructor clz (into-array Object args)))))))

(defmethod seq->eval-node 'recur seq-eval-recur [iden->idx recur-indices [_ & values]]
  (when-not recur-indices
    (throw (new UnsupportedOperationException "Can only recur from tail position")))
  (when-not (= (count recur-indices) (count values))
    (throw (new IllegalArgumentException (str "Mismatched argument count to recur, expected: " (count recur-indices) " args, got: " (count values)))))
  #eval `(case (count ~'recur-indices)
           ~@(let [node-symbols  (for [i (range)] (symbol (str 'node- i)))
                   index-symbols (for [i (range)] (symbol (str 'index i)))]
               (mapcat seq
                       (for [i (range max-loop-bindings)]
                         [i
                          `(let [[~@(take i node-symbols)]  (map (partial ->eval-node ~'iden->idx nil) ~'values)
                                 [~@(take i index-symbols)] ~'recur-indices
                                 ~@(mapcat (fn [s] [s `(int ~s)]) (take i index-symbols))]
                             (gen-eval-node
                              (let [~@(interleave (take i node-symbols) (for [n node-symbols] (list 'evalme n '&b)))]
                                ~@(map (partial list 'aset '&b) (take i index-symbols) (take i node-symbols))
                                ::recur)))])))))

(defmethod seq->eval-node 'throw [&a _ [_ e :as form]]
  (assert (= 2 (count form)))
  (assert (or (symbol? e) (seq? e)))
  (let [e (->eval-node &a nil e)]
    ;; TODO: mark exception as rethrown!
    (gen-eval-node (throw (evalme e &b)))))

(defmethod seq->eval-node 'var [&a _ [_ v]]
  (let [x (resolve v)]
    (assert x (str "Unable to resolve var: " (pr-str v) " in this context in ns " *ns*))
    (gen-eval-node x)))

(defmethod seq->eval-node '. [&a _ [_ target field & args]]
  (let [[field args] (if (seq? field) [(first field) (next field)] [field args])]
    (let [[arg1 arg2 :as args] (map (partial ->eval-node &a nil) args)]
      (if-let [target-class (cond (class? target) target
                                  (and (symbol? target) (class? (resolve target))) (resolve target))]
        ;; static invocation
        (gen-eval-node
         (clojure.lang.Reflector/invokeStaticMethod
          ^Class target-class
          (name field)
          ^objects (into-array Object (for [a args] (evalme a &b)))))

        ;; instance invocation
        (let [target (->eval-node &a nil target)]
          (case field
            nth ;; very common in let* forms
            (if arg2
              (gen-eval-node (nth (evalme target &b) (evalme arg1 &b) (evalme arg2 &b)))
              (gen-eval-node (nth (evalme target &b) (evalme arg1 &b))))

            equals
            (gen-eval-node (.equals ^Object (evalme target &b) (evalme arg1 &b)))

            ;; else
            (gen-eval-node
             (clojure.lang.Reflector/invokeInstanceMethod
              (evalme target &b) (name field) (into-array Object (for [a args] (evalme a &b)))))))))))

;; We need a way to hard reset a value bound to a Var object.
;; For some reason, Var.doSet works in the Clojure REPL but breaks when compiled with GraalVM.
;; And Var.doReset works only in GraalVM. So we choose to use one over another depending on environemnt.
(defn- var-set-reset! [^clojure.lang.Var v new-val]
  (try
    ;; works in Clojure REPL but breaks with GraalVM:
    (.doSet v new-val)
    (catch IllegalStateException _
      ;; runs in GraalVM but does nothing in REPL:
      (.doReset v new-val))))

;; Needed by (ns) forms.
(defmethod seq->eval-node 'clojure.core/with-loading-context [&a _ [_ & bodies]]
  (seq->eval-node &a nil (list* 'do bodies)))

(defmethod seq->eval-node 'try [iden->idx recur-indices [_ & xs]]
  (let [catch-clauses  (keep (fn [x] (when (and (seq? x) (= 'catch (first x)))
                                       [(resolve (nth x 1)) ;; type
                                        (-> (nth x 2) meta ::symbol-identity iden->idx)
                                        (->eval-node iden->idx recur-indices (list* 'do (nthrest x 2)))]))
                             xs)
        bodies         (remove (fn [x] (and (seq? x) ('#{finally catch} (first x)))) xs)
        body-node      (seq->eval-node iden->idx recur-indices (list* 'do bodies))
        finally-node (or (some (fn [x] (when (and (seq? x) (= 'finally (first x)))
                                         (->eval-node iden->idx nil (list* 'do (next x))))) xs)
                         (constant-node nil))]
    (gen-eval-node
     (try (evalme body-node &b)
          (catch Throwable t
            (if-let [[_ idx node] (some (fn [[c :as item]] (when (instance? c t) item)) catch-clauses)]
              (do (aset #^objects &b idx t)
                  (evalme node &b))
              (throw t)))
          (finally (evalme finally-node &b))))))

(defn sym->eval-node [iden->idx expr]
  (if-let [identity (::symbol-identity (meta expr))]
    (let [index (int (iden->idx identity))]
      (gen-eval-node (aget #^objects &b index)))
    (if (var? (resolve expr))
      (let [^clojure.lang.Var resolved-expr (resolve expr)]
        (cond (.isMacro resolved-expr)
              (throw (new RuntimeException (str "Can't take value of a macro: " resolved-expr)))
              (contains? @custom-var-impls resolved-expr)
              (let [custom-val (get @custom-var-impls resolved-expr)]
                (gen-eval-node custom-val))
              (and (bound? resolved-expr) (not (.isDynamic resolved-expr)))
              (let [expr-val @resolved-expr] (gen-eval-node {::var resolved-expr} expr-val))
              :else
              (gen-eval-node {::unbound-var resolved-expr} @resolved-expr))) ;; var was unbound at compile time so we need to deref in in runtime
      (if-let [parent (some-> expr namespace symbol resolve)]
        (if (class? parent)
          (gen-eval-node (clojure.lang.Reflector/getStaticField ^Class parent (name expr)))
          (throw (ex-info (str "Cannot access symbol! " expr) {:symbol expr})))
        (if (class? (resolve expr))
          (let [cls (resolve expr)] (gen-eval-node cls))
          (throw (ex-info (str "Cannot resolve symbol! " expr) {:symbol expr})))))))

(defn- constant-node? [node] (boolean (::constant? (meta node))))

(defn- coll->eval-node [fmap sym->iden expr]
  (let [elem-nodes (into [] (fmap (partial ->eval-node sym->iden nil)) expr)
        init       (empty expr)
        meta-node  (some->> (::meta-exp (meta expr)) (->eval-node sym->iden nil))]
    (cond
      meta-node
      (gen-eval-node (with-meta (into init (fmap #(evalme % &b)) elem-nodes)
                                (evalme meta-node &b)))

      (every? constant-node? (if (map? expr) (mapcat identity elem-nodes) elem-nodes))
      (constant-node (into init (fmap #(evalme % nil)) elem-nodes))

      :else
      (gen-eval-node (into init (fmap #(evalme % &b)) elem-nodes)))))

(defn ->eval-node [sym->iden recur-indices expr]
  (when recur-indices
    (assert (every? integer? recur-indices)))
  (cond (seq? expr)    (seq->eval-node sym->iden recur-indices expr)
        (map? expr)    (coll->eval-node #(map (fn [[a b]] [(% a) (% b)])) sym->iden expr)
        (set? expr)    (coll->eval-node map sym->iden expr)
        (vector? expr) (coll->eval-node map sym->iden expr)
        (symbol? expr) (sym->eval-node sym->iden expr)
        :else          (constant-node expr)))

;; Recursively walks macroexpanded code and adds meta information about var usage.
;; First arg: map from symbol to identity symbol.
;; The metadata of response will have these keys:
;;  ::symbol-introduced - (identity) vars in let bindings
;;  ::symbol-used - (identity) vars that are bound from outside of current context
;; For symbols: ::symbol-identity - the (identity) symbol that can be used for evaluating
(defmulti enhance-code (fn [sym->iden e] (if (seq? e) (first e) (type e))) :default ::default)

(defmethod enhance-code ::default [sym->iden v]
  (if (seq? v)
    ;; method calls
    (let [bodies (doall (for [b v] (enhance-code sym->iden b)))]
      (with-meta bodies {::symbol-used       (set (mapcat (comp ::symbol-used meta) bodies))
                         ::source-meta       (meta v)
                         ::symbol-introduced (set (mapcat (comp ::symbol-introduced meta) bodies))}))
    ;; scalar values: string, numbers, etc.
    v))

;; (defmethod enhance-code 'case* [sym->iden [_ value shift mask default-value imap switch-type mode skip-check]])

(defmethod enhance-code clojure.lang.Symbol [sym->iden s]
  (if-let [iden (sym->iden s)]
    (with-meta s {::symbol-identity iden, ::symbol-used #{iden}})
    s))

;; For vector, set, map: recursively run function on all elems and also on meta map.
(doseq [[t                               coll->elems          elems->coll]
        [[clojure.lang.IPersistentVector seq                  vec        ]
         [clojure.lang.IPersistentSet    seq                  set        ]
         [clojure.lang.IPersistentMap    (partial mapcat seq) (partial apply hash-map)]]]
  (defmethod enhance-code t [sym->iden coll]
    (let [enhanced-meta (enhance-code sym->iden (meta coll))
          elems         (for [c (coll->elems coll)] (enhance-code sym->iden c))]
      (with-meta (elems->coll elems)
        {::meta-exp          enhanced-meta
         ::symbol-used       (set/union (set (mapcat (comp ::symbol-used meta) elems))
                                        (::symbol-used (meta enhanced-meta)))
         ::symbol-introduced (set/union (set (mapcat (comp ::symbol-introduced meta) elems))
                                        (::symbol-introduced (meta enhanced-meta)))}))))

(doseq [t '[let* loop*]]
  (defmethod enhance-code t [sym->iden [form bindings & bodies]]
    (let [[sym->iden introduced-idents bindings]
          (reduce (fn [[sym->iden introduced-idents mapped-bindings] [k v]]
                    (let [key-iden (gensym)]
                      [(assoc sym->iden k key-iden)
                       (conj introduced-idents key-iden)
                       (conj mapped-bindings
                             (with-meta k {::symbol-identity key-iden})
                             (enhance-code sym->iden v))]))
                  [sym->iden #{} []]
                  (partition 2 bindings))
          bodies      (for [body bodies] (enhance-code sym->iden body))
          symbol-used (set (remove introduced-idents
                                   (mapcat (comp ::symbol-used meta)
                                           (concat bodies (take-nth 2 (next bindings))))))
          symbol-introduced (-> introduced-idents
                                (into (mapcat (comp ::symbol-introduced meta)) bodies)
                                (into (mapcat (comp ::symbol-introduced meta)) bindings))]
      (with-meta (list* form bindings bodies)
        {::symbol-used       symbol-used
         ::symbol-introduced symbol-introduced
         ::symbol-loop       (when (= form 'loop*) (mapv sym->iden (take-nth 2 bindings)))}))))

(defmethod enhance-code 'def [sym->iden [_ var-sym & tail]]
  (let [var-sym   (vary-meta var-sym (partial reduce-kv (fn [m k v] (assoc m (enhance-code sym->iden k) (enhance-code sym->iden v))) {}))
        tail      (map (partial enhance-code sym->iden) tail)
        all-metas (map meta (cons (last tail) (mapcat seq (meta var-sym))))]
    (with-meta (list* 'def var-sym tail)
      {::symbol-used       (set (mapcat ::symbol-used       all-metas))
       ::symbol-introduced (set (mapcat ::symbol-introduced all-metas))})))

(defmethod enhance-code 'fn* [sym->iden fn-expression]
  (let [[fname & fbodies] (parsed-fn fn-expression)
        fbodies (for [[args & bodies] fbodies
                      :let [arg-syms  (remove #{'&} args)
                            new-acc   (cond-> (zipmap arg-syms (repeatedly gensym))
                                        fname (assoc fname (gensym)))
                            new-acc-1 (zipmap (vals new-acc) (keys new-acc))
                            sym->iden (merge sym->iden new-acc)
                            bodies    (for [body bodies] (enhance-code sym->iden body))
                            args      (mapv (fn [s] (with-meta s {::symbol-identity (new-acc s)})) args)
                            symbol-loop (mapv new-acc arg-syms)]]
                  (with-meta (list* args bodies)
                    {::symbol-used       (set (remove new-acc-1 (mapcat (comp ::symbol-used meta) bodies)))
                     ::fn-sym-own        (new-acc fname)
                     ::fn-sym-introduced (-> symbol-loop ;; arguments + let vars
                                             (into (set (mapcat (comp ::symbol-introduced meta) bodies))))
                     ::symbol-loop       symbol-loop
                     #_(set (keys new-acc-1))}))
        meta-map (-> (meta fn-expression) (dissoc :line :column :file :rettag) (not-empty))
        meta-exp (enhance-code sym->iden meta-map)]
    (with-meta (if fname (list* 'fn* fname fbodies) (list* 'fn* fbodies))
      ;; symbol-introduced is nil because it is a new closure!
      {::meta-exp    meta-exp
       ::symbol-used (set (mapcat (comp ::symbol-used meta) fbodies))})))

(defmethod enhance-code 'try [sym->iden [_ & xs]]
  (let [bodies  (remove (fn [x] (and (seq? x) ('#{finally catch} (first x)))) xs)
        catches (filter (fn [x] (and (seq? x) (= 'catch (first x)))) xs)
        finally (some (fn [x] (when (and (seq? x) (= 'finally (first x))) x)) xs)
        catch-identity (gensym)
        bodies  (for [body bodies] (enhance-code sym->iden body))
        catches (for [[c t e & tail] catches
                      :let [sym->iden (assoc sym->iden e catch-identity)]]
                  (list* c t (with-meta e {::symbol-identity catch-identity})
                         (map (partial enhance-code sym->iden) tail)))
        catch-metas    (for [[c t e & tail] catches, x tail] (meta x))
        finally-bodies (seq (for [body (next finally)] (enhance-code sym->iden body)))]
    (with-meta
      (concat '[try]
               bodies
               catches
               (when finally-bodies [(list* 'finally finally-bodies)]))
      {::symbol-used (-> #{}
                         (into (mapcat (comp ::symbol-used meta)) bodies)
                         (into (mapcat ::symbol-used) catch-metas)
                         (into (mapcat (comp ::symbol-used meta)) finally-bodies)
                         (->> (remove #{catch-identity}))
                         (set))
       ::symbol-introduced (-> #{}
                               (into (mapcat (comp ::symbol-introduced meta)) bodies)
                               (into (mapcat ::symbol-introduced) catch-metas)
                               (into (mapcat (comp ::symbol-introduced meta)) finally-bodies)
                               (cond-> (seq catches) (conj catch-identity)))})))

(defmethod enhance-code 'letfn* [sym->iden [letfn* bindings & bodies]]
  (let [sym->iden     (merge sym->iden (zipmap (take-nth 2 bindings) (repeatedly gensym)))
        binding-pairs (for [[var fndef] (partition 2 bindings)]
                        [(with-meta var {::symbol-identity (sym->iden var)})
                         (enhance-code sym->iden fndef)])
        bodies        (for [body bodies] (enhance-code sym->iden body))
        symbol-added  (set (map (comp ::symbol-identity meta first) binding-pairs))
        symbol-used   (-> #{}
                          (into (mapcat (comp ::symbol-used meta second)) binding-pairs)
                          (into (mapcat (comp ::symbol-used meta)) bodies)
                          (->> (remove symbol-added))
                          (set))
        symbol-introduced (-> #{}
                              (into (mapcat (comp ::symbol-introduced meta)) bodies)
                              (into symbol-added))]
    (with-meta
      (list* letfn* (vec (apply concat binding-pairs)) bodies)
      {::symbol-used symbol-used
       ::symbol-introduced symbol-introduced})))

(defn evaluator [expr]
  (let [expr     `((fn* [] ~expr))
        expanded (macroexpand-all-code expr)
        enhanced (enhance-code {} expanded)
        node     (->eval-node {} nil enhanced)]
    ;; array is empty yet.
    (evalme node nil)))

(custom-var! #'clojure.core/eval evaluator)

(defn- all-test-namespaces []
  (for [ns (all-ns)
        :when (or (ns-resolve ns 'test-ns-hook)
                  (some (comp :test  meta) (vals (ns-interns ns))))]
    ns))

(alter-var-root #'stacktrace/print-trace-element
  (fn [print-trace-element]
    (fn stack-trace-element-2 [e]
      (if (map? e)
        (print (str (:ns e) "/" (:fn e) "(" (:file e) ":" (:line e) ":" (:column e) ")"))
        (print-trace-element e)))))

(alter-var-root #'stacktrace/print-stack-trace
  (fn [old-print-stack-trace]
    (fn print-stack-trace-2 [^Throwable tr & n]
      (if-let [st (first (reduce (fn [[xs ns fn] entry]
                                  (if (:ns entry)
                                    [xs (:ns entry) (:fn entry)]
                                    [(cons (assoc entry :ns ns :fn fn) xs) ns fn]))
                                 [nil nil nil] (.get exception-stack tr)))]
        (do (stacktrace/print-throwable tr)
            (newline)
            (print " at ") 
            (if-let [e (first st)]
              (#'stacktrace/print-trace-element e)
              (print "[empty stack trace]"))
            (newline)
            (doseq [e (rest st)]
              (print "    ")
              (#'stacktrace/print-trace-element e)
              (newline)))
        (old-print-stack-trace tr n)))))

(defmacro ^:private try-catch-error [exit-code body]
 `(try ~body
    (catch Throwable ~'t
      (binding [*out* *err*]
        ;; through the var: direct linking would skip the override above
        (#'stacktrace/print-stack-trace ~'t)
        (flush))
      ~(if (int? exit-code) `(System/exit ~exit-code) exit-code))))

(Thread/setDefaultUncaughtExceptionHandler
  (reify Thread$UncaughtExceptionHandler
    (uncaughtException [_ thread ex] (try-catch-error nil (throw ex)))))

(defn -main [& args]
  (evaluator '(in-ns 'user))
  (evaluator '(run! require uclj.core/namespaces-to-require))
  (cond
    (and (first args) (.startsWith (str (first args)) "("))
    (binding [*command-line-args* (second args)]
      (try-catch-error 1 (println (evaluator (read-string (first args))))))

    (and (first args) (.exists (io/file (first args))))
    (let [test? (= "--test" (second args))]
      (try-catch-error 1 (binding [*command-line-args* (if test? (nnext args) (next args))]
                           (evaluator `(load-file ~(first args)))) )
      (when test?
        (try-catch-error 2
          (let [test-result (apply clojure.test/run-tests (all-test-namespaces))]
            (when-not (zero? (:fail test-result))
              (System/exit 1))))))

    :else ;; interactive mode
    (do (println "Welcome to the small interpreter!")
        (var-set-reset! #'*command-line-args* args)
        (doseq [v [#'*1 #'*2 #'*3 #'*e]] (var-set-reset! v nil))
        (loop []
          (print (str (ns-name *ns*) "=> ")) (flush)
          (let [read (read {:eof ::eof} *in*)]
            (when-not (= ::eof read)
              (try-catch-error (var-set-reset! #'*e t)
                               (let [e (evaluator read)]
                                 (var-set-reset! #'*3 *2)
                                 (var-set-reset! #'*2 *1)
                                 (var-set-reset! #'*1 e)
                                 (println e)))
              (recur))))
        (println "EOF, bye!"))))

:OK
