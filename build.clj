(ns build
  (:require [clojure.tools.build.api :as b]))

(def lib 'uclj/uclj)
(def version "0.1.5-SNAPSHOT")
(def class-dir "classes")
(def jar-file (format "target/uclj-%s-standalone.jar" version))

(defn- basis [] (b/create-basis {:project "deps.edn"}))

(defn clean [_]
  (b/delete {:path "target"})
  (b/delete {:path class-dir}))

(defn javac
  "Compile Java sources in src/ into classes/."
  [_]
  (b/javac {:src-dirs   ["src"]
            :class-dir  class-dir
            :basis      (basis)
            :javac-opts ["--release" "25"]}))

(defn uberjar
  "Build target/uclj-<version>-standalone.jar with AOT-compiled Clojure."
  [_]
  (clean nil)
  (let [basis (basis)]
    (b/copy-dir {:src-dirs ["src"] :target-dir class-dir})
    (javac nil)
    (b/compile-clj {:basis      basis
                    :src-dirs   ["src"]
                    :class-dir  class-dir
                    :ns-compile '[uclj.core]
                    :compile-opts {:direct-linking true}})
    (b/uber {:class-dir class-dir
             :uber-file jar-file
             :basis     basis
             :main      'uclj.core})))
