# Stage 1: Build
FROM ghcr.io/graalvm/native-image-community:25i4 AS builder

RUN microdnf --enablerepo=ol10_codeready_builder \
        install -y curl gcc glibc-devel glibc-static zlib-devel \
    && microdnf clean all

# Install Leiningen
RUN curl -fsSL \
    https://raw.githubusercontent.com/technomancy/leiningen/stable/bin/lein \
    -o /usr/local/bin/lein \
    && chmod +x /usr/local/bin/lein

ENV LEIN_ROOT=1

WORKDIR /app
COPY . .

RUN java -version && native-image --version
RUN lein test && lein uberjar

RUN native-image \
    -Os \
    --no-fallback \
    -H:ReflectionConfigurationFiles=reflectconfig \
    --initialize-at-build-time \
    --enable-url-protocols=http,https \
    -jar target/uclj-*-standalone.jar \
    uclj

RUN cp -L /usr/lib64/libz.so.1 /libz.so.1

# Stage 2: Compress binary with UPX
FROM alpine:latest AS compressor
RUN apk add --no-cache upx
COPY --from=builder /app/uclj /uclj
RUN upx --best /uclj

# Stage 3: Minimal Distroless Runtime
FROM gcr.io/distroless/base-debian12

COPY --from=builder /libz.so.1 /lib/x86_64-linux-gnu/libz.so.1
COPY --from=compressor /uclj /usr/local/bin/uclj

WORKDIR /work
ENTRYPOINT ["/usr/local/bin/uclj"]
