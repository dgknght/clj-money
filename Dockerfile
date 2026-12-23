# Garage (S3-compatible image storage) for local development. Its image has no
# shell, which bootstrapping the bucket and key needs (see
# scripts/garage/entrypoint.sh), so put its binary on busybox
FROM docker.io/dxflrs/garage:v2.6.0 AS garage-bin

FROM docker.io/busybox:1.38 AS garage
COPY --from=garage-bin /garage /usr/local/bin/garage

FROM docker.io/clojure:temurin-25-lein-bookworm-slim AS psql
RUN apt-get update && \
    apt-get install -y postgresql-client

FROM psql AS util
RUN mkdir -p /usr/src/clj-money
WORKDIR /usr/src/clj-money
COPY . .

# Dependencies get their own layers ahead of the source, so that a source
# change doesn't invalidate them and the publish job's layer cache (see
# .forgejo/workflows/build.yml) can reuse them
FROM psql AS build
# Update again: the psql layer may come from the cache, and its package
# lists can be up to a week old
RUN apt-get update && \
    apt-get install --yes nodejs npm imagemagick && \
    npm install --global sass@1.83.4
WORKDIR /usr/src/clj-money

# Resolves the default profiles, which cover both fig:prod and uberjar
COPY project.clj .
RUN lein deps

# The postinstall script bundles source files from src/js, which aren't
# copied yet, so it runs after the source below
COPY package.json package-lock.json ./
RUN npm ci --ignore-scripts

COPY . .

RUN convert -background none -resize 192x192 resources/public/images/logo.svg resources/public/images/icon-192.png && \
    convert -background none -resize 512x512 resources/public/images/logo.svg resources/public/images/icon-512.png && \
    convert -background none -resize 180x180 resources/public/images/logo.svg resources/public/images/apple-touch-icon.png

# rebuild runs the install scripts skipped above: esbuild's, and the
# project's postinstall, which bundles the browser libraries in src/js (see
# src/deps.cljs)
RUN mkdir -p resources/public/css && \
    npm rebuild && \
    npm run build:css && \
    lein do fig:prod, uberjar

# Runtime needs only a JRE, not Leiningen (whose standalone jar the security
# scan flags)
FROM docker.io/eclipse-temurin:25-jre AS web
# Upgrade first so the image picks up security fixes (e.g. apt itself) the
# upstream base image hasn't been rebuilt with yet. tesseract-ocr is for the
# :clj-money.ingestion.ocr/ocr receipt reader.
# The Ubuntu base image ships Canonical's pebble service manager outside of
# dpkg, so apt can't update it and its Go runtime falls behind on security
# fixes. Nothing here uses it (the container runs java directly), so drop it
RUN apt-get update && \
    apt-get upgrade --yes && \
    apt-get install --yes --no-install-recommends tesseract-ocr && \
    rm -rf /var/lib/apt/lists/* && \
    rm -f /usr/bin/pebble
WORKDIR /opt/clj-money
COPY --from=build /usr/src/clj-money/target/clj-money.jar .
# See the :jvm-opts comment in project.clj
CMD ["java", "--enable-native-access=ALL-UNNAMED", "--sun-misc-unsafe-memory-access=allow", "clojure.main", "-m", "clj-money.web.server"]

# Default port for the service
EXPOSE 3000
