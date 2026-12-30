(defproject clj-money "1.0.0-SNAPSHOT"
  :description "Accounting application written in Clojure for the web"
  :url "http://money.herokuapp.com"
  :license {:name "Eclipse Public License v1.0"
            :url "http://www.eclipse.org/legal/epl-v10.html"}
  :repositories [["sonatype" {:url "https://oss.sonatype.org/content/repositories/releases"}]
                 ["sonatype-snapshots" {:url "https://oss.sonatype.org/content/repositories/snapshots"}]
                 ["google-maven-central-mirror" {:url "https://maven-central.storage-download.googleapis.com/maven2/"}]]
  :mirrors {#"d3cbhizx7bu3at" {:name "central"
                                :url "https://repo1.maven.org/maven2/"}
            "sonatype" {:name "sonatype"
                        :url "https://oss.sonatype.org/content/repositories/releases"}
            "sonatype-snapshots" {:name "sonatype-snapshots"
                                  :url "https://oss.sonatype.org/content/repositories/snapshots"}}
  :managed-dependencies [[clj-time "0.15.2"]
                         [ring/ring-core "1.15.6"]
                         [commons-io "2.22.0"]
                         [joda-time "2.15.2"]
                         ; The pins below are transitive dependencies held at
                         ; versions with known vulnerabilities by their parents
                         ; (see issue #269)
                         [com.fasterxml.jackson.core/jackson-core "2.23.1"]
                         [com.fasterxml.jackson.core/jackson-databind "2.23.1"]
                         [com.fasterxml.jackson.core/jackson-annotations "2.23"]
                         [com.fasterxml.jackson.dataformat/jackson-dataformat-cbor "2.23.1"]
                         [com.fasterxml.jackson.dataformat/jackson-dataformat-smile "2.23.1"]
                         [com.fasterxml.jackson.datatype/jackson-datatype-jsr310 "2.23.1"]
                         ; netty comes from the Datomic peer's Artemis client
                         [io.netty/netty-buffer "4.2.22.Final"]
                         [io.netty/netty-codec "4.2.22.Final"]
                         [io.netty/netty-codec-http "4.2.22.Final"]
                         [io.netty/netty-codec-socks "4.2.22.Final"]
                         [io.netty/netty-common "4.2.22.Final"]
                         [io.netty/netty-handler "4.2.22.Final"]
                         [io.netty/netty-handler-proxy "4.2.22.Final"]
                         [io.netty/netty-resolver "4.2.22.Final"]
                         [io.netty/netty-transport "4.2.22.Final"]
                         [io.netty/netty-transport-classes-epoll "4.2.22.Final"]
                         [io.netty/netty-transport-classes-kqueue "4.2.22.Final"]
                         [io.netty/netty-transport-native-epoll "4.2.22.Final" :classifier "linux-x86_64"]
                         [io.netty/netty-transport-native-kqueue "4.2.22.Final" :classifier "osx-x86_64"]
                         [io.netty/netty-transport-native-unix-common "4.2.22.Final"]
                         [io.airlift/aircompressor "2.0.3"] ; via carmine's nippy
                         [org.jsoup/jsoup "1.24.1"]]        ; via hickory
  :dependencies [[org.clojure/clojure "1.12.8" :exclusions [org.clojure/tools.reader]]
                 [org.clojure/tools.logging "1.3.2" :exclusions [org.clojure/tools.reader]]
                 [org.clojure/core.async "1.9.865" :exclusions [org.clojure/tools.reader]]
                 [org.clojure/tools.cli "1.4.256" :exclusions [org.clojure/tools.reader]]
                 [org.clojure/tools.reader "1.6.0"]
                 [org.clojure/data.json "2.5.2"]
                 [org.clojure/data.xml "0.2.0-alpha11"]
                 [clj-http "3.13.1" :exclusions [org.clojure/tools.reader
                                                commons-io]]
                 [cheshire "6.2.1" :exclusions [org.clojure/tools.reader]]
                 [com.github.kyleburton/clj-xpath "1.4.13" :exclusions [org.clojure/tools.reader]]
                 [ch.qos.logback/logback-classic "1.6.10" :exclusions [org.clojure/tools.reader]]
                 [org.clojure/java.jdbc "0.7.12" :exclusions [org.clojure/tools.reader]]
                 [com.github.seancorfield/next.jdbc "1.4.72"]
                 [com.zaxxer/HikariCP "7.1.0" :exclusions [org.slf4j/slf4j-api]]
                 [org.postgresql/postgresql "42.7.15" :exclusions [org.clojure/tools.reader]]
                 [clj-postgresql "0.7.0" :exclusions [org.slf4j/slf4j-api
                                                      org.postgresql/postgresql
                                                      org.clojure/tools.reader]]
                 [com.github.seancorfield/honeysql "2.8.85" :exclusions [org.clojure/spec.alpha
                                                                           org.clojure/clojure
                                                                           org.clojure/core.specs.alpha
                                                                           org.clojure/tools.reader]]
                 [org.threeten/threeten-extra "1.11.0"]
                 [clojure.java-time "1.4.3"]
                 [org.apache.pdfbox/pdfbox "3.0.8" :exclusions [commons-io
                                                            commons-logging]]
                 [io.github.openhtmltopdf/openhtmltopdf-pdfbox "1.5.7" :exclusions [org.apache.pdfbox/pdfbox
                                                                       commons-logging]]
                 [org.apache.commons/commons-fileupload2-javax "2.0.0-M5" :exclusions [commons-io]]
                 [ring "1.15.6" :exclusions [commons-codec
                                            commons-io]]
                 [ring/ring-defaults "0.7.1" :exclusions [commons-fileupload
                                                          ring/ring-core]]
                 [metosin/reitit "0.11.0" :exclusions [com.cognitect/transit-java
                                                      org.clojure/spec.alpha
                                                      com.bhauman/spell-spec
                                                      ring/ring-core
                                                      ring/ring-codec
                                                      crypto-equality
                                                      commons-io
                                                      commons-codec
                                                      expound
                                                      com.cognitect/transit-clj
                                                      prismatic/schema
                                                      com.fasterxml.jackson.core/jackson-core]]
                 [metosin/muuntaja "0.7.0" :exclusions [com.fasterxml.jackson.core/jackson-annotations
                                                         com.fasterxml.jackson.core/jackson-databind
                                                         com.fasterxml.jackson.core/jackson-core]]
                 [com.cognitect/transit-clj "1.2.372"]
                 [hiccup "2.0.0" :exclusions [org.clojure/tools.reader]]
                 [cljs-http "0.1.49" :exclusions [org.clojure/tools.reader
                                                  org.clojure/tools.namespace]]
                 [selmer "1.13.6" :exclusions [com.google.javascript/closure-compiler
                                               org.clojure/tools.reader]]
                 [reagent "2.0.1" :exclusions [com.google.code.findbugs/jsr305
                                               org.clojure/tools.reader]]
                 [cljsjs/react "18.3.1-1"]
                 [cljsjs/react-dom "18.3.1-1"]
                 [org.clojure/google-closure-library "0.0-20250515-87401eb8"]
                 [secretary "1.2.3" :exclusions [com.cemerick/clojurescript.test
                                                 com.google.javascript/closure-compiler
                                                 org.clojure/tools.reader]]
                 [reagent-utils "0.3.8"]
                 [com.google.guava/guava "33.8.0-jre" :exclusions [com.google.code.findbugs/jsr305
                                                                   org.clojure/tools.reader]]
                 [clojure-guava "0.0.8" :exclusions [org.clojure/clojure
                                                     com.google.guava/guava
                                                     org.clojure/tools.reader]]
                 [bidi "2.1.6" :exclusions [org.clojure/tools.reader prismatic/schema]]
                 [venantius/accountant "0.2.5" :exclusions [com.google.javascript/closure-compiler
                                                            org.clojure/clojurescript
                                                            org.clojure/tools.reader]]
                 [closure-clj "0.1.2" :exclusions [com.google.javascript/closure-compiler
                                                   org.clojure/tools.reader]]
                 [yogthos/config "1.2.1" :exclusions [org.clojure/spec.alpha
                                                      org.clojure/clojure
                                                      org.clojure/core.specs.alpha]]
                 [ragtime "0.8.1" :exclusions [org.clojure/tools.reader]]
                 [clj-factory "0.2.1" :exclusions [org.clojure/tools.reader]]
                 [digest "1.4.10" :exclusions [org.clojure/tools.reader]]
                 [faker "0.3.2" :exclusions [org.clojure/tools.reader]]
                 [com.draines/postal "2.0.5" :exclusions [org.clojure/tools.reader]]
                 [com.andrewmcveigh/cljs-time "0.5.2"]
                 [com.datomic/peer "1.0.7745" :exclusions [com.google.errorprone/error_prone_annotations
                                                           commons-codec
                                                           org.apache.httpcomponents/httpclient
                                                           org.clojure/tools.cli
                                                           org.slf4j/slf4j-api]]
                 [com.datomic/client-pro "1.0.91" :exclusions [com.cognitect/transit-java
                                                               commons-codec
                                                               com.cognitect/transit-clj
                                                               org.eclipse.jetty/jetty-http
                                                               org.eclipse.jetty/jetty-io
                                                               org.eclipse.jetty/jetty-util
                                                               org.eclipse.jetty/jetty-client]]
                 [crypto-random "1.2.1" :exclusions [commons-codec]] ; added to clarify dependencies
                 [buddy/buddy-sign "3.6.1-359" :exclusions [com.fasterxml.jackson.dataformat/jackson-dataformat-smile
                                                        com.fasterxml.jackson.dataformat/jackson-dataformat-cbor
                                                        cheshire
                                                        commons-codec
                                                        com.fasterxml.jackson.core/jackson-core]]
                 [buddy/buddy-hashers "2.0.167" :exclusions [com.fasterxml.jackson.dataformat/jackson-dataformat-smile
                                                           com.fasterxml.jackson.dataformat/jackson-dataformat-cbor
                                                           cheshire
                                                           commons-codec
                                                           com.fasterxml.jackson.core/jackson-core]]
                 [org.mindrot/jbcrypt "0.4"]
                 [co.deps/ring-etag-middleware "0.2.1"]
                 [ring-oauth2 "0.3.1" :exclusions [commons-codec]]
                 [camel-snake-kebab "0.4.3"]
                 [com.github.dgknght/app-lib
                  "0.5.2"
                  :exclusions
                  [stowaway
                   com.cognitect/transit-java
                   com.google.protobuf/protobuf-java
                   com.google.errorprone/error_prone_annotations
                   org.clojure/google-closure-library-third-party
                   com.fasterxml.jackson.dataformat/jackson-dataformat-smile
                   ring/ring-core
                   org.apache.httpcomponents/httpasyncclient
                   com.fasterxml.jackson.dataformat/jackson-dataformat-cbor
                   org.eclipse.jetty/jetty-http
                   ring/ring-codec
                   org.apache.httpcomponents/httpmime
                   org.eclipse.jetty/jetty-io
                   org.eclipse.jetty/jetty-server
                   com.google.javascript/closure-compiler-externs
                   com.cognitect/transit-cljs
                   cljs-http
                   camel-snake-kebab
                   cheshire
                   noencore
                   commons-io
                   commons-codec
                   clj-http
                   com.google.jsinterop/jsinterop-annotations
                   org.apache.httpcomponents/httpclient
                   com.google.code.findbugs/jsr305
                   com.cognitect/transit-clj
                   org.clojure/google-closure-library
                   org.apache.httpcomponents/httpcore-nio
                   ring/ring-servlet
                   com.google.javascript/closure-compiler-unshaded
                   org.clojure/clojurescript
                   org.apache.httpcomponents/httpclient-cache
                   org.apache.httpcomponents/httpcore
                   ring/ring-jetty-adapter
                   com.fasterxml.jackson.core/jackson-core
                   lein-doo]]
                 [lambdaisland/uri "1.19.155"]
                 [com.taoensso/carmine "3.8.1" :exclusions [org.clojure/tools.reader commons-codec]]
                 [stowaway "0.2.19" :exclusions [com.github.seancorfield/honeysql org.clojure/spec.alpha org.clojure/clojure potemkin org.clojure/core.specs.alpha org.clojure/tools.logging org.clojure/clojurescript]]
                 [io.opentelemetry/opentelemetry-api "1.69.1"]
                 [org.clojure/data.csv "1.1.1"]
                 [org.clj-commons/hickory "0.7.8"]
                 [org.jsoup/jsoup] ; version managed above
                 [org.eclipse.angus/angus-mail "2.0.5"]
                 [com.cognitect.aws/api "0.8.847"]
                 [com.cognitect.aws/endpoints "871.2.61.1"]
                 [com.cognitect.aws/s3 "871.2.61.1"]
                 [integrant "1.0.1"]
                 ; Its dependencies are declared with version ranges, which are
                 ; slow to resolve and can pick a prerelease, so they're
                 ; excluded here and given explicitly
                 [com.yubico/webauthn-server-core "2.10.1" :exclusions [com.google.guava/guava
                                                                       com.upokecenter/cbor
                                                                       com.fasterxml.jackson.core/jackson-databind
                                                                       com.fasterxml.jackson.dataformat/jackson-dataformat-cbor
                                                                       com.fasterxml.jackson.datatype/jackson-datatype-jdk8
                                                                       com.fasterxml.jackson.datatype/jackson-datatype-jsr310
                                                                       org.apache.httpcomponents.client5/httpclient5
                                                                       org.slf4j/slf4j-api]]
                 [com.upokecenter/cbor "4.5.6"]
                 [com.fasterxml.jackson.datatype/jackson-datatype-jdk8 "2.23.1"]
                 [org.apache.httpcomponents.client5/httpclient5 "5.7" :exclusions [org.slf4j/slf4j-api]]]
  :repl-options {:init-ns clj-money.repl
                 :welcome (println "Welcome to better money management!")}
  :min-lein-version "2.0.0"
  :plugins [[lein-cljfmt "0.9.2"]
            [lein-cloverage "1.2.4"]]
  :hooks []
  :uberjar-name "clj-money.jar"
  :aot [clj-money.web.server]
  :clean-targets ^{:protect false} [:target-path "resources/public/cljs-out"]
  :source-paths ["src"]
  :aliases {"datomic-schema"        ["run" "-m" "clj-money.db.datomic.tasks/apply-schema"]
            "migrate"               ["run" "-m" "clj-money.db.sql.tasks/migrate"]
            "rollback"              ["run" "-m" "clj-money.db.sql.tasks/rollback"]
            "remigrate"             ["run" "-m" "clj-money.db.sql.tasks/remigrate"]
            "migrate-auxiliary"     ["run" "-m" "clj-money.db.sql.tasks/migrate-auxiliary"]
            "rollback-auxiliary"    ["run" "-m" "clj-money.db.sql.tasks/rollback-auxiliary"]
            "remigrate-auxiliary"   ["run" "-m" "clj-money.db.sql.tasks/remigrate-auxiliary"]
            "create-sql"            ["run" "-m" "clj-money.db.sql.tasks/create"]
            "partition"             ["run" "-m" "clj-money.db.sql.tasks/create-partitions"]
            "check-trans"           ["run" "-m" "clj-money.db.sql.tasks/check-transaction-balances"]
            "chunk-file"            ["run" "-m" "clj-money.import.gnucash/chunk-file"]
            "recalc"                ["run" "-m" "clj-money.tasks/recalc"]
            "migrate-account"       ["run" "-m" "clj-money.tasks/migrate-account"]
            "account-report"        ["run" "-m" "clj-money.tasks/account-report"]
            "export-user-tags"      ["run" "-m" "clj-money.tasks/export-user-tags"]
            "import-user-tags"      ["run" "-m" "clj-money.tasks/import-user-tags"]
            "purge-entity"          ["run" "-m" "clj-money.tasks/purge-entity"]
            "er-diagram"            ["run" "-m" "clj-money.tasks/er-diagram"]
            "re-index"              ["run" "-m" "clj-money.tasks/re-index"]
            "routes"                ["run" "-m" "clj-money.tasks/print-routes"]
            "eval-receipts"         ["run" "-m" "clj-money.ingestion.evaluation/run"]
            "fig:prod"              ["run" "-m" "figwheel.main" "-O" "advanced" "-bo" "prod"]
            "fig:build"             ["trampoline" "run" "-m" "figwheel.main" "-b" "dev" "-r"]
            "fig:min"               ["run" "-m" "figwheel.main" "-O" "advanced" "-bo" "dev"]
            "fig:test"              ["run" "-m" "figwheel.main" "-co" "test.cljs.edn" "-m" "clj-money.test-runner"]
            "prepare-test-dbs"      ["with-profile" "+test" "run" "-m" "clj-money.db.sql.tasks/prepare-test-dbs"]}

  :jvm-opts ["-Duser.timezone=UTC"
             "-Xmx2g"
             "-Xms512m"
             "-server"
             ; Netty (via the Datomic peer's Artemis client) uses
             ; sun.misc.Unsafe and System::loadLibrary, which JDK 24+
             ; warns about at startup
             "--enable-native-access=ALL-UNNAMED"
             "--sun-misc-unsafe-memory-access=allow"]
  :test-selectors {:datomic-peer (fn [m & _]
                                   (= :datomic-peer (:strategy m)))
                   :sql (fn [m & _]
                          (= :sql (:strategy m)))
                   :entities [(fn [n & _]
                                (re-find #"^clj-money\.entities\." (name n)))
                              (constantly true)]
                   :api [(fn [n & _]
                           (re-find #"^clj-money\.api\." (name n)))
                         (constantly true)]
                   :like [(fn [n & [p]]
                            {:pre [p]}
                            (let [ptrn (re-pattern (name p))]
                              (re-find ptrn (name n))))
                          (constantly true)]}
  :cloverage {:line-fail-threshold 90
              :form-fail-threshold 80
              :low-watermark 93
              :high-watermark 97
              :ns-exclude-regex [#"clj-money.api"
                                 #"clj-money.db.sql.tasks"
                                 #"clj-money.repl"
                                 #"clj-money.tasks"
                                 #"clj-money.ingestion.evaluation"]}
  :profiles {; Only needed to compile the client app, so keep it, and the
             ; closure-compiler fat jar it brings (which bundles its own
             ; guava), out of the uberjar
             :provided {:dependencies [[org.clojure/clojurescript "1.12.145" :exclusions [org.clojure/tools.reader]]]}
             :test {:dependencies [[peridot "0.5.4"]
                                   ; an in-memory OpenTelemetry SDK, so that tests can
                                   ; assert on the spans and metrics that are produced
                                   [io.opentelemetry/opentelemetry-sdk "1.69.1"]
                                   [io.opentelemetry/opentelemetry-sdk-testing "1.69.1"]
                                   ; an in-memory IMAP server, to test the mail client
                                   ; against (it uses angus-mail's Jakarta Mail)
                                   [com.icegreen/greenmail "2.1.19" :exclusions [org.eclipse.angus/angus-mail
                                                                                 org.eclipse.angus/angus-activation
                                                                                 jakarta.mail/jakarta.mail-api
                                                                                 jakarta.activation/jakarta.activation-api
                                                                                 org.slf4j/slf4j-api
                                                                                 junit/junit]]]
                    :resource-paths ^:replace ["env/test" "resources" "target"]
                    ; Reports progress to bin/parallel-test (a no-op unless
                    ; -Dtest.progress is set)
                    :injections [(require 'clj-money.test-progress)]}
             :dev {:dependencies [[com.bhauman/figwheel-main
                                   "0.2.20"
                                   :exclusions
                                   [ring/ring-anti-forgery
                                    ring/ring-codec
                                    ring/ring-default
                                    com.google.errorprone/error_prone_annotations
                                    org.eclipse.jetty/jetty-http
                                    org.eclipse.jetty/jetty-io
                                    org.eclipse.jetty/jetty-security
                                    org.eclipse.jetty/jetty-server
                                    org.eclipse.jetty/jetty-servlet
                                    org.eclipse.jetty/jetty-util
                                    com.google.guava/guava
                                    commons-codec
                                    org.slf4j/slf4j-api]]
                                  [com.bhauman/rebel-readline-cljs "0.1.12"]
                                  [integrant/repl "0.5.1"]
                                  [ring/ring-mock "0.6.2" :exclusions [com.fasterxml.jackson.dataformat/jackson-dataformat-smile
                                                                       com.fasterxml.jackson.dataformat/jackson-dataformat-cbor
                                                                       ring/ring-codec
                                                                       cheshire
                                                                       com.fasterxml.jackson.core/jackson-core]]]
                   :resource-paths ^:replace ["env/dev" "resources" "target"]}
             :otel {:jvm-opts ["-javaagent:./lib/opentelemetry-javaagent.jar"
                               "-Dotel.service.name=clj-money"
                               "-Dotel.exporter.otlp.endpoint=http://127.0.0.1:4318"
                               "-Djava.net.preferIPv4Stack=true"]}
             ; uberjar cleans first, so keep the client app that fig:prod
             ; compiled into resources/public/cljs-out
             :uberjar {:clean-targets ^{:replace true :protect false} [:target-path]}
             :util {:resource-paths ^:replace ["config" "resources" "target"]}})
