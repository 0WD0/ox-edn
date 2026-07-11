(ns ox-edn.envelope-test
  (:require [clojure.edn :as edn]
            [clojure.string :as str]
            [clojure.test :refer [deftest is testing]]
            [ox-edn.envelope :as envelope]
            [ox-edn.render :as render]))

(def consumer-fixture-path "test/fixtures/consumer-envelope-v1.edn")

(defn read-fixture []
  (edn/read-string (slurp consumer-fixture-path)))

(deftest validates-and-unwraps-canonical-consumer-fixture
  (let [fixture (read-fixture)]
    (is (= fixture (envelope/validate! fixture)))
    (is (= "test/fixtures/minimal.org" (envelope/source-path fixture)))
    (is (= :org-data (:type (envelope/document fixture))))
    (is (str/includes? (pr-str (render/render-document fixture))
                       "Hello, ox-edn."))))

(deftest canonical-fixture-has-deterministic-metadata-and-key-order
  (let [raw (slurp consumer-fixture-path)
        keys [":ox-edn/schema-version"
              ":ox-edn/exporter"
              ":ox-edn/source"
              ":ox-edn/document"
              ":ox-edn/diagnostics"]
        positions (mapv #(str/index-of raw %) keys)]
    (is (every? some? positions))
    (is (apply < positions))
    (is (not (str/includes? raw "/home/")))
    (is (not (re-find #"(?i)generated-at|timestamp" raw)))))

(deftest rejects-unsupported-schema-and-absolute-source-path
  (let [fixture (read-fixture)]
    (testing "schema version"
      (is (thrown? clojure.lang.ExceptionInfo
                   (envelope/validate!
                    (assoc fixture :ox-edn/schema-version 2)))))
    (testing "source path"
      (is (thrown? clojure.lang.ExceptionInfo
                   (envelope/validate!
                    (assoc-in fixture [:ox-edn/source :path]
                              "/home/example/manual.org")))))))
