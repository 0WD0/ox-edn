(ns ox-edn.static-test
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.string :as str]
            [clojure.test :refer [deftest is]]
            [ox-edn.static :as static]))

(def site-doc-a
  {:type :org-data
   :properties {:path "/tmp/a.org"
                :ID "page-a"
                :EXPORT_FILE_NAME "a"}
   :contents [{:type :keyword
               :properties {:key "TITLE" :value "Page A"}}
              {:type :headline
               :properties {:level 1 :raw-value "Intro"}
               :contents [{:type :section
                           :contents [{:type :paragraph
                                       :contents ["See "
                                                  {:type :link
                                                   :properties {:type "id" :path "page-b"}
                                                   :contents ["Page B"]}]}]}]}]})

(def site-doc-b
  {:type :org-data
   :properties {:path "/tmp/b.org"
                :ID "page-b"
                :EXPORT_FILE_NAME "b"}
   :contents [{:type :keyword
               :properties {:key "TITLE" :value "Page B"}}
              {:type :headline
               :properties {:level 1 :raw-value "Target" :ID "heading-b"}
               :contents [{:type :section
                           :contents [{:type :paragraph
                                       :contents ["Target page"]}]}]}]})

(defn temp-dir []
  (.toFile (java.nio.file.Files/createTempDirectory "ox-edn-static-test" (make-array java.nio.file.attribute.FileAttribute 0))))

(defn write-edn! [dir name value]
  (spit (io/file dir name) (pr-str value)))

(deftest builds-static-site-from-edn-files
  (let [root (temp-dir)
        edn-dir (io/file root "edn")
        out-dir (io/file root "site")]
    (.mkdirs edn-dir)
    (write-edn! edn-dir "a.edn" site-doc-a)
    (write-edn! edn-dir "b.edn" site-doc-b)
    (let [summary (static/build-site! {:edn-dir (.getPath edn-dir)
                                       :output-dir (.getPath out-dir)
                                       :site-title "Test Site"})
          home (slurp (io/file out-dir "index.html"))
          page-a (slurp (io/file out-dir "notes" "a" "index.html"))
          public-index (edn/read-string (slurp (io/file out-dir "index.edn")))]
      (is (= 2 (:pages summary)))
      (is (.exists (io/file out-dir "assets" "site.css")))
      (is (str/includes? home "Test Site"))
      (is (str/includes? home "Page A"))
      (is (str/includes? page-a "href=\"/notes/b\""))
      (is (str/includes? page-a "../../assets/site.css"))
      (is (= "/notes/b" (get-in public-index [:ids "page-b" :href]))))))
