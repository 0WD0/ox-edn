(ns ox-edn.index-test
  (:require [clojure.test :refer [deftest is]]
            [ox-edn.index :as index]
            [ox-edn.render :as render]))

(def doc-a
  {:type :org-data
   :properties {:path "/notes/a.org"
                :ID "page-a"
                :EXPORT_FILE_NAME "a"}
   :contents [{:type :keyword
               :properties {:key "TITLE" :value "Page A"}}
              {:type :headline
               :properties {:level 1 :raw-value "References" :ID "heading-a"}
               :contents [{:type :section
                           :contents [{:type :paragraph
                                       :contents [{:type :link
                                                   :properties {:type "id"
                                                                :path "page-b"
                                                                :raw-link "id:page-b"}
                                                   :contents ["Page B"]}
                                                  " "
                                                  {:type :link
                                                   :properties {:type "custom-id"
                                                                :path "custom-b"
                                                                :raw-link "#custom-b"}
                                                   :contents ["Custom B"]}
                                                  " "
                                                  {:type :link
                                                   :properties {:type "fuzzy"
                                                                :path "Radio B"
                                                                :raw-link "Radio B"
                                                                :resolved {:resolved-type :radio-target
                                                                           :resolved-value "Radio B"}}
                                                   :contents ["radio"]}]}]}]}]})

(def doc-b
  {:type :org-data
   :properties {:path "/notes/b.org"
                :ID "page-b"
                :EXPORT_FILE_NAME "b"}
   :contents [{:type :keyword
               :properties {:key "TITLE" :value "Page B"}}
              {:type :headline
               :properties {:level 1
                            :raw-value "Custom Heading"
                            :CUSTOM_ID "custom-b"}
               :contents [{:type :section
                           :contents [{:type :paragraph
                                       :contents [{:type :radio-target
                                                   :properties {:value "Radio B"}}]}]}]}]})

(deftest builds-page-and-anchor-indexes
  (let [idx (index/build-index [doc-a doc-b])]
    (is (= "/notes/a" (get-in idx [:ids "page-a" :href])))
    (is (= "/notes/b" (get-in idx [:ids "page-b" :href])))
    (is (= "/notes/b#custom-b" (get-in idx [:custom-ids "custom-b" :href])))
    (is (= "/notes/b#Radio-B" (-> idx :targets (get "Radio B") first :href)))))

(deftest resolves-links-through-index
  (let [idx (index/build-index [doc-a doc-b])]
    (is (= "/notes/b"
           (index/resolve-link idx {:type "id" :path "page-b"})))
    (is (= "/notes/b#custom-b"
           (index/resolve-link idx {:type "custom-id" :path "custom-b"})))
    (is (= "/notes/b#Radio-B"
           (index/resolve-link idx {:type "fuzzy"
                                    :path "Radio B"
                                    :resolved {:resolved-type :radio-target
                                               :resolved-value "Radio B"}})))))

(deftest computes-backlinks
  (let [idx (index/build-index [doc-a doc-b])]
    (is (= ["Page B"]
           (map :text (index/backlinks-for idx "page-b"))))
    (is (= ["Custom B"]
           (map :text (index/backlinks-for idx [:custom-id "custom-b"]))))
    (is (= ["radio"]
           (map :text (index/backlinks-for idx [:target "Radio B"]))))))

(deftest renderer-can-use-index-resolver
  (let [idx (index/build-index [doc-a doc-b])
        link {:type :link
              :properties {:type "id" :path "page-b"}
              :contents ["Page B"]}]
    (is (= [:div.ox-edn [:a {:href "/notes/b"} "Page B"]]
           (render/render-document {:resolve-link (index/link-resolver idx)} link)))))
