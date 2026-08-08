(ns ox-edn.render-test
  (:require [clojure.test :refer [deftest is]]
            [ox-edn.render :as render]))

(deftest renders-basic-document
  (let [doc {:type :org-data
             :contents [{:type :headline
                         :properties {:level 1
                                      :raw-value "Title"
                                      :ID "uuid-1"}
                         :contents [{:type :section
                                     :contents [{:type :paragraph
                                                 :contents ["Hello " {:type :bold :contents ["world"]}]}]}]}]}]
    (is (= [:div.ox-edn
            [:section {:id "uuid-1"}
             [:h1 "Title"]
             [:p "Hello " [:strong "world"]]]]
           (render/render-document doc)))))

(deftest renders-checkbox-as-part-of-the-item-first-paragraph
  (let [doc {:type :plain-list
             :properties {:type :unordered}
             :contents [{:type :item
                         :properties {:checkbox :on}
                         :contents [{:type :paragraph
                                     :contents ["same line"]}]}]}]
    (is (= [:div.ox-edn
            [:ul
             [:li
              [:p [:input {:type "checkbox" :checked true :disabled true}]
               "same line"]]]]
           (render/render-document doc)))))

(deftest uses-resolved-link-targets
  (let [link {:type :link
              :properties {:type "fuzzy"
                           :path "Target heading"
                           :resolved {:resolved-type :headline
                                      :resolved-id "uuid-1"}}
              :contents ["target"]}]
    (is (= [[:a {:href "#uuid-1"} "target"]]
           (render/render-node link)))))

(deftest allows-custom-link-resolver
  (let [link {:type :link
              :properties {:type "id" :path "uuid-1"}
              :contents ["node"]}]
    (is (= [[:a {:href "/notes/uuid-1"} "node"]]
           (render/render-node {:resolve-link (fn [props]
                                                (str "/notes/" (:path props)))}
                               link)))))
