(ns ox-edn.index
  "Build navigation indexes from ox-edn AST documents."
  (:require [clojure.string :as str]
            [ox-edn.envelope :as envelope]
            #?(:clj [clojure.edn :as edn])))

(defn node? [x]
  (and (map? x) (keyword? (:type x))))

(defn props [node]
  (:properties node))

(defn children [node]
  (:contents node))

(defn source-stem [source]
  (some-> source
          str
          (str/replace #"\\\\" "/")
          (str/split #"/")
          last
          (str/replace #"\.[^.]*$" "")))

(defn slugify [s]
  (some-> s
          str
          str/trim
          (str/replace #"\s+" "-")
          (str/replace #"[^A-Za-z0-9._~:/?#\[\]@!$&'()*+,;=%-]" "")))

(defn fragment [s]
  (some-> s slugify not-empty))

(defn href [url anchor]
  (if-let [anchor (fragment anchor)]
    (str url "#" anchor)
    url))

(defn ast-text [x]
  (cond
    (string? x) x
    (node? x) (case (:type x)
                (:target :radio-target) (or (-> x props :value) "")
                :line-break "\n"
                (apply str (map ast-text (children x))))
    (sequential? x) (apply str (map ast-text x))
    :else ""))

(defn document-title [ast]
  (or (:TITLE (props ast))
      (some (fn [node]
              (when (and (= :keyword (:type node))
                         (= "TITLE" (-> node props :key)))
                (-> node props :value)))
            (tree-seq node? children ast))
      (some-> ast props :path source-stem)))

(defn document-id [ast]
  (:ID (props ast)))

(defn document-url
  ([ast] (document-url {} ast))
  ([opts ast]
   (let [source (-> ast props :path)
         export-name (:EXPORT_FILE_NAME (props ast))
         slug (or export-name (source-stem source) (some-> (document-title ast) slugify))]
     (if-let [url-for-document (:url-for-document opts)]
       (url-for-document {:ast ast
                          :source source
                          :id (document-id ast)
                          :title (document-title ast)
                          :slug slug})
       (str (or (:url-prefix opts) "/notes/") slug)))))

(defn normalize-document [doc opts]
  (let [value (or (:ast doc) doc)
        ast (envelope/document value)
        source (or (:source doc)
                   (envelope/source-path value)
                   (-> ast props :path))
        ast (if source (assoc-in ast [:properties :path] source) ast)]
    {:ast ast
     :source source
     :id (document-id ast)
     :title (document-title ast)
     :url (or (:url doc) (document-url opts ast))}))

(defn- node-title [node]
  (let [p (props node)]
    (or (some-> p :title ast-text not-empty)
        (:raw-value p)
        (:value p)
        (:name p))))

(defn- node-anchor [node]
  (let [p (props node)]
    (or (:ID p) (:CUSTOM_ID p) (:value p) (:name p) (:raw-value p))))

(defn node-entry [document node]
  (let [p (props node)
        type (:type node)
        id (:ID p)
        custom-id (:CUSTOM_ID p)
        value (:value p)
        title (node-title node)
        anchor (node-anchor node)]
    {:type type
     :source (:source document)
     :page-id (:id document)
     :page-title (:title document)
     :page-url (:url document)
     :id id
     :custom-id custom-id
     :value value
     :title title
     :anchor anchor
     :href (href (:url document) (when (not= type :org-data) anchor))}))

(defn- page-entry [document]
  {:type :org-data
   :source (:source document)
   :page-id (:id document)
   :page-title (:title document)
   :page-url (:url document)
   :id (:id document)
   :title (:title document)
   :anchor (:id document)
   :href (:url document)})

(defn- index-entry [idx entry]
  (cond-> idx
    (:id entry) (assoc-in [:ids (:id entry)] entry)
    (:custom-id entry) (assoc-in [:custom-ids (:custom-id entry)] entry)
    (:source entry) (update-in [:sources (:source entry)] (fnil conj []) entry)
    (:title entry) (update-in [:titles (:title entry)] (fnil conj []) entry)
    (:value entry) (update-in [:targets (:value entry)] (fnil conj []) entry)))

(defn- walk-contexts [document]
  (letfn [(step [ctx node]
            (when (node? node)
              (let [entry (node-entry document node)
                    ctx' (if (= :headline (:type node))
                           (assoc ctx :heading entry)
                           ctx)]
                (cons [ctx node]
                      (mapcat #(step ctx' %) (children node))))))]
    (step {:document document} (:ast document))))

(defn link-target-key [link-props]
  (let [{:keys [type path resolved]} link-props]
    (cond
      (:resolved-id resolved) [:id (:resolved-id resolved)]
      (:resolved-custom-id resolved) [:custom-id (:resolved-custom-id resolved)]
      (and (:resolved-value resolved) (= :radio-target (:resolved-type resolved))) [:target (:resolved-value resolved)]
      (and (:resolved-value resolved) (= :target (:resolved-type resolved))) [:target (:resolved-value resolved)]
      (and (:resolved-value resolved) (= :headline (:resolved-type resolved))) [:title (:resolved-value resolved)]
      (= type "id") [:id path]
      (= type "custom-id") [:custom-id path]
      (= type "radio") [:target path]
      (= type "fuzzy") [:title (str/replace (or path "") #"^\*+" "")]
      :else nil)))

(defn link-entry [document ctx node]
  (let [p (props node)
        heading (:heading ctx)]
    {:source (:source document)
     :source-id (:id document)
     :source-title (:title document)
     :source-url (:url document)
     :heading-id (:id heading)
     :heading-title (:title heading)
     :heading-url (:href heading)
     :text (ast-text node)
     :link p
     :target-key (link-target-key p)}))

(defn- add-link [idx link]
  (cond-> (update idx :links (fnil conj []) link)
    (:target-key link) (update-in [:backlinks (:target-key link)] (fnil conj []) link)))

(defn build-index
  "Build an index from ox-edn AST documents.

  DOCUMENTS can be root AST maps or {:ast ast :source path :url url} maps.
  Options:
  - :url-prefix defaults to /notes/
  - :url-for-document fn receiving {:ast :source :id :title :slug}."
  ([documents] (build-index {} documents))
  ([opts documents]
   (let [documents (map #(normalize-document % opts) documents)]
     (reduce
      (fn [idx document]
        (let [page (page-entry document)
              nodes (map second (walk-contexts document))
              entries (cons page
                            (keep (fn [node]
                                    (when (contains? #{:headline :target :radio-target} (:type node))
                                      (node-entry document node)))
                                  nodes))
              links (keep (fn [[ctx node]]
                            (when (= :link (:type node))
                              (link-entry document ctx node)))
                          (walk-contexts document))]
          (-> (reduce index-entry idx entries)
              (assoc-in [:pages (:source document)] page)
              (update :documents (fnil conj []) document)
              (#(reduce add-link % links)))))
      {:documents []
       :pages {}
       :sources {}
       :ids {}
       :custom-ids {}
       :titles {}
       :targets {}
       :links []
       :backlinks {}}
      documents))))

(defn lookup-target [index target-key]
  (let [[kind value] target-key]
    (case kind
      :id (get-in index [:ids value])
      :custom-id (get-in index [:custom-ids value])
      :target (first (get-in index [:targets value]))
      :title (first (get-in index [:titles value]))
      nil)))

(defn resolve-link
  "Resolve ox-edn link properties to an href using INDEX."
  [index link-props]
  (some->> (link-target-key link-props)
           (lookup-target index)
           :href))

(defn link-resolver
  "Return a renderer-compatible link resolver function."
  [index]
  (fn [link-props]
    (resolve-link index link-props)))

(defn backlinks-for
  "Return backlinks for TARGET.

  TARGET may be an id string, a target-key vector, or an indexed entry map."
  [index target]
  (let [target-key (cond
                     (vector? target) target
                     (map? target) (or (when-let [id (:id target)] [:id id])
                                       (when-let [custom-id (:custom-id target)] [:custom-id custom-id])
                                       (when-let [value (:value target)] [:target value])
                                       (when-let [title (:title target)] [:title title]))
                     :else [:id target])]
    (get-in index [:backlinks target-key] [])))

#?(:clj
   (defn read-edn-file [path]
     (edn/read-string (slurp path))))

#?(:clj
   (defn index-edn-files
     ([paths] (index-edn-files {} paths))
     ([opts paths]
      (build-index opts
                   (map (fn [path]
                          (let [value (read-edn-file path)]
                            {:source (or (envelope/source-path value) path)
                             :ast value}))
                        paths)))))
