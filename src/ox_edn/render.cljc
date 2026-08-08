(ns ox-edn.render
  "Render ox-edn AST nodes to Hiccup data.

  The renderer is intentionally small and data-driven. Callers can
  override link resolution with {:resolve-link (fn [link-props] href)}."
  (:require [clojure.string :as str]
            [ox-edn.envelope :as envelope]))

(defn node-type [node]
  (:type node))

(defn props [node]
  (:properties node))

(declare render-node render-inline render-block)

(def inline-types
  #{:anonymous :bold :italic :underline :strike-through :code :verbatim
    :subscript :superscript :link :target :radio-target :entity
    :latex-fragment :export-snippet :macro :line-break :statistics-cookie
    :citation :citation-reference})

(defn- children [node]
  (:contents node))

(defn- hiccup
  ([tag children]
   (into [tag] children))
  ([tag attrs children]
   (into [tag attrs] children)))

(defn- render-children [opts node]
  (mapcat #(render-node opts %) (children node)))

(defn- text-content [node]
  (apply str (map #(if (string? %) % (or (-> % props :value) "")) (children node))))

(defn- node-value [node]
  (let [p (props node)]
    (or (:value p) (:raw-value p) (text-content node) "")))

(defn- value-name [value]
  (cond
    (keyword? value) (name value)
    (symbol? value) (name value)
    (string? value) value
    :else nil))

(defn- fragment-href [fragment]
  (some-> fragment str (str/replace #"\s+" "-") (->> (str "#"))))

(defn target-id [node]
  (let [p (props node)]
    (or (:ID p)
        (:CUSTOM_ID p)
        (:value p)
        (:raw-value p))))

(defn- resolved-fragment [link-props]
  (let [{:keys [resolved-id resolved-custom-id resolved-value]} (:resolved link-props)]
    (or resolved-id resolved-custom-id resolved-value)))

(defn default-link-href
  "Return a best-effort href for an ox-edn link properties map."
  [link-props]
  (let [{:keys [type path raw-link]} link-props]
    (or (fragment-href (resolved-fragment link-props))
        (case type
          ("http" "https" "ftp") (str type ":" path)
          "file" path
          "attachment" raw-link
          ("id" "custom-id" "fuzzy" "radio") (fragment-href path)
          raw-link))))

(defn link-href [opts link-props]
  (if-let [resolve-link (:resolve-link opts)]
    (or (resolve-link link-props)
        (default-link-href link-props))
    (default-link-href link-props)))

(defn- render-link-label [opts node]
  (let [rendered (seq (render-children opts node))]
    (or rendered
        [(or (:raw-link (props node)) (:path (props node)) "")])))

(defn- prepend-inline-marker [contents marker]
  (if-not marker
    contents
    (if-let [first-node (first contents)]
      (if (and (vector? first-node) (= :p (first first-node)))
        (let [attrs? (map? (second first-node))
              prefix (if attrs?
                       [(first first-node) (second first-node) marker]
                       [(first first-node) marker])
              body (if attrs? (drop 2 first-node) (rest first-node))]
          (into [(into prefix body)] (rest contents)))
        (into [marker] contents))
      [marker])))

(defn- render-list-item [opts node]
  (let [checkbox (:checkbox (props node))
        checkbox-node (case (value-name checkbox)
                        "on" [:input {:type "checkbox" :checked true :disabled true}]
                        "off" [:input {:type "checkbox" :disabled true}]
                        "trans" [:input {:type "checkbox"
                                         :class "org-checkbox-mixed"
                                         :data-indeterminate true
                                         :aria-checked "mixed"
                                         :disabled true}]
                        nil)
        contents (prepend-inline-marker (render-children opts node) checkbox-node)]
    (if-let [tag (:tag (props node))]
      [(hiccup :dt (render-node opts tag))
       (hiccup :dd contents)]
      [(hiccup :li contents)])))

(defn- list-tag [node]
  (case (value-name (:type (props node)))
    "ordered" :ol
    "descriptive" :dl
    :ul))

(defn- headline-tag [level]
  (keyword (str "h" (min 6 (max 1 (or level 1))))))

(defn- headline-attrs [node]
  (let [id (target-id node)
        tags (:tags (props node))]
    (cond-> {}
      id (assoc :id id)
      (seq tags) (assoc :data-tags (str/join " " tags)))))

(defn render-inline
  "Render an inline ox-edn NODE to a sequence of Hiccup/text values."
  [opts node]
  (if (string? node)
    [node]
    (case (node-type node)
      :anonymous (render-children opts node)
      :bold [(hiccup :strong (render-children opts node))]
      :italic [(hiccup :em (render-children opts node))]
      :underline [(hiccup :span.underline (render-children opts node))]
      :strike-through [(hiccup :del (render-children opts node))]
      :code [[:code (text-content node)]]
      :verbatim [[:code.verbatim (text-content node)]]
      :subscript [(hiccup :sub (render-children opts node))]
      :superscript [(hiccup :sup (render-children opts node))]
      :link [(hiccup :a {:href (link-href opts (props node))}
                      (render-link-label opts node))]
      :target [[:span {:id (target-id node) :data-org-target true}]]
      :radio-target [[:span {:id (target-id node) :data-org-radio-target true}
                      (or (-> node props :value) "")]]
      :entity [(or (-> node props :utf-8) (-> node props :name) "")]
      :latex-fragment [[:span.math (or (-> node props :value) "")]]
      :export-snippet []
      :macro [(or (-> node props :raw-value) "")]
      :line-break [[:br]]
      :statistics-cookie [(or (-> node props :value) "")]
      :citation [(hiccup :span.citation (render-children opts node))]
      :citation-reference [(or (-> node props :key) "")]
      (render-children opts node))))

(defn render-block
  "Render a block-level ox-edn NODE to a sequence of Hiccup values."
  [opts node]
  (if (string? node)
    [node]
    (case (node-type node)
      :org-data (render-children opts node)
      :section (render-children opts node)
      :paragraph [(hiccup :p (render-children opts node))]
      :headline (let [p (props node)
                      title (:title p)
                      title-content (if title
                                      (render-inline opts title)
                                      [(:raw-value p)])]
                  [(into [:section (headline-attrs node)
                          (hiccup (headline-tag (:level p)) title-content)]
                         (render-children opts node))])
      :plain-list [(hiccup (list-tag node) (render-children opts node))]
      :item (render-list-item opts node)
      :src-block [[:pre [:code {:class (some-> node props :language)} (or (-> node props :value) "")]]]
      :example-block [[:pre.example (or (-> node props :value) "")]]
      :quote-block [(hiccup :blockquote (render-children opts node))]
      :verse-block [[:pre.verse (or (-> node props :value) (text-content node))]]
      :center-block [(hiccup :div.center (render-children opts node))]
      :special-block [(hiccup :div.special-block (render-children opts node))]
      :export-block []
      :comment []
      :comment-block []
      :property-drawer []
      :drawer []
      :planning []
      :clock []
      :keyword []
      :horizontal-rule [[:hr]]
      :fixed-width [[:pre.fixed-width (or (-> node props :value) "")]]
      :table [[:table (hiccup :tbody (render-children opts node))]]
      :table-row [(hiccup :tr (render-children opts node))]
      :table-cell [(hiccup :td (render-children opts node))]
      :footnote-definition [(hiccup :aside.footnote (render-children opts node))]
      :footnote-reference [[:sup.footnote-ref (or (-> node props :label) "*")]]
      :timestamp [[:time (or (-> node props :raw-value) (-> node props :value) "")]]
      (if (contains? inline-types (node-type node))
        (render-inline opts node)
        (render-children opts node)))))

(defn render-node
  "Render NODE to a sequence of Hiccup/text values."
  ([node] (render-node {} node))
  ([opts node]
   (render-block opts node)))

(defn render-document
  "Render a root ox-edn AST map to a single Hiccup container."
  ([node] (render-document {} node))
  ([opts node]
   (into [:div.ox-edn] (render-node opts (envelope/document node)))))
