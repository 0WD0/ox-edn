(ns ox-edn.static
  "Build a minimal static HTML site from ox-edn EDN files."
  (:require [clojure.edn :as edn]
            [clojure.java.io :as io]
            [clojure.pprint :as pprint]
            [clojure.string :as str]
            [ox-edn.envelope :as envelope]
            [ox-edn.html :as html]
            [ox-edn.index :as index]
            [ox-edn.render :as render]))

(def default-css
  "body{margin:0;font:16px/1.6 system-ui,-apple-system,BlinkMacSystemFont,Segoe UI,sans-serif;color:#172033;background:#f8fafc}a{color:#2563eb;text-decoration:none}a:hover{text-decoration:underline}.site-shell{display:grid;grid-template-columns:18rem minmax(0,1fr);min-height:100vh}.site-nav{background:#0f172a;color:#e2e8f0;padding:1.25rem;overflow:auto}.site-nav a{color:#e2e8f0;display:block;padding:.2rem 0}.site-nav .site-title{font-weight:700;margin-bottom:1rem}.site-main{max-width:58rem;padding:2rem 3rem;background:white}.ox-edn section{margin:1.25rem 0}.ox-edn h1,.ox-edn h2,.ox-edn h3{line-height:1.25}.ox-edn pre{overflow:auto;background:#0f172a;color:#e2e8f0;padding:1rem;border-radius:.5rem}.ox-edn code{background:#e2e8f0;padding:.1rem .25rem;border-radius:.25rem}.ox-edn pre code{background:transparent;padding:0}.ox-edn blockquote{border-left:4px solid #cbd5e1;margin-left:0;padding-left:1rem;color:#475569}.ox-edn table{border-collapse:collapse}.ox-edn td,.ox-edn th{border:1px solid #cbd5e1;padding:.25rem .5rem}.backlinks{margin-top:3rem;border-top:1px solid #e2e8f0;padding-top:1rem;color:#475569}.backlinks li{margin:.25rem 0}.page-list{columns:2;list-style:none;padding:0}.page-list li{break-inside:avoid;margin:.25rem 0}@media(max-width:800px){.site-shell{display:block}.site-nav{position:static}.site-main{padding:1.25rem}}")

(defn edn-files [dir]
  (->> (file-seq (io/file dir))
       (filter #(.isFile %))
       (filter #(str/ends-with? (.getName %) ".edn"))
       (sort-by #(.getPath %))))

(defn read-document [file]
  (let [value (edn/read-string (slurp file))]
    {:source (or (envelope/source-path value) (.getPath file))
     :ast value}))

(defn ensure-dir! [path]
  (.mkdirs (io/file path)))

(defn write-file! [path content]
  (ensure-dir! (.getParentFile (io/file path)))
  (spit path content))

(defn clean-url [url]
  (let [url (or url "/")]
    (if (str/starts-with? url "/") url (str "/" url))))

(defn url->path [output-dir url]
  (let [url (clean-url url)
        path (cond
               (= url "/") "index.html"
               (str/ends-with? url "/") (str (subs url 1) "index.html")
               (str/ends-with? url ".html") (subs url 1)
               :else (str (subs url 1) "/index.html"))]
    (.getPath (io/file output-dir path))))

(defn relative-root [url]
  (let [url (clean-url url)
        depth (count (remove str/blank? (str/split url #"/")))]
    (if (zero? depth) "." (str/join "/" (repeat depth "..")))))

(defn asset-url [page-url asset-path]
  (if (str/starts-with? asset-path "/")
    (str (relative-root page-url) asset-path)
    asset-path))

(defn page-link [entry]
  [:a {:href (:page-url entry)} (:page-title entry)])

(defn nav [index current-url]
  [:nav.site-nav
   [:div.site-title [:a {:href (asset-url current-url "/index.html")} "ox-edn docs"]]
   (for [page (sort-by :page-title (vals (:pages index)))]
     [:a {:href (:page-url page)
          :aria-current (when (= current-url (:page-url page)) "page")}
      (:page-title page)])])

(defn backlinks [index document]
  (let [target-keys (->> (get-in index [:sources (:source document)])
                         (mapcat (fn [entry]
                                   (concat
                                    (when-let [id (:id entry)] [[:id id]])
                                    (when-let [custom-id (:custom-id entry)] [[:custom-id custom-id]])
                                    (when-let [value (:value entry)] [[:target value]])
                                    (when-let [title (:title entry)] [[:title title]]))))
                         distinct)
        links (->> target-keys
                   (mapcat #(index/backlinks-for index %))
                   distinct
                   (remove #(= (:source %) (:source document))))]
    (when (seq links)
      [:aside.backlinks
       [:h2 "Backlinks"]
       [:ul
        (for [link links]
          [:li [:a {:href (or (:heading-url link) (:source-url link))}
                (or (:heading-title link) (:source-title link))]
           " — " (:text link)])]])))

(defn page-hiccup [opts index document]
  (let [page-title (:title document)
        page-url (:url document)
        resolver (index/link-resolver index)
        rendered (render/render-document {:resolve-link resolver} (:ast document))]
    [:html {:lang (or (:lang opts) "en")}
     [:head
      [:meta {:charset "utf-8"}]
      [:meta {:name "viewport" :content "width=device-width, initial-scale=1"}]
      [:title page-title]
      [:link {:rel "stylesheet" :href (asset-url page-url "/assets/site.css")}]]
     [:body
      [:div.site-shell
       (nav index page-url)
       [:main.site-main
        rendered
        (backlinks index document)]]]]))

(defn home-hiccup [opts index]
  [:html {:lang (or (:lang opts) "en")}
   [:head
    [:meta {:charset "utf-8"}]
    [:meta {:name "viewport" :content "width=device-width, initial-scale=1"}]
    [:title (or (:site-title opts) "ox-edn docs")]
    [:link {:rel "stylesheet" :href "assets/site.css"}]]
   [:body
    [:main.site-main
     [:h1 (or (:site-title opts) "ox-edn docs")]
     [:p "Generated from org-mode via ox-edn."]
     [:ul.page-list
      (for [page (sort-by :page-title (vals (:pages index)))]
        [:li [:a {:href (:page-url page)} (:page-title page)]])]]]])

(defn public-index [index]
  (select-keys index [:pages :ids :custom-ids :titles :targets :links :backlinks]))

(defn write-index! [output-dir index]
  (write-file! (.getPath (io/file output-dir "index.edn"))
               (with-out-str (pprint/pprint (public-index index)))))

(defn build-site!
  "Build static HTML from EDN files.

  Required opts:
  - :edn-dir
  - :output-dir

  Optional opts:
  - :url-prefix default /notes/
  - :site-title default ox-edn docs"
  [opts]
  (let [edn-dir (:edn-dir opts)
        output-dir (:output-dir opts)
        files (edn-files edn-dir)
        documents (map read-document files)
        index (index/build-index {:url-prefix (or (:url-prefix opts) "/notes/")} documents)]
    (ensure-dir! output-dir)
    (write-file! (.getPath (io/file output-dir "assets" "site.css")) default-css)
    (write-file! (.getPath (io/file output-dir "index.html"))
                 (html/document (home-hiccup opts index)))
    (doseq [document (:documents index)]
      (write-file! (url->path output-dir (:url document))
                   (html/document (page-hiccup opts index document))))
    (write-index! output-dir index)
    {:edn-files (count files)
     :pages (count (:documents index))
     :links (count (:links index))
     :backlink-groups (count (:backlinks index))
     :output-dir output-dir}))

(defn parse-args [args]
  (loop [args args
         opts {}]
    (if (empty? args)
      opts
      (let [[k v & rest] args]
        (recur rest (assoc opts (keyword (subs k 2)) v))))))

(defn -main [& args]
  (let [opts (parse-args args)
        summary (build-site! opts)]
    (println "Built site" summary)))
