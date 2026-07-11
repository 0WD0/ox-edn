(ns ox-edn.envelope
  "Validation and compatibility helpers for ox-edn envelope consumers."
  (:require [clojure.string :as str]))

(def schema-version 1)
(def supported-schema-versions #{schema-version})

(def required-envelope-keys
  [:ox-edn/schema-version
   :ox-edn/exporter
   :ox-edn/source
   :ox-edn/document
   :ox-edn/diagnostics])

(defn envelope? [value]
  (and (map? value) (contains? value :ox-edn/schema-version)))

(defn repo-relative-posix-path? [path]
  (and (string? path)
       (not (str/blank? path))
       (not (str/starts-with? path "/"))
       (not (re-find #"^[A-Za-z]:/" path))
       (not (str/includes? path "\\"))
       (not-any? #{"" "." ".."} (str/split path #"/" -1))))

(defn sha256? [digest]
  (and (string? digest) (boolean (re-matches #"[0-9a-f]{64}" digest))))

(defn diagnostic? [diagnostic]
  (let [{:keys [severity code message source-span node-type]} diagnostic]
    (and (map? diagnostic)
         (contains? #{:error :warning :info} severity)
         (keyword? code)
         (string? message)
         (map? source-span)
         (integer? (:begin source-span))
         (integer? (:end source-span))
         (<= 0 (:begin source-span) (:end source-span))
         (keyword? node-type))))

(defn validation-errors [value]
  (let [exporter (:ox-edn/exporter value)
        source (:ox-edn/source value)
        document (:ox-edn/document value)
        diagnostics (:ox-edn/diagnostics value)]
    (cond-> []
      (not (map? value))
      (conj {:code :ox-edn.consumer/not-a-map :path []})

      (and (map? value)
           (seq (remove #(contains? value %) required-envelope-keys)))
      (conj {:code :ox-edn.consumer/missing-envelope-key
             :path []
             :missing (vec (remove #(contains? value %)
                                   required-envelope-keys))})

      (not (contains? supported-schema-versions
                      (:ox-edn/schema-version value)))
      (conj {:code :ox-edn.consumer/unsupported-schema-version
             :path [:ox-edn/schema-version]
             :actual (:ox-edn/schema-version value)})

      (not (and (map? exporter)
                (= "ox-edn" (:name exporter))
                (string? (:version exporter))
                (string? (:emacs-version exporter))
                (string? (:org-version exporter))))
      (conj {:code :ox-edn.consumer/invalid-exporter
             :path [:ox-edn/exporter]})

      (not (and (map? source)
                (repo-relative-posix-path? (:path source))
                (sha256? (:sha256 source))
                (= "utf-8" (:encoding source))))
      (conj {:code :ox-edn.consumer/invalid-source
             :path [:ox-edn/source]})

      (not (and (map? document) (= :org-data (:type document))))
      (conj {:code :ox-edn.consumer/invalid-document
             :path [:ox-edn/document]})

      (not (and (vector? diagnostics) (every? diagnostic? diagnostics)))
      (conj {:code :ox-edn.consumer/invalid-diagnostics
             :path [:ox-edn/diagnostics]}))))

(defn validate!
  "Return VALUE when it is a supported envelope; otherwise throw ex-info."
  [value]
  (let [errors (validation-errors value)]
    (when (seq errors)
      (throw (ex-info "Invalid or unsupported ox-edn envelope"
                      {:errors errors
                       :supported-schema-versions supported-schema-versions})))
    value))

(defn document
  "Return the bare AST document from VALUE.
Legacy bare AST values pass through unchanged."
  [value]
  (if (envelope? value)
    (:ox-edn/document (validate! value))
    value))

(defn source-path
  "Return envelope source path, or nil for a legacy bare AST."
  [value]
  (when (envelope? value)
    (get-in (validate! value) [:ox-edn/source :path])))
