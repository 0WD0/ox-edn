;;; ox-edn.el --- Org AST → EDN exporter  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Author: pi
;; Keywords: org, edn, clojure, clojurescript
;; Package-Requires: ((emacs "28.1") (org "9.6"))
;; Version: 0.3.0

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Export Org mode buffers to EDN (Extensible Data Notation), the
;; native data format of Clojure/ClojureScript.
;;
;; Unlike Markdown-based exporters, this exporter preserves the
;; org-element AST as structured data:
;;
;;   Org source -> org-element AST -> EDN -> ClojureScript renderer
;;
;; Usage:
;;   M-x ox-edn-export-buffer
;;   M-x ox-edn-export-subtree
;;   (ox-edn-export-file "input.org" "output.edn")

;;; Code:

(require 'cl-lib)
(require 'org)
(require 'org-element)
(require 'seq)
(require 'subr-x)

(defconst ox-edn-version "0.3.0"
  "Current ox-edn package version.")

(defconst ox-edn-schema-version 1
  "Current version of the production envelope schema.")

(defconst ox-edn-property-policy-version 1
  "Version of the skipped-property and property-serialization policy.")

(define-error 'ox-edn-strict-error "ox-edn strict export failed")
(define-error 'ox-edn-source-error "ox-edn source metadata is invalid")


;;; Customization

(defgroup ox-edn nil
  "Org AST to EDN export."
  :group 'org-export)

(defcustom ox-edn-skip-properties
  '(:parent                         ; circular reference
    :buffer                         ; buffer object, not serializable
    :structure                      ; plain-list internals, large/circular-ish
    :standard-properties            ; org-element implementation detail
    :secondary                      ; handled explicitly
    :deferred                       ; org-element implementation detail
    :cached
    :fragile-cache                  ; org-element property cache, non-serializable
    :robust-cache                   ; org-element property cache, non-serializable
    :org-element--cache-sync-key
    :mode
    :granularity
    :robust-begin
    :robust-end
    :true-level)
  "Properties to omit from EDN output.
These are either circular, non-serializable, or org-element
implementation details."
  :type '(repeat symbol)
  :group 'ox-edn)

(defcustom ox-edn-render-secondary-properties
  '(:title :tag :prefix :suffix)
  "Secondary properties to preserve as nested AST values.
Org stores some parsed inline syntax in properties instead of node
contents.  Important examples are headline `:title', description-list
item `:tag', and citation prefix/suffix values."
  :type '(repeat symbol)
  :group 'ox-edn)

(defcustom ox-edn-include-position-properties t
  "When non-nil, include source position properties like `:begin' and `:end'."
  :type 'boolean
  :group 'ox-edn)

(defcustom ox-edn-pretty-print t
  "When non-nil, pretty-print generated EDN."
  :type 'boolean
  :group 'ox-edn)

(defcustom ox-edn-resolve-links t
  "When non-nil, resolve fuzzy, custom-id, and radio links.
Adds a `:resolved' property to link nodes with the resolved target
type, value, ID, and custom-id.  Requires `ox' (Org export
framework)."
  :type 'boolean
  :group 'ox-edn)

(defcustom ox-edn-fontify-src-blocks t
  "When non-nil, attach Emacs font-lock metadata to source blocks.

The exporter asks Org for the effective major mode with
`org-src-get-lang-mode', fontifies the block in a temporary buffer, and
serializes only semantic face names and source offsets.  This intentionally
respects the running Emacs configuration, including Doom/user language-mode
mappings.  Theme colors, font objects, overlays, and other display state are
deliberately not part of the envelope."
  :type 'boolean
  :group 'ox-edn)

(defcustom ox-edn-embed-latex-previews t
  "When non-nil, attach cached/generated SVG previews to LaTeX AST nodes.

ox-edn delegates preview hashing, persistent caching, preamble construction,
equation numbering, and image generation to Org's
`org-latex-preview-cache-images'.  Cached previews are reused before any
external LaTeX process is started.  Only SVG contents and portable geometry
metadata are serialized; machine-local cache paths are never exported."
  :type 'boolean
  :group 'ox-edn)

(defcustom ox-edn-latex-preview-process 'dvisvgm
  "Org LaTeX preview process used for embedded preview metadata.

The production Web renderer requires SVG, so the default is `dvisvgm'."
  :type 'symbol
  :group 'ox-edn)

(defcustom ox-edn-generated-header t
  "When non-nil, add comments to legacy bare-AST output.
Envelope v1 output never includes a generated header or timestamp."
  :type 'boolean
  :group 'ox-edn)

(defcustom ox-edn-diagnostic-policy 'strict
  "Policy used by envelope v1 exports.
`strict' fails the export when an error diagnostic is produced.
`warn' downgrades errors to warnings and emits an incomplete envelope."
  :type '(choice (const :tag "Fail on errors" strict)
                 (const :tag "Emit warnings" warn))
  :group 'ox-edn)

(defconst ox-edn--position-properties
  '(:begin :post-affiliated :contents-begin :contents-end :end :post-blank)
  "Source position properties produced by org-element.")

(defconst ox-edn--node-types
  (append org-element-all-elements org-element-all-objects '(org-data))
  "All Org node types that ox-edn treats as structured AST nodes.")

(defvar ox-edn--resolve-info nil
  "Dynamic variable holding the `info' plist for link resolution.
Bound around EDN generation when `ox-edn-resolve-links' is non-nil.")

(defvar ox-edn--diagnostics-enabled nil
  "Non-nil while rendering a versioned envelope.")

(defvar ox-edn--diagnostics nil
  "Diagnostics accumulated during the current envelope export.")

(defvar ox-edn--current-node nil
  "Org node whose property or value is currently being rendered.")

(defvar ox-edn--current-property nil
  "Property whose value is currently being rendered.")

(defvar ox-edn--source-length nil
  "Character length of the source used by the current export.")

(defvar ox-edn--source-path nil
  "Repository-relative path used by the current envelope export.")

(defmacro ox-edn--with-ephemeral-buffer (&rest body)
  "Evaluate BODY in a build-only temporary buffer and destroy it silently.

This differs from `with-temp-buffer' in one important way for ox-edn: exports
may run inside a user's interactive Emacs daemon through `emacsclient'.  Doom
and major modes can install kill queries, and parsing/font-lock setup may leave
the buffer modified or attach a file name.  Cleanup therefore removes all
save/query state before killing the scratch buffer, on both success and error
paths."
  (declare (indent 0) (debug t))
  `(let ((buffer (generate-new-buffer " *ox-edn-temp*")))
     (unwind-protect
         (with-current-buffer buffer
           ,@body)
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (setq-local kill-buffer-query-functions nil)
           (setq buffer-offer-save nil
                 buffer-file-name nil)
           (set-buffer-modified-p nil))
         (kill-buffer buffer)))))


;;; Diagnostics

(defun ox-edn--raw-property (property node)
  "Read PROPERTY from NODE without producing another diagnostic."
  (condition-case nil
      (org-element-property property node nil 'force)
    (error nil)))

(defun ox-edn--diagnostic-node-type (node)
  "Return a diagnostic keyword describing NODE's type."
  (cond
   ((stringp node) :plain-text)
   ((and (consp node) (symbolp (car node)))
    (intern (concat ":" (symbol-name (car node)))))
   (t :unknown)))

(defun ox-edn--diagnostic-source-span (node)
  "Return a stable source-span alist for NODE."
  (let ((begin (and node (ox-edn--raw-property :begin node)))
        (end (and node (ox-edn--raw-property :end node))))
    (list (cons :begin (if (integerp begin) begin 0))
          (cons :end (if (integerp end) end 0)))))

(defun ox-edn--report-diagnostic (severity code message
                                           &optional node property)
  "Record a diagnostic with SEVERITY, CODE, and MESSAGE.
NODE and PROPERTY default to the current rendering context.  In warn
policy, error diagnostics are downgraded to warnings."
  (when ox-edn--diagnostics-enabled
    (let* ((node (or node ox-edn--current-node))
           (property (or property ox-edn--current-property))
           (severity (if (and (eq ox-edn-diagnostic-policy 'warn)
                              (eq severity :error))
                         :warning
                       severity)))
      (push (delq nil
                  (list (cons :severity severity)
                        (cons :code code)
                        (cons :message message)
                        (cons :source-span
                              (ox-edn--diagnostic-source-span node))
                        (cons :node-type
                              (ox-edn--diagnostic-node-type node))
                        (when property (cons :property property))))
            ox-edn--diagnostics))))

(defun ox-edn--diagnostic-sort-key (diagnostic)
  "Return a deterministic sort key for DIAGNOSTIC."
  (let ((span (alist-get :source-span diagnostic)))
    (format "%012d|%012d|%s|%s|%s"
            (or (alist-get :begin span) 0)
            (or (alist-get :end span) 0)
            (symbol-name (alist-get :severity diagnostic))
            (symbol-name (alist-get :code diagnostic))
            (let ((property (alist-get :property diagnostic)))
              (if property (symbol-name property) "")))))

(defun ox-edn--sorted-diagnostics ()
  "Return accumulated diagnostics in deterministic order."
  (sort (copy-sequence ox-edn--diagnostics)
        (lambda (left right)
          (string< (ox-edn--diagnostic-sort-key left)
                   (ox-edn--diagnostic-sort-key right)))))

(defun ox-edn--error-diagnostics-p (diagnostics)
  "Return non-nil when DIAGNOSTICS contains an error."
  (seq-some (lambda (diagnostic)
              (eq :error (alist-get :severity diagnostic)))
            diagnostics))


;;; EDN primitives

(defun ox-edn--indent (level)
  "Return indentation string for LEVEL."
  (make-string (* 2 (max 0 level)) ?\s))

(defun ox-edn--edn-str (s)
  "Escape and quote string S for EDN.
Text properties are stripped."
  (setq s (substring-no-properties (or s "")))
  (concat
   "\""
   (mapconcat
    (lambda (ch)
      (pcase ch
        (?\\ "\\\\")
        (?\" "\\\"")
        (?\n "\\n")
        (?\r "\\r")
        (?\t "\\t")
        (8 "\\b")
        (12 "\\f")
        (_ (char-to-string ch))))
    s "")
   "\""))

(defun ox-edn--edn-keyword (kw)
  "Format KW as an EDN keyword."
  (format ":%s"
          (if (keywordp kw)
              (substring (symbol-name kw) 1)
            (symbol-name kw))))

(defun ox-edn--edn-symbol (sym)
  "Format SYM as an EDN symbol or keyword."
  (if (keywordp sym)
      (ox-edn--edn-keyword sym)
    (symbol-name sym)))

(defun ox-edn--org-node-p (value)
  "Return non-nil when VALUE is an Org AST node list.
Strings are also Org nodes, but this predicate is intended for lists."
  (when (consp value)
    (let ((car (car value)))
      (cond
       ;; Typed node: (SYMBOL PROPERTIES . CONTENTS)
       ((and (symbolp car)
             (or (eq car 'org-data)
                 (memq car ox-edn--node-types)))
        t)
       ;; Anonymous node (secondary string): first element is plain
       ;; text or a typed object node.
       ((or (stringp car)
            (and (consp car)
                 (symbolp (car car))
                 (or (eq (car car) 'org-data)
                     (memq (car car) ox-edn--node-types))))
        t)
       (t nil)))))


;;; Property extraction

(defun ox-edn--skip-property-p (prop node &optional secondary)
  "Return non-nil when PROP from NODE should not be exported.
SECONDARY, when supplied, is NODE's already-resolved secondary list."
  (or (memq prop '(:fragile-cache :robust-cache))
      (memq prop ox-edn-skip-properties)
      (and (not ox-edn-include-position-properties)
           (memq prop ox-edn--position-properties))
      (and (memq prop secondary)
           (not (memq prop ox-edn-render-secondary-properties)))))

(defun ox-edn--safe-property (prop node)
  "Return resolved PROP value in NODE, reporting resolution failures."
  (condition-case _err
      ;; FORCE resolves deferred properties in newer org-element.
      (org-element-property prop node nil 'force)
    (error
     (ox-edn--report-diagnostic
      :error :ox-edn/property-read-error
      (format "Failed to read Org property %s" prop)
      node prop)
     nil)))

(defun ox-edn--resolve-link-target (link)
  "Resolve LINK to its target using Org export resolution.
Return an alist of (:resolved-type . TYPE) (:resolved-value . VAL)
etc., or nil if resolution fails or is unavailable."
  (when (and ox-edn--resolve-info
             (fboundp 'org-export-resolve-link))
    (condition-case nil
        (let* ((link-type (org-element-property :type link))
               (resolved
                (pcase link-type
                  ((or "custom-id" "id")
                   (condition-case nil
                       (when (fboundp 'org-export-resolve-id-link)
                         (org-export-resolve-id-link link ox-edn--resolve-info))
                     (org-link-broken nil)))
                  ("fuzzy"
                   (or (condition-case nil
                           (when (fboundp 'org-export-resolve-fuzzy-link)
                             (org-export-resolve-fuzzy-link link ox-edn--resolve-info))
                         (org-link-broken nil))
                       (condition-case nil
                           (when (fboundp 'org-export-resolve-radio-link)
                             (org-export-resolve-radio-link link ox-edn--resolve-info))
                         (error nil))))
                  ("radio"
                   (condition-case nil
                       (when (fboundp 'org-export-resolve-radio-link)
                         (org-export-resolve-radio-link link ox-edn--resolve-info))
                     (error nil)))
                  (_ nil)))
               (target-type (and resolved
                                 (intern (format ":%s" (org-element-type resolved)))))
               (target-value (and resolved
                                  (or (org-element-property :value resolved)
                                      (org-element-property :raw-value resolved))))
               (target-id (and resolved (org-element-property :ID resolved)))
               (target-custom-id (and resolved (org-element-property :CUSTOM_ID resolved)))
               (target-begin (and resolved (org-element-property :begin resolved)))
               (target-end (and resolved (org-element-property :end resolved)))
               (target-node-key
                (and target-type
                     (integerp target-begin)
                     (integerp target-end)
                     (format "%s@%d:%d"
                             (substring (symbol-name target-type) 1)
                             target-begin target-end))))
          (when target-type
            (delq nil
                  (list (cons :resolved-type target-type)
                        (when target-value
                          (cons :resolved-value target-value))
                        (when target-id
                          (cons :resolved-id target-id))
                        (when target-custom-id
                          (cons :resolved-custom-id target-custom-id))
                        (when (integerp target-begin)
                          (cons :resolved-begin target-begin))
                        (when (integerp target-end)
                          (cons :resolved-end target-end))
                        (when target-node-key
                          (cons :resolved-node-key target-node-key))))))
      (org-link-broken nil)
      (error nil))))

(defun ox-edn--semantic-face-symbols (value)
  "Return semantic face symbols contained in face VALUE.

Anonymous face attribute plists are intentionally ignored except for any
named faces they inherit.  This keeps theme-specific colors out of the
content envelope."
  (let (faces)
    (cl-labels ((collect (item)
                  (cond
                   ((and (symbolp item) item
                         (not (keywordp item))
                         (facep item))
                    (push item faces))
                   ((consp item)
                    (mapc #'collect item)))))
      (collect value))
    (delete-dups (nreverse faces))))

(defun ox-edn--font-lock-faces-at (position)
  "Return semantic face names applying at POSITION in the current buffer."
  (delete-dups
   (mapcar #'symbol-name
           (append
            (ox-edn--semantic-face-symbols
             (get-text-property position 'face))
            (ox-edn--semantic-face-symbols
             (get-text-property position 'font-lock-face))))))

(defun ox-edn--font-lock-runs ()
  "Return non-empty semantic font-lock runs for the current buffer.

Offsets are zero-based, half-open character offsets into the source block
text.  Runs never overlap; unstyled gaps are omitted."
  (let ((position (point-min))
        (limit (point-max))
        runs)
    (while (< position limit)
      (let* ((face-next (or (next-single-property-change
                             position 'face nil limit)
                            limit))
             (font-lock-next (or (next-single-property-change
                                  position 'font-lock-face nil limit)
                                 limit))
             (next (min face-next font-lock-next))
             (faces (ox-edn--font-lock-faces-at position)))
        (when faces
          (push (list (cons :start (1- position))
                      (cons :end (1- next))
                      (cons :faces (vconcat faces)))
                runs))
        (setq position next)))
    (vconcat (nreverse runs))))

(defun ox-edn--fontify-src-block (node)
  "Return semantic Emacs font-lock metadata for source block NODE.

The effective major mode comes from Org itself, so a running configured
Emacs can contribute mappings installed by Doom or the user's config.
Major-mode hooks are suppressed while fontifying build-only temporary
buffers, avoiding side effects such as starting LSP clients."
  (let* ((language (ox-edn--safe-property :language node))
         (source (or (ox-edn--safe-property :value node) "")))
    (when (and ox-edn-fontify-src-blocks
               (stringp language)
               (not (string-empty-p language)))
      (condition-case err
          (progn
            (require 'org-src)
            (let ((mode (and (fboundp 'org-src-get-lang-mode)
                             (org-src-get-lang-mode language))))
              (if (not (and (symbolp mode) (fboundp mode)))
                  nil
                (ox-edn--with-ephemeral-buffer
                  (insert source)
                  ;; Build-only temporary buffers must not start LSP clients or
                  ;; run other user hooks. The major mode itself still installs
                  ;; its syntax/font-lock setup.
                  (cl-letf (((symbol-function 'run-mode-hooks)
                             (lambda (&rest _hooks) nil)))
                    (funcall mode))
                  (font-lock-ensure (point-min) (point-max))
                  (list (cons :provider :emacs-font-lock)
                        (cons :mode (symbol-name mode))
                        (cons :runs (ox-edn--font-lock-runs)))))))
        (error
         (ox-edn--report-diagnostic
          :warning :ox-edn/src-font-lock-error
          (format "Emacs font-lock failed for Org language %s: %s"
                  language (error-message-string err))
          node)
         nil)))))

(defun ox-edn--read-svg-preview (path)
  "Read dvisvgm preview at PATH and return portable SVG metadata."
  (when (and (stringp path)
             (file-readable-p path)
             (string-equal (downcase (or (file-name-extension path) "")) "svg"))
    (with-temp-buffer
      (insert-file-contents path)
      (let* ((svg (buffer-string))
             (bytes (encode-coding-string svg 'utf-8-unix)))
        (list (cons :provider :org-latex-preview)
              (cons :process ox-edn-latex-preview-process)
              (cons :format :svg)
              (cons :sha256 (secure-hash 'sha256 bytes))
              (cons :svg svg))))))

(defun ox-edn--latex-preview-metadata (path-info)
  "Convert Org LaTeX preview PATH-INFO into portable Envelope metadata."
  (when-let* ((path (car-safe path-info))
              (preview (ox-edn--read-svg-preview path)))
    (let ((info (cdr path-info)))
      (append preview
              (delq nil
                    (list (when (numberp (plist-get info :width))
                            (cons :width (plist-get info :width)))
                          (when (numberp (plist-get info :height))
                            (cons :height (plist-get info :height)))
                          (when (numberp (plist-get info :depth))
                            (cons :depth (plist-get info :depth)))))))))

(defun ox-edn--attach-latex-previews (tree)
  "Attach cache-first Org SVG preview metadata to LaTeX nodes in TREE."
  (when ox-edn-embed-latex-previews
    ;; Preview enrichment is optional metadata.  A malformed synthetic AST must
    ;; still reach ox-edn's normal strict diagnostics instead of failing while
    ;; merely searching for LaTeX nodes.
    (let ((elements (condition-case nil
                        (org-element-map tree '(latex-fragment latex-environment)
                          #'identity)
                      (error nil))))
      (when elements
        (condition-case err
            (progn
              (require 'org-latex-preview)
              (let ((previews
                     (org-latex-preview-cache-images
                      tree nil :processing-type ox-edn-latex-preview-process)))
                (dolist (element elements)
                  (if-let* ((metadata
                             (ox-edn--latex-preview-metadata
                              (gethash element previews))))
                      (org-element-put-property
                       element :ox-edn/latex-preview metadata)
                    (ox-edn--report-diagnostic
                     :warning :ox-edn/latex-preview-missing
                     "Org did not produce an SVG preview for this LaTeX node"
                     element)))))
          (error
           (dolist (element elements)
             (ox-edn--report-diagnostic
              :warning :ox-edn/latex-preview-error
              (format "Org LaTeX SVG preview failed: %s"
                      (error-message-string err))
              element)))))))
  tree)

(defun ox-edn--get-properties (node)
  "Extract serializable properties from NODE.
Return an alist of (PROPERTY . VALUE) pairs."
  (let ((props nil)
        (seen (make-hash-table :test #'eq))
        (ox-edn--current-node node))
    (when (and (org-element-type node)
               (not (org-element-type-p node 'plain-text)))
      (let ((secondary (ox-edn--safe-property :secondary node)))
        (condition-case _err
            (org-element-properties-mapc
             (lambda (prop _value _node)
               (unless (or (gethash prop seen)
                           (ox-edn--skip-property-p prop node secondary))
                 (puthash prop t seen)
                 (let ((value (if (and ox-edn--diagnostics-enabled
                                       ox-edn--source-path
                                       (eq prop :path)
                                       (org-element-type-p node 'org-data))
                                  ox-edn--source-path
                                (ox-edn--safe-property prop node))))
                   ;; Omit nil properties to keep output compact.  Nil in
                   ;; org-element generally means "not present".
                   (when value
                     (push (cons prop value) props)))))
             node 'force)
          (error
           (ox-edn--report-diagnostic
            :error :ox-edn/property-enumeration-error
            "Failed to enumerate Org node properties" node))))
      ;; Resolve fuzzy/custom-id/radio links.  A missing target is a warning:
      ;; cross-document resolution remains the downstream compiler's job.
      (when (and ox-edn-resolve-links
                 (org-element-type-p node 'link))
        (let* ((link-type (ox-edn--safe-property :type node))
               (resolved (ox-edn--resolve-link-target node)))
          (if resolved
              (push (cons :resolved resolved) props)
            (when (member link-type '("custom-id" "id" "fuzzy" "radio"))
              (ox-edn--report-diagnostic
               :warning :ox-edn/unresolved-link
               (format "Link target was not resolved for type %s" link-type)
               node)))))
      (when (and ox-edn-fontify-src-blocks
                 (org-element-type-p node 'src-block))
        (let ((font-lock (ox-edn--fontify-src-block node)))
          (when font-lock
            (push (cons :ox-edn/font-lock font-lock) props)))))
    (setq props (nreverse props))
    (if ox-edn--diagnostics-enabled
        (sort props (lambda (left right)
                      (string< (symbol-name (car left))
                               (symbol-name (car right)))))
      props)))


;;; EDN rendering

(defun ox-edn--alist-p (value)
  "Return non-nil if VALUE is a property alist (list of keyword conses)."
  (and (proper-list-p value)
       (cl-every (lambda (x)
                   (and (consp x)
                        (or (keywordp (car x)) (symbolp (car x)))))
                 value)))

(defun ox-edn--typed-node-shape-p (value)
  "Return non-nil when VALUE looks like a typed Org node.
This intentionally recognizes unknown node types so strict exports can
diagnose them instead of silently stringifying them."
  (and (proper-list-p value)
       (symbolp (car value))
       (consp (cdr value))
       (or (null (cadr value)) (listp (cadr value)))))

(defun ox-edn--finite-float-p (value)
  "Return non-nil when VALUE has a portable EDN float representation."
  (string-match-p
   "\\`[-+]?[0-9]+\\(?:\\.[0-9]+\\)?\\(?:e[-+]?[0-9]+\\)?\\'"
   (downcase (number-to-string value))))

(defun ox-edn--unsupported-value-to-edn (value reason)
  "Handle unsupported VALUE with stable diagnostic REASON."
  (if ox-edn--diagnostics-enabled
      (progn
        (ox-edn--report-diagnostic
         :error :ox-edn/unserializable-value
         (format "%s (value type: %s)" reason (type-of value)))
        "nil")
    (ox-edn--edn-str (format "(unserializable: %S)" value))))

(defun ox-edn--value-to-edn (value indent)
  "Convert VALUE to EDN at INDENT level."
  (cond
   ((null value) "nil")
   ((eq value t) "true")
   ((keywordp value) (ox-edn--edn-keyword value))
   ((stringp value) (ox-edn--edn-str value))
   ((integerp value) (number-to-string value))
   ((floatp value)
    (if (ox-edn--finite-float-p value)
        (number-to-string value)
      (ox-edn--unsupported-value-to-edn
       value "Non-finite float cannot be represented as portable EDN")))
   ((symbolp value) (ox-edn--edn-symbol value))
   ((vectorp value)
    (ox-edn--seq-to-edn (append value nil) indent))
   ((ox-edn--org-node-p value)
    (ox-edn--node-to-edn value indent))
   ((ox-edn--typed-node-shape-p value)
    (ox-edn--node-to-edn value indent))
   ((ox-edn--alist-p value)
    (ox-edn--properties-to-edn value indent))
   ((proper-list-p value)
    (ox-edn--seq-to-edn value indent))
   ((consp value)
    (if ox-edn--diagnostics-enabled
        (ox-edn--unsupported-value-to-edn
         value "Dotted pair has no declared ox-edn representation")
      ;; Preserve the legacy behavior for bare AST callers.
      (ox-edn--edn-str (prin1-to-string value))))
   (t
    (ox-edn--unsupported-value-to-edn
     value "Value has no declared ox-edn representation"))))

(defun ox-edn--seq-to-edn (items indent)
  "Render ITEMS as an EDN vector at INDENT level."
  (if ox-edn-pretty-print
      (if items
          (let ((child-indent (ox-edn--indent (1+ indent))))
            (concat "["
                    (mapconcat
                     (lambda (item)
                       (concat "\n" child-indent
                               (ox-edn--value-to-edn item (1+ indent))))
                     items "")
                    "\n" (ox-edn--indent indent) "]"))
        "[]")
    (format "[%s]"
            (string-join
             (mapcar (lambda (item)
                       (ox-edn--value-to-edn item indent))
                     items)
             " "))))

(defun ox-edn--properties-to-edn (props indent)
  "Render property alist PROPS as an EDN map at INDENT level."
  (if (null props)
      "{}"
    (if ox-edn-pretty-print
        (let ((entry-indent (ox-edn--indent (1+ indent))))
          (concat "{"
                  (mapconcat
                   (lambda (pair)
                     (let ((ox-edn--current-property (car pair)))
                       (format "\n%s%s %s"
                               entry-indent
                               (ox-edn--edn-keyword (car pair))
                               (ox-edn--value-to-edn (cdr pair) (1+ indent)))))
                   props "")
                  "\n" (ox-edn--indent indent) "}"))
      (format "{%s}"
              (string-join
               (mapcar (lambda (pair)
                         (let ((ox-edn--current-property (car pair)))
                           (format "%s %s"
                                   (ox-edn--edn-keyword (car pair))
                                   (ox-edn--value-to-edn (cdr pair) indent))))
                       props)
               ", ")))))

(defun ox-edn--contents-to-edn (node indent)
  "Render NODE contents as an EDN vector at INDENT level.
Return nil when NODE has no contents."
  (let ((children (condition-case _err
                      (org-element-contents node)
                    (error
                     (ox-edn--report-diagnostic
                      :error :ox-edn/node-contents-error
                      "Failed to read Org node contents" node)
                     nil))))
    (when children
      (ox-edn--seq-to-edn children indent))))

(defun ox-edn--node-map-to-edn (type props contents indent)
  "Render node TYPE, PROPS, and pre-rendered CONTENTS at INDENT."
  (let ((entries
         (delq nil
               (list (cons :type (ox-edn--edn-keyword type))
                     (when props
                       (cons :properties
                             (ox-edn--properties-to-edn props (1+ indent))))
                     (when contents (cons :contents contents))))))
    (if ox-edn-pretty-print
        (let ((entry-indent (ox-edn--indent (1+ indent))))
          (concat "{"
                  (mapconcat
                   (lambda (entry)
                     (format "\n%s%s %s"
                             entry-indent
                             (ox-edn--edn-keyword (car entry))
                             (cdr entry)))
                   entries "")
                  "\n" (ox-edn--indent indent) "}"))
      (format "{%s}"
              (string-join
               (mapcar (lambda (entry)
                         (format "%s %s"
                                 (ox-edn--edn-keyword (car entry))
                                 (cdr entry)))
                       entries)
               ", ")))))

(defun ox-edn--node-to-edn (node &optional indent-level)
  "Convert Org AST NODE to EDN.
INDENT-LEVEL is used only for pretty printing."
  (let ((indent (or indent-level 0)))
    (cond
     ((stringp node)
      (ox-edn--edn-str node))

     ((and (not (ox-edn--org-node-p node))
           (ox-edn--typed-node-shape-p node))
      (let ((ox-edn--current-node node)
            (type (car node)))
        (ox-edn--report-diagnostic
         :error :ox-edn/unknown-node-type
         (format "Unknown Org node type: %s" type) node)
        (ox-edn--node-map-to-edn
         type nil
         (when (cddr node) (ox-edn--seq-to-edn (cddr node) indent))
         indent)))

     ((not (ox-edn--org-node-p node))
      (if ox-edn--diagnostics-enabled
          (ox-edn--unsupported-value-to-edn
           node "Non-node value appeared in the Org AST")
        (ox-edn--edn-str (prin1-to-string node))))

     (t
      (let* ((ox-edn--current-node node)
             (type (org-element-type node t))
             (type (if (eq type 'anonymous) 'anonymous type))
             (props (unless (eq type 'anonymous)
                      (ox-edn--get-properties node)))
             (contents (ox-edn--contents-to-edn node indent)))
        (ox-edn--node-map-to-edn type props contents indent))))))


;;; Envelope v1 validation and rendering

(defun ox-edn--validate-position-value (property value begin end node)
  "Validate position PROPERTY VALUE against BEGIN and END for NODE."
  (when (and value
             (or (not (integerp value))
                 (and (integerp begin) (< value begin))
                 (and (integerp end) (> value end))))
    (ox-edn--report-diagnostic
     :error :ox-edn/invalid-source-span
     (format "Position %s is outside its node span" property)
     node property)))

(defun ox-edn--validate-node-spans (node &optional parent-begin parent-end)
  "Validate NODE and descendant spans within optional parent bounds."
  (when (and (ox-edn--org-node-p node)
             (not (stringp node)))
    (let* ((ox-edn--current-node node)
           (type (org-element-type node t))
           (anonymous (eq type 'anonymous))
           (begin (unless anonymous (ox-edn--safe-property :begin node)))
           (end (unless anonymous (ox-edn--safe-property :end node)))
           (max-end (and ox-edn--source-length (1+ ox-edn--source-length))))
      (unless anonymous
        (if (and (integerp begin) (integerp end))
            (progn
              (when (or (< begin 1)
                        (< end begin)
                        (and max-end (> end max-end))
                        (and (integerp parent-begin) (< begin parent-begin))
                        (and (integerp parent-end) (> end parent-end)))
                (ox-edn--report-diagnostic
                 :error :ox-edn/invalid-source-span
                 "Node source span is reversed, out of bounds, or outside its parent"
                 node))
              (let ((contents-begin
                     (ox-edn--safe-property :contents-begin node))
                    (contents-end
                     (ox-edn--safe-property :contents-end node)))
                (when (not (eq (null contents-begin) (null contents-end)))
                  (ox-edn--report-diagnostic
                   :error :ox-edn/invalid-source-span
                   "Node has only one contents span boundary" node))
                (ox-edn--validate-position-value
                 :contents-begin contents-begin begin end node)
                (ox-edn--validate-position-value
                 :contents-end contents-end begin end node)
                (when (and (integerp contents-begin)
                           (integerp contents-end)
                           (> contents-begin contents-end))
                  (ox-edn--report-diagnostic
                   :error :ox-edn/invalid-source-span
                   "Node contents span is reversed" node)))
              (dolist (property '(:post-affiliated))
                (ox-edn--validate-position-value
                 property (ox-edn--safe-property property node)
                 begin end node)))
          (ox-edn--report-diagnostic
           :error :ox-edn/invalid-source-span
           "Node is missing integer :begin and :end positions" node)))
      (let ((children (condition-case _err
                          (org-element-contents node)
                        (error
                         (ox-edn--report-diagnostic
                          :error :ox-edn/node-contents-error
                          "Failed to read Org node contents while validating spans"
                          node)
                         nil)))
            (previous-end nil))
        (dolist (child children)
          (when (and (ox-edn--org-node-p child) (not (stringp child)))
            (let* ((child-type (org-element-type child t))
                   (child-anonymous (eq child-type 'anonymous))
                   (child-begin
                    (unless child-anonymous
                      (ox-edn--raw-property :begin child)))
                   (child-end
                    (unless child-anonymous
                      (ox-edn--raw-property :end child))))
              (when (and (integerp previous-end)
                         (integerp child-begin)
                         (< child-begin previous-end))
                (ox-edn--report-diagnostic
                 :error :ox-edn/overlapping-source-span
                 "Sibling Org nodes have overlapping source spans" child))
              (when (integerp child-end)
                (setq previous-end child-end))
              (ox-edn--validate-node-spans
               child
               (and (integerp begin) begin)
               (and (integerp end) end)))))))))

(defun ox-edn--assert-repo-relative-path (path)
  "Return PATH normalized as a safe repo-relative POSIX path."
  (unless (and (stringp path) (not (string-empty-p path)))
    (signal 'ox-edn-source-error '("Source path is empty")))
  (let* ((path (replace-regexp-in-string "\\\\" "/" path))
         (parts (split-string path "/" t)))
    (when (or (file-name-absolute-p path)
              (string-prefix-p "//" path)
              (string-match-p "\\`[[:alpha:]]:/" path)
              (member ".." parts)
              (string-match-p "\0" path))
      (signal 'ox-edn-source-error
              (list "Source path must be repository-relative POSIX text" path)))
    (setq path (string-join (seq-remove (lambda (part) (string= part "."))
                                        parts)
                            "/"))
    (when (string-empty-p path)
      (signal 'ox-edn-source-error '("Source path does not name a file")))
    path))

(defun ox-edn--repository-root (source &optional repository-root)
  "Resolve repository root for SOURCE or validate REPOSITORY-ROOT."
  (let ((root (or repository-root
                  (locate-dominating-file source ".jj")
                  (locate-dominating-file source ".git"))))
    (unless root
      (signal 'ox-edn-source-error
              '("Repository root was not supplied and could not be discovered")))
    (file-name-as-directory (expand-file-name root))))

(defun ox-edn--relative-source-path (source repository-root)
  "Return SOURCE's safe path relative to REPOSITORY-ROOT."
  (let* ((source (expand-file-name source))
         (root (ox-edn--repository-root source repository-root))
         (true-source (file-truename source))
         (true-root (file-name-as-directory (file-truename root))))
    (unless (file-in-directory-p true-source true-root)
      (signal 'ox-edn-source-error
              '("Source file is outside the repository root")))
    (ox-edn--assert-repo-relative-path (file-relative-name source root))))

(defun ox-edn--read-source-file (file)
  "Read FILE literally and return (RAW-BYTES DECODED-TEXT SHA256).
Only round-trippable UTF-8 is accepted; line endings are preserved."
  (let ((raw
         (with-temp-buffer
           (set-buffer-multibyte nil)
           (insert-file-contents-literally file)
           (buffer-string))))
    (let* ((text (decode-coding-string raw 'utf-8-unix))
           (encoded (encode-coding-string text 'utf-8-unix)))
      (unless (string= raw encoded)
        (signal 'ox-edn-source-error
                '("Source is not round-trippable UTF-8")))
      (list raw text (secure-hash 'sha256 raw)))))

(defun ox-edn--rendered-map-to-edn (entries indent)
  "Render ENTRIES whose values are pre-rendered EDN strings at INDENT."
  (if ox-edn-pretty-print
      (let ((entry-indent (ox-edn--indent (1+ indent))))
        (concat "{"
                (mapconcat
                 (lambda (entry)
                   (format "\n%s%s %s"
                           entry-indent
                           (ox-edn--edn-keyword (car entry))
                           (cdr entry)))
                 entries "")
                "\n" (ox-edn--indent indent) "}"))
    (format "{%s}"
            (string-join
             (mapcar (lambda (entry)
                       (format "%s %s"
                               (ox-edn--edn-keyword (car entry))
                               (cdr entry)))
                     entries)
             ", "))))

(defun ox-edn--sorted-skipped-properties ()
  "Return configured skipped properties in stable name order."
  (sort (copy-sequence ox-edn-skip-properties)
        (lambda (left right)
          (string< (symbol-name left) (symbol-name right)))))

(cl-defun ox-edn-export-tree-v1
    (tree source-path source-text
          &key source-bytes source-sha256
          (diagnostic-policy ox-edn-diagnostic-policy))
  "Return a deterministic envelope v1 for parsed TREE.
SOURCE-PATH must already be repository-relative.  SOURCE-TEXT is the
decoded UTF-8 text used to parse TREE.  SOURCE-BYTES defaults to the
UTF-8 encoding of SOURCE-TEXT.  SOURCE-SHA256, when supplied, is
validated against those bytes.  DIAGNOSTIC-POLICY is `strict' or `warn'."
  (unless (memq diagnostic-policy '(strict warn))
    (error "Unknown ox-edn diagnostic policy: %S" diagnostic-policy))
  (setq source-path (ox-edn--assert-repo-relative-path source-path))
  (let* ((source-bytes (or source-bytes
                           (encode-coding-string source-text 'utf-8-unix)))
         (actual-sha256 (secure-hash 'sha256 source-bytes))
         (declared-sha256 (or source-sha256 actual-sha256))
         (ox-edn-diagnostic-policy diagnostic-policy)
         (ox-edn--diagnostics-enabled t)
         (ox-edn--diagnostics nil)
         (ox-edn--source-length (length source-text))
         (ox-edn--source-path source-path)
         (ox-edn--resolve-info
          (when ox-edn-resolve-links
            (unless (fboundp 'org-export-resolve-fuzzy-link)
              (require 'ox nil t))
            (when (fboundp 'org-export-resolve-fuzzy-link)
              (list :parse-tree tree))))
         document-edn diagnostics)
    (unless (and (stringp declared-sha256)
                 (string-match-p "\\`[[:xdigit:]]\\{64\\}\\'" declared-sha256)
                 (string= (downcase declared-sha256) actual-sha256))
      (ox-edn--report-diagnostic
       :error :ox-edn/source-hash-mismatch
       "Declared source SHA-256 does not match the parsed source bytes"
       tree))
    (ox-edn--validate-node-spans tree)
    (ox-edn--attach-latex-previews tree)
    (setq document-edn (ox-edn--node-to-edn tree 1)
          diagnostics (ox-edn--sorted-diagnostics))
    (when (and (eq diagnostic-policy 'strict)
               (ox-edn--error-diagnostics-p diagnostics))
      (signal 'ox-edn-strict-error
              (list (format "Strict export produced %d error diagnostic(s)"
                            (seq-count
                             (lambda (diagnostic)
                               (eq :error (alist-get :severity diagnostic)))
                             diagnostics))
                    diagnostics)))
    (let* ((ox-edn--current-node nil)
           (ox-edn--current-property nil)
           (exporter
            (list (cons :name "ox-edn")
                  (cons :version ox-edn-version)
                  (cons :emacs-version emacs-version)
                  (cons :org-version (org-version))
                  (cons :property-policy-version
                        ox-edn-property-policy-version)
                  (cons :skipped-properties
                        (vconcat (ox-edn--sorted-skipped-properties)))))
           (source
            (list (cons :path source-path)
                  (cons :sha256 actual-sha256)
                  (cons :encoding "utf-8")))
           (entries
            (list
             (cons :ox-edn/schema-version
                   (number-to-string ox-edn-schema-version))
             (cons :ox-edn/exporter
                   (ox-edn--properties-to-edn exporter 1))
             (cons :ox-edn/source
                   (ox-edn--properties-to-edn source 1))
             (cons :ox-edn/document document-edn)
             (cons :ox-edn/diagnostics
                   (ox-edn--seq-to-edn diagnostics 1)))))
      (concat (ox-edn--rendered-map-to-edn entries 0) "\n"))))

(cl-defun ox-edn-export-string-v1
    (org-source source-path &optional
                (diagnostic-policy ox-edn-diagnostic-policy)
                source-sha256)
  "Parse ORG-SOURCE and return an envelope v1 for SOURCE-PATH.
DIAGNOSTIC-POLICY defaults to `ox-edn-diagnostic-policy'.  An optional
SOURCE-SHA256 is useful to verify an externally supplied digest."
  (setq source-path (ox-edn--assert-repo-relative-path source-path))
  (let ((source-bytes (encode-coding-string org-source 'utf-8-unix)))
    (ox-edn--with-ephemeral-buffer
      (insert org-source)
      (setq buffer-file-name source-path
            buffer-file-coding-system 'utf-8-unix)
      (org-mode)
      (ox-edn-export-tree-v1
       (org-element-parse-buffer) source-path org-source
       :source-bytes source-bytes
       :source-sha256 source-sha256
       :diagnostic-policy diagnostic-policy))))

(defun ox-edn--atomic-write-string (file contents)
  "Atomically replace FILE with UTF-8 CONTENTS."
  (let* ((file (expand-file-name file))
         (directory (file-name-directory file))
         temporary)
    (make-directory directory t)
    (setq temporary (make-temp-file (expand-file-name ".ox-edn-" directory)))
    (unwind-protect
        (progn
          (let ((coding-system-for-write 'utf-8-unix))
            (write-region contents nil temporary nil 'silent))
          (rename-file temporary file t)
          (setq temporary nil))
      (when (and temporary (file-exists-p temporary))
        (delete-file temporary)))))

;;;###autoload
(defun ox-edn-export-file-v1
    (org-file edn-file &optional repository-root diagnostic-policy)
  "Export ORG-FILE to EDN-FILE using deterministic envelope v1.
REPOSITORY-ROOT defaults to the nearest .jj or .git root.  The default
DIAGNOSTIC-POLICY is strict.  The output file is replaced atomically
only after export and validation succeed."
  (interactive
   (list (read-file-name "Org file: " nil nil t)
         (read-file-name "EDN envelope output: ")
         nil ox-edn-diagnostic-policy))
  (let* ((org-file (expand-file-name org-file))
         (source-path (ox-edn--relative-source-path org-file repository-root))
         (source-data (ox-edn--read-source-file org-file))
         (source-bytes (nth 0 source-data))
         (source-text (nth 1 source-data))
         (source-sha256 (nth 2 source-data))
         (diagnostic-policy (or diagnostic-policy ox-edn-diagnostic-policy))
         envelope)
    (ox-edn--with-ephemeral-buffer
      (insert source-text)
      (setq buffer-file-name org-file
            buffer-file-coding-system 'utf-8-unix)
      (org-mode)
      (setq envelope
            (ox-edn-export-tree-v1
             (org-element-parse-buffer) source-path source-text
             :source-bytes source-bytes
             :source-sha256 source-sha256
             :diagnostic-policy diagnostic-policy)))
    (ox-edn--atomic-write-string edn-file envelope)
    edn-file))

(defun ox-edn--batch-options (arguments)
  "Parse envelope v1 command-line ARGUMENTS into a plist."
  (let ((arguments (if (equal (car arguments) "--")
                       (cdr arguments)
                     arguments))
        options)
    (while arguments
      (let ((option (pop arguments)))
        (unless arguments
          (error "Missing value for %s" option))
        (let ((value (pop arguments)))
          (pcase option
            ("--source" (setq options (plist-put options :source value)))
            ("--output" (setq options (plist-put options :output value)))
            ("--repo-root" (setq options (plist-put options :repo-root value)))
            ("--diagnostic-policy"
             (setq options
                   (plist-put options :diagnostic-policy (intern value))))
            (_ (error "Unknown ox-edn option: %s" option))))))
    (unless (and (plist-get options :source) (plist-get options :output))
      (error "--source and --output are required"))
    options))

;;;###autoload
(defun ox-edn-batch-export-v1 (&optional arguments)
  "Batch entry point for deterministic envelope v1 export.
ARGUMENTS defaults to `command-line-args-left'.  Strict diagnostics are
printed as a machine-readable EDN error map before exiting with code 2."
  (let ((options (ox-edn--batch-options
                  (or arguments command-line-args-left))))
    (condition-case err
        (ox-edn-export-file-v1
         (plist-get options :source)
         (plist-get options :output)
         (plist-get options :repo-root)
         (or (plist-get options :diagnostic-policy) 'strict))
      (ox-edn-strict-error
       (let* ((diagnostics (nth 2 err))
              (ox-edn-pretty-print nil)
              (payload
               (ox-edn--properties-to-edn
                (list (cons :ox-edn/status :error)
                      (cons :ox-edn/diagnostics diagnostics))
                0)))
         (princ (concat payload "\n") 'external-debugging-output)
         (kill-emacs 2))))))


;;; Export helpers

(defun ox-edn--node-count (tree)
  "Return number of Org AST nodes in TREE."
  (length (org-element-map tree ox-edn--node-types #'identity)))

(defun ox-edn--document-to-edn (tree source)
  "Render TREE to EDN, recording SOURCE in the generated header."
  (let ((ox-edn--resolve-info
         (when ox-edn-resolve-links
           ;; Ensure ox functions are available for link resolution.
           (unless (fboundp 'org-export-resolve-fuzzy-link)
             (require 'ox nil t))
           (when (fboundp 'org-export-resolve-fuzzy-link)
             (list :parse-tree tree)))))
    (concat
     (when ox-edn-generated-header
       (concat ";; Org AST → EDN\n"
               ";; Source: " (or source "<buffer>") "\n"
               ";; Generated: " (format-time-string "%Y-%m-%d %H:%M:%S") "\n"
               ";; Nodes: " (number-to-string (ox-edn--node-count tree)) "\n\n"))
     (ox-edn--node-to-edn tree 0)
     "\n")))

(defun ox-edn--write-edn (tree source file)
  "Write TREE rendered as EDN to FILE."
  (let ((edn (ox-edn--document-to-edn tree source)))
    (make-directory (file-name-directory (expand-file-name file)) t)
    (with-temp-file file
      (insert edn))))


;;; Interactive commands

;;;###autoload
(defun ox-edn-export-buffer (&optional file)
  "Export the current Org buffer's AST to EDN.
If FILE is nil, show EDN in `*ox-edn-output*'."
  (interactive
   (list (read-file-name "Export to EDN file: " nil nil nil
                         (concat (file-name-base (or (buffer-file-name) "buffer"))
                                 ".edn"))))
  (let* ((tree (org-element-parse-buffer))
         (source (or (buffer-file-name) (buffer-name)))
         (node-count (ox-edn--node-count tree)))
    (if file
        (progn
          (ox-edn--write-edn tree source file)
          (message "Exported %d nodes to %s" node-count file))
      (with-current-buffer (get-buffer-create "*ox-edn-output*")
        (erase-buffer)
        (insert (ox-edn--document-to-edn tree source))
        (when (fboundp 'edn-mode) (edn-mode))
        (goto-char (point-min))
        (pop-to-buffer (current-buffer))))))

;;;###autoload
(defun ox-edn-export-file (org-file edn-file)
  "Export ORG-FILE to EDN-FILE."
  (interactive
   (list (read-file-name "Org file: " nil nil t)
         (read-file-name "EDN output: " nil nil nil
                         (concat (file-name-base (or (buffer-file-name) "output"))
                                 ".edn"))))
  (with-temp-buffer
    (insert-file-contents org-file)
    (org-mode)
    (let ((buffer-file-name org-file))
      (ox-edn-export-buffer edn-file))))

;;;###autoload
(defun ox-edn-export-region (beg end &optional file)
  "Export region between BEG and END to EDN.
When FILE is non-nil, write to FILE; otherwise show output buffer."
  (interactive "r")
  (save-restriction
    (narrow-to-region beg end)
    (let ((tree (org-element-parse-buffer))
          (source (format "%s:%d-%d"
                          (or (buffer-file-name) (buffer-name)) beg end)))
      (if file
          (progn
            (ox-edn--write-edn tree source file)
            (message "Exported region to %s" file))
        (with-current-buffer (get-buffer-create "*ox-edn-output*")
          (erase-buffer)
          (insert (ox-edn--document-to-edn tree source))
          (when (fboundp 'edn-mode) (edn-mode))
          (goto-char (point-min))
          (pop-to-buffer (current-buffer)))))))

;;;###autoload
(defun ox-edn-export-subtree (&optional file)
  "Export the current Org subtree to EDN.
When FILE is non-nil, write to FILE; otherwise show output buffer."
  (interactive)
  (save-excursion
    (unless (org-before-first-heading-p)
      (org-back-to-heading t))
    (unless (org-at-heading-p)
      (error "Not in an Org subtree"))
    (save-restriction
      (org-narrow-to-subtree)
      (let ((tree (org-element-parse-buffer))
            (source (format "%s:%d"
                            (or (buffer-file-name) (buffer-name))
                            (point-min))))
        (if file
            (progn
              (ox-edn--write-edn tree source file)
              (message "Exported subtree to %s" file))
          (with-current-buffer (get-buffer-create "*ox-edn-output*")
            (erase-buffer)
            (insert (ox-edn--document-to-edn tree source))
            (when (fboundp 'edn-mode) (edn-mode))
            (goto-char (point-min))
            (pop-to-buffer (current-buffer))))))))


;;; Convenience: export all org-roam files to EDN

(defun ox-edn--default-roam-directory ()
  "Return a reasonable default org-roam directory, or nil."
  (when (boundp 'org-roam-directory)
    (symbol-value 'org-roam-directory)))

;;;###autoload
(defun ox-edn-export-roam-directory (roam-dir output-dir)
  "Export all .org files in ROAM-DIR to EDN in OUTPUT-DIR.
The relative directory structure of ROAM-DIR is mirrored."
  (interactive
   (list (read-directory-name "Org-roam directory: "
                              (or (ox-edn--default-roam-directory) default-directory))
         (read-directory-name "EDN output directory: ")))
  (let ((org-files (directory-files-recursively roam-dir "\\.org\\'"))
        (count 0))
    (dolist (org-file org-files)
      (let* ((rel-path (file-relative-name org-file roam-dir))
             (edn-file (expand-file-name
                        (concat (file-name-sans-extension rel-path) ".edn")
                        output-dir)))
        (ox-edn-export-file org-file edn-file)
        (cl-incf count)
        (message "Exported %s → %s (%d/%d)"
                 org-file edn-file count (length org-files))))))


;;; Optional fallback EDN mode

(unless (fboundp 'edn-mode)
  (defvar ox-edn-mode-syntax-table
    (let ((table (make-syntax-table)))
      (modify-syntax-entry ?\" "\"" table)
      (modify-syntax-entry ?\; "<" table)
      (modify-syntax-entry ?\n ">" table)
      (modify-syntax-entry ?\( "()" table)
      (modify-syntax-entry ?\) ")(" table)
      (modify-syntax-entry ?\[ "(]" table)
      (modify-syntax-entry ?\] ")[" table)
      (modify-syntax-entry ?\{ "(}" table)
      (modify-syntax-entry ?\} "){" table)
      table)
    "Syntax table for fallback `edn-mode'.")

  (define-derived-mode edn-mode fundamental-mode "EDN"
    "Minimal major mode for viewing EDN files."
    :syntax-table ox-edn-mode-syntax-table))

(add-to-list 'auto-mode-alist '("\\.edn\\'" . edn-mode))

(provide 'ox-edn)
;;; ox-edn.el ends here
