;;; ox-edn.el --- Org AST → EDN exporter  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Author: pi
;; Keywords: org, edn, clojure, clojurescript
;; Package-Requires: ((emacs "28.1") (org "9.6"))
;; Version: 0.2.0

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
(require 'subr-x)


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

(defcustom ox-edn-generated-header t
  "When non-nil, add EDN comments describing source and generation time."
  :type 'boolean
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

(defun ox-edn--skip-property-p (prop node)
  "Return non-nil when PROP from NODE should not be exported."
  (or (memq prop ox-edn-skip-properties)
      (and (not ox-edn-include-position-properties)
           (memq prop ox-edn--position-properties))
      (let ((secondary (org-element-property :secondary node)))
        (and (memq prop secondary)
             (not (memq prop ox-edn-render-secondary-properties))))))

(defun ox-edn--safe-property (prop node)
  "Return resolved PROP value in NODE, or nil if resolving fails."
  (condition-case nil
      ;; FORCE resolves deferred properties in newer org-element.
      (org-element-property prop node nil 'force)
    (error nil)))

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
               (target-custom-id (and resolved (org-element-property :CUSTOM_ID resolved))))
          (when target-type
            (delq nil
                  (list (cons :resolved-type target-type)
                        (when target-value
                          (cons :resolved-value target-value))
                        (when target-id
                          (cons :resolved-id target-id))
                        (when target-custom-id
                          (cons :resolved-custom-id target-custom-id))))))
      (org-link-broken nil)
      (error nil))))

(defun ox-edn--get-properties (node)
  "Extract serializable properties from NODE.
Return an alist of (PROPERTY . VALUE) pairs."
  (let ((props nil)
        (seen (make-hash-table :test #'eq)))
    (when (and (org-element-type node)
               (not (org-element-type-p node 'plain-text)))
      (org-element-properties-mapc
       (lambda (prop _value _node)
         (unless (or (gethash prop seen)
                     (ox-edn--skip-property-p prop node))
           (puthash prop t seen)
           (let ((value (ox-edn--safe-property prop node)))
             ;; Omit nil properties to keep output compact.  Nil in
             ;; org-element generally means "not present".
             (when value
               (push (cons prop value) props)))))
       node 'force)
      ;; Resolve fuzzy/custom-id/radio links.
      (when (and ox-edn-resolve-links
                 (org-element-type-p node 'link))
        (let ((resolved (ox-edn--resolve-link-target node)))
          (when resolved
            (push (cons :resolved resolved) props)))))
    (nreverse props)))


;;; EDN rendering

(defun ox-edn--alist-p (value)
  "Return non-nil if VALUE is a property alist (list of keyword conses)."
  (and (proper-list-p value)
       (cl-every (lambda (x)
                   (and (consp x)
                        (or (keywordp (car x)) (symbolp (car x)))))
                 value)))

(defun ox-edn--value-to-edn (value indent)
  "Convert VALUE to EDN at INDENT level."
  (cond
   ((null value) "nil")
   ((eq value t) "true")
   ((keywordp value) (ox-edn--edn-keyword value))
   ((stringp value) (ox-edn--edn-str value))
   ((integerp value) (number-to-string value))
   ((floatp value) (number-to-string value))
   ((symbolp value) (ox-edn--edn-symbol value))
   ((vectorp value)
    (ox-edn--seq-to-edn (append value nil) indent))
   ((ox-edn--org-node-p value)
    (ox-edn--node-to-edn value indent))
   ((ox-edn--alist-p value)
    (ox-edn--properties-to-edn value indent))
   ((proper-list-p value)
    (ox-edn--seq-to-edn value indent))
   ((consp value)
    ;; EDN has no dotted-pair syntax in the way Elisp does.  Preserve
    ;; the value losslessly as printed text instead of guessing.
    (ox-edn--edn-str (prin1-to-string value)))
   (t
    (ox-edn--edn-str (format "(unserializable: %S)" value)))))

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
                     (format "\n%s%s %s"
                             entry-indent
                             (ox-edn--edn-keyword (car pair))
                             (ox-edn--value-to-edn (cdr pair) (1+ indent))))
                   props "")
                  "\n" (ox-edn--indent indent) "}"))
      (format "{%s}"
              (string-join
               (mapcar (lambda (pair)
                         (format "%s %s"
                                 (ox-edn--edn-keyword (car pair))
                                 (ox-edn--value-to-edn (cdr pair) indent)))
                       props)
               ", ")))))

(defun ox-edn--contents-to-edn (node indent)
  "Render NODE contents as an EDN vector at INDENT level.
Return nil when NODE has no contents."
  (let ((children (condition-case nil
                      (org-element-contents node)
                    (error nil))))
    (when children
      (ox-edn--seq-to-edn children indent))))

(defun ox-edn--node-to-edn (node &optional indent-level)
  "Convert Org AST NODE to EDN.
INDENT-LEVEL is used only for pretty printing."
  (let ((indent (or indent-level 0)))
    (cond
     ((stringp node)
      (ox-edn--edn-str node))

     ((not (ox-edn--org-node-p node))
      (ox-edn--edn-str (prin1-to-string node)))

     (t
      (let* ((type (org-element-type node t))
             (type (if (eq type 'anonymous) 'anonymous type))
             (props (unless (eq type 'anonymous)
                      (ox-edn--get-properties node)))
             (contents (ox-edn--contents-to-edn node indent))
             (entries
              (delq nil
                    (list (cons :type (ox-edn--edn-keyword type))
                          (when props
                            (cons :properties
                                  (ox-edn--properties-to-edn props (1+ indent))))
                          (when contents
                            (cons :contents contents))))))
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
                   ", "))))))))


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
