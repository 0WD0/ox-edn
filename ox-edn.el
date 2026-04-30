;;; ox-edn.el --- Org AST → EDN exporter  -*- lexical-binding: t; -*-

;; Copyright (C) 2026

;; Author: pi
;; Keywords: org, edl, clojure, clojurescript
;; Package-Requires: ((emacs "28.1") (org "9.6"))
;; Version: 0.1.0

;; This file is not part of GNU Emacs.

;;; Commentary:

;; Export Org mode buffer AST to EDN (Extensible Data Notation).
;; EDN is the native data format of Clojure/ClojureScript.
;;
;; Usage:
;;   M-x ox-edn-export-buffer
;;   (ox-edn-export-file "input.org" "output.edn")
;;
;; The exported EDN preserves the full org-element AST, including:
;; - All headings with properties (including org-roam :ID: etc.)
;; - All element and object types
;; - Source blocks, tables, lists, links, timestamps
;; - Full metadata (tags, TODO states, priorities, etc.)
;;
;; Properties that would create circular references or non-serializable
;; data are automatically filtered out.

;;; Code:

(require 'org-element)
(require 'cl-lib)
(require 'subr-x)


;;; Customization

(defgroup ox-edn nil
  "Org AST to EDN export."
  :group 'org-export)

(defcustom ox-edn-skip-properties
  '(:parent
    :structure       ; complex plain-list structure, often circular
    :buffer          ; buffer object, not serializable
    :org-element--cache-sync-key
    :cached
    :mode
    :granularity
    :robust-begin
    :robust-end
    :true-level
    :standard-properties  ; internal optimization, use org-element-property instead
    )
  "Properties to omit from EDN output.
These are either circular (:parent), non-serializable (:buffer),
or internal implementation details."
  :type '(repeat symbol)
  :group 'ox-edn)

(defcustom ox-edn-include-contents-types
  ;; All org-element types that can have contents
  '(org-data headline section paragraph
    bold italic underline strike-through code verbatim
    subscript superscript
    table table-row
    plain-list item
    center-block drawer dynamic-block footnote-definition
    inlinetask property-drawer quote-block special-block
    babel-call clock comment comment-block diary-sexp
    example-block export-block fixed-width
    horizontal-rule keyword latex-environment
    node-property paragraph planning src-block
    table-cell verse-block
    link radio-target target timestamp
    entity export-snippet footnote-reference
    inline-babel-call inline-src-block line-break
    latex-fragment macro statistics-cookie
    ;; pseudo types
    anonymous)
  "Org element types that may have child contents."
  :type '(repeat symbol)
  :group 'ox-edn)

(defcustom ox-edn-pretty-print t
  "When non-nil, pretty-print the EDN output with indentation."
  :type 'boolean
  :group 'ox-edn)

(defcustom ox-edn-pretty-print-width 80
  "Width for pretty-printing EDN."
  :type 'integer
  :group 'ox-edn)


;;; Utilities

(defvar ox-edn--seen nil
  "Hash table tracking already-visited nodes to break cycles.
Only used when cycle detection is needed (e.g. :parent links).")

(defun ox-edn--keyword-name (symbol)
  "Convert SYMBOL to an EDN keyword string like :headline."
  (format ":%s" (symbol-name symbol)))

(defun ox-edn--edn-str (s)
  "Escape and quote string S for EDN."
  (let ((escaped
         (replace-regexp-in-string
          "\\\\" "\\\\\\\\"
          (replace-regexp-in-string
           "\"" "\\\\\""
           (replace-regexp-in-string
            "\n" "\\\\n"
            (replace-regexp-in-string
             "\t" "\\\\t"
             s))))))
    (concat "\"" escaped "\"")))

(defun ox-edn--edn-keyword (kw)
  "Format keyword KW for EDN."
  (if (keywordp kw)
      (format ":%s" (substring (symbol-name kw) 1))
    (format ":%s" kw)))

(defun ox-edn--get-properties (node)
  "Extract all non-skipped properties from NODE.
Return a plist suitable for EDN export."
  (let* ((props nil)
         (type (org-element-type node))
         ;; Properties listed in :secondary contain AST sub-nodes
         ;; that are already rendered via the content tree.
         ;; We skip them to avoid infinite recursion.
         (secondary-props (org-element-property :secondary node))
         ;; :title contains inline AST (targets, links, bold etc.) — render it.
         (secondary-to-render '(:title)))
    (when (and type (not (eq type 'plain-text)))
      (org-element--properties-mapc
       (lambda (prop value _node)
         (unless (or (memq prop ox-edn-skip-properties)
                     (eq prop :secondary)
                     (and (memq prop secondary-props)
                          (not (memq prop secondary-to-render))))
           ;; Only export scalar values, not raw AST nodes.
           (unless (and (listp value)
                        (not (stringp (car value)))
                        (consp (car value)))
             (let ((resolved
                    (condition-case nil
                        (org-element-property prop node)
                      (error nil))))
               (when (and resolved
                          ;; Skip AST nodes masquerading as property values
                          (not (and (consp resolved)
                                    (symbolp (car resolved)))))
                 (push (cons prop resolved) props))))))
       node nil 'no-standard))
    (nreverse props)))

(defun ox-edn--property-value-to-edn (value)
  "Convert a property VALUE to EDN representation.
Returns a string suitable for embedding in EDN."
  (cond
   ((eq value nil) "nil")
   ((eq value t) "true")
   ((eq value :inline) ":inline")  ; common org keyword
   ((keywordp value)
    (ox-edn--edn-keyword value))
   ((stringp value)
    (ox-edn--edn-str value))
   ((integerp value)
    (number-to-string value))
   ((floatp value)
    (number-to-string value))
   ((symbolp value)
    ;; Symbols starting with : are handled by keywordp above.
    (symbol-name value))
   ((consp value)
    ;; If this looks like an org-element node (car is a known type symbol),
    ;; serialize it as an AST node rather than a plain list.
    (if (and (symbolp (car value))
             (org-element-type value))
        (ox-edn--node-to-edn value 0)
      ;; Otherwise, treat as a plain list.
      ;; But if any element is an org-element node, handle it properly.
      (if (proper-list-p value)
          (format "[%s]"
                  (string-join
                   (mapcar (lambda (v)
                             (if (and (consp v) (symbolp (car v))
                                      (org-element-type v))
                                 (ox-edn--node-to-edn v 0)
                               (ox-edn--property-value-to-edn v)))
                           value)
                   " "))
        (ox-edn--edn-str (prin1-to-string value)))))
   ((vectorp value)
    (format "[%s]"
            (string-join
             (mapcar #'ox-edn--property-value-to-edn
                     (append value nil))
             " ")))
   (t (format "\"(unserializable: %s)\""
              (prin1-to-string value)))))

(defun ox-edn--list-or-vector-to-edn (lst)
  "Convert a Lisp list LST to EDN vector or list notation."
  (if (proper-list-p lst)
      (format "[%s]"
              (string-join
               (mapcar #'ox-edn--property-value-to-edn lst)
               " "))
    ;; Improper list - just format as string
    (ox-edn--edn-str (prin1-to-string lst))))

(defun ox-edn--node-to-edn (node &optional indent-level)
  "Convert a single Org AST NODE to EDN string.
INDENT-LEVEL is the current nesting depth for pretty printing."
  (let ((indent (or indent-level 0)))
    (cond
     ;; Plain text node (a string)
     ((stringp node)
      (ox-edn--edn-str node))

     ;; Anonymous node (a list whose car is another node, not a symbol)
     ((and (consp node) (not (symbolp (car node))))
      (let ((contents (ox-edn--contents-to-edn node indent)))
        (if (and ox-edn-pretty-print (> indent 0))
            (format "{:type :anonymous :contents %s}" contents)
          (format "{:type :anonymous, :contents %s}" contents))))

     ;; Typed node: (TYPE PROPERTIES-PLIST . CONTENTS)
     ((and (consp node) (symbolp (car node)))
      (let* ((type (org-element-type node))
             (type-str (ox-edn--edn-keyword type))
             (props (ox-edn--get-properties node))
             (contents (ox-edn--contents-to-edn node indent))
             (props-str
              (if props
                  (ox-edn--properties-alist-to-edn props indent)
                "")))
        (if (and ox-edn-pretty-print (> indent 0))
            (let ((inner-indent (make-string (* 2 (1+ indent)) ?\s)))
              (concat
               "{" (format "\n%s:type %s" inner-indent type-str)
               (when props
                 (format "\n%s:properties {%s}"
                         inner-indent
                         (ox-edn--properties-alist-to-edn
                          props (1+ indent))))
               (when contents
                 (format "\n%s:contents %s"
                         inner-indent contents))
               "\n" (make-string (* 2 indent) ?\s) "}"))
          ;; Compact
          (concat
           "{"
           (format ":type %s" type-str)
           (when props
             (format ", :properties {%s}"
                     (ox-edn--properties-alist-to-edn props indent)))
           (when contents
             (format ", :contents %s" contents))
           "}"))))

     ;; Fallback
     (t (ox-edn--edn-str (prin1-to-string node))))))

(defun ox-edn--contents-to-edn (node indent-level)
  "Extract and convert the contents of NODE to EDN string.
Returns nil if no contents."
  (let (children)
    (condition-case nil
        (setq children (org-element-contents node))
      (error nil))
    (when children
      (if (and ox-edn-pretty-print (> (length children) 0))
          (concat "["
                  (string-join
                   (mapcar
                    (lambda (child)
                      (if (and ox-edn-pretty-print
                               (consp child)
                               (symbolp (car child)))
                          (let ((inner-indent
                                 (make-string (* 2 (1+ indent-level)) ?\s)))
                            (concat "\n" inner-indent
                                    (ox-edn--node-to-edn child (1+ indent-level))))
                        (ox-edn--node-to-edn child (1+ indent-level))))
                    children)
                   "")
                  (if ox-edn-pretty-print
                      (concat "\n" (make-string (* 2 indent-level) ?\s) "]")
                    "]"))
        ;; Compact for single/empty contents
        (format "[%s]"
                (string-join
                 (mapcar (lambda (c) (ox-edn--node-to-edn c indent-level))
                         children)
                 " "))))))

(defun ox-edn--properties-alist-to-edn (props indent-level)
  "Convert property alist PROPS to inline EDN map entries."
  (let* ((inner-indent (if ox-edn-pretty-print
                           (make-string (* 2 (1+ indent-level)) ?\s)
                         ""))
        (sep (if ox-edn-pretty-print
                 (concat "\n" inner-indent)
               ", ")))
    (string-join
     (mapcar
      (lambda (pair)
        (let ((key (car pair))
              (val (cdr pair)))
          (format "%s %s"
                  (ox-edn--edn-keyword key)
                  (ox-edn--property-value-to-edn val))))
      props)
     sep)))


;;; Interactive commands

;;;###autoload
(defun ox-edn-export-buffer (&optional file)
  "Export the current Org buffer's AST to EDN.
If FILE is provided, write to FILE.  Otherwise, write to a buffer
named *ox-edn-output*."
  (interactive
   (list (read-file-name "Export to EDN file: " nil nil nil
                         (concat (file-name-base (buffer-file-name)) ".edn"))))
  (let* ((tree (org-element-parse-buffer))
         (all-types (append org-element-all-elements
                            org-element-all-objects
                            '(org-data)))
         (node-count (length (org-element-map tree all-types #'identity)))
         (edn-str
          (concat
           ";; Org AST → EDN\n"
           ";; Source: " (or (buffer-file-name) (buffer-name)) "\n"
           ";; Generated: " (format-time-string "%Y-%m-%d %H:%M:%S") "\n"
           ";; Nodes: " (number-to-string node-count) "\n\n"
           (ox-edn--node-to-edn tree 0)
           "\n")))
    (if file
        (progn
          (with-temp-file file
            (insert edn-str))
          (message "Exported %d nodes to %s" node-count file))
      (with-current-buffer (get-buffer-create "*ox-edn-output*")
        (erase-buffer)
        (insert edn-str)
        (edn-mode)
        (goto-char (point-min))
        (pop-to-buffer (current-buffer))))))

;;;###autoload
(defun ox-edn-export-file (org-file edn-file)
  "Export ORG-FILE to EDN-FILE."
  (interactive
   (list (read-file-name "Org file: " nil nil t)
         (read-file-name "EDN output: " nil nil nil
                         (concat (file-name-base (buffer-file-name)) ".edn"))))
  (with-temp-buffer
    (insert-file-contents org-file)
    (org-mode)
    (let ((buffer-file-name org-file))
      (ox-edn-export-buffer edn-file))))

;;;###autoload
(defun ox-edn-export-region (beg end)
  "Export region between BEG and END to EDN and show in buffer."
  (interactive "r")
  (let ((tree (org-element-parse-buffer 'object nil)))
    (with-current-buffer (get-buffer-create "*ox-edn-output*")
      (erase-buffer)
      (insert ";; Org region → EDN\n\n")
      (insert (ox-edn--node-to-edn tree 0))
      (goto-char (point-min))
      (pop-to-buffer (current-buffer)))))

;;;###autoload
(defun ox-edn-export-subtree ()
  "Export the current Org subtree to EDN and show in buffer."
  (interactive)
  (let ((tree (org-element-parse-buffer 'element nil)))
    (let ((headline
           (car (org-element-map tree 'headline
                  (lambda (h)
                    (when (<= (org-element-property :begin h) (point))
                      h))
                  nil t))))
      (if headline
          (with-current-buffer (get-buffer-create "*ox-edn-output*")
            (erase-buffer)
            (insert ";; Org subtree → EDN\n\n")
            (insert (ox-edn--node-to-edn headline 0))
            (goto-char (point-min))
            (pop-to-buffer (current-buffer)))
        (error "Not in a subtree")))))


;;; Convenience: export all org-roam files to EDN

;;;###autoload
(defun ox-edn-export-roam-directory (roam-dir output-dir)
  "Export all .org files in ROAM-DIR to EDN in OUTPUT-DIR.
Mirrors the directory structure of ROAM-DIR within OUTPUT-DIR."
  (interactive
   (list (read-directory-name "Org-roam directory: " org-roam-directory)
         (read-directory-name "EDN output directory: ")))
  (let ((org-files (directory-files-recursively roam-dir "\\.org\\'"))
        (count 0))
    (dolist (org-file org-files)
      (let* ((rel-path (file-relative-name org-file roam-dir))
             (edn-file (expand-file-name
                        (concat (file-name-sans-extension rel-path) ".edn")
                        output-dir)))
        (make-directory (file-name-directory edn-file) t)
        (with-temp-buffer
          (insert-file-contents org-file)
          (org-mode)
          ;; Ensure org-roam is available for ID resolution
          (when (featurep 'org-roam)
            (org-roam-mode 1))
          (let ((tree (org-element-parse-buffer)))
            (with-temp-file edn-file
              (insert ";; Org-roam → EDN\n")
              (insert (format ";; Source: %s\n" org-file))
              (insert (format ";; Generated: %s\n\n"
                              (format-time-string "%Y-%m-%d %H:%M:%S")))
              (insert (ox-edn--node-to-edn tree 0))
              (insert "\n")))
          (cl-incf count)
          (message "Exported %s → %s (%d/%d)"
                   org-file edn-file count (length org-files)))))))


;;; Simple major mode for viewing EDN

(defvar edn-mode-syntax-table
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
    table))

(define-derived-mode edn-mode fundamental-mode "EDN"
  "Major mode for viewing EDN (Extensible Data Notation) files."
  :syntax-table edn-mode-syntax-table)

(add-to-list 'auto-mode-alist '("\\.edn\\'" . edn-mode))

(provide 'ox-edn)
;;; ox-edn.el ends here
