;;; ox-edn-test.el --- Tests for ox-edn  -*- lexical-binding: t; -*-

(require 'ert)
(require 'ox-edn)
(require 'org)

(defconst ox-edn-test--root
  (file-name-directory
   (directory-file-name
    (file-name-directory (or load-file-name buffer-file-name))))
  "Repository root used by the ERT suite.")

(defun ox-edn-test--fixture (name)
  "Return absolute path of fixture NAME."
  (expand-file-name (concat "test/fixtures/" name) ox-edn-test--root))

(defun ox-edn-test--fixture-string (name)
  "Return UTF-8 text of fixture NAME."
  (with-temp-buffer
    (insert-file-contents (ox-edn-test--fixture name))
    (buffer-string)))

(defun ox-edn-test--strict-diagnostics (function)
  "Call FUNCTION and return diagnostics from a strict failure."
  (condition-case err
      (progn (funcall function) nil)
    (ox-edn-strict-error (nth 2 err))))

(defun ox-edn-test--export-string (org-source)
  "Return EDN exported from ORG-SOURCE."
  (with-temp-buffer
    (insert org-source)
    (org-mode)
    (let ((buffer-file-name "/tmp/ox-edn-test.org"))
      (ox-edn--document-to-edn (org-element-parse-buffer) buffer-file-name))))

(ert-deftest ox-edn-preserves-targets-in-headline-title ()
  (let ((edn (ox-edn-test--export-string "* Heading with <<target>>\nBody\n")))
    (should (string-match-p ":title" edn))
    (should (string-match-p ":type :target" edn))
    (should (string-match-p ":value \"target\"" edn))))

(ert-deftest ox-edn-resolves-fuzzy-id-custom-id-and-radio-links ()
  (let ((edn (ox-edn-test--export-string
              "#+title: Link resolution\n\n* Target heading\n:PROPERTIES:\n:ID: uuid-1\n:CUSTOM_ID: cid-1\n:END:\n\n<<<radio-one>>>\n\n* References\n[[Target heading]]\n[[*Target heading]]\n[[#cid-1]]\n[[id:uuid-1]]\n[[radio-one]]\nPlain radio-one occurrence.\n")))
    (should (string-match-p ":raw-link \"Target heading\"[[:ascii:][:nonascii:]]*:resolved {[[:ascii:][:nonascii:]]*:resolved-type :headline" edn))
    (should (string-match-p ":raw-link \"\\*Target heading\"[[:ascii:][:nonascii:]]*:resolved {[[:ascii:][:nonascii:]]*:resolved-type :headline" edn))
    (should (string-match-p ":raw-link \"#cid-1\"[[:ascii:][:nonascii:]]*:resolved {[[:ascii:][:nonascii:]]*:resolved-custom-id \"cid-1\"" edn))
    (should (string-match-p ":raw-link \"id:uuid-1\"[[:ascii:][:nonascii:]]*:resolved {[[:ascii:][:nonascii:]]*:resolved-id \"uuid-1\"" edn))
    (should (string-match-p ":raw-link \"radio-one\"[[:ascii:][:nonascii:]]*:resolved {[[:ascii:][:nonascii:]]*:resolved-type :radio-target" edn))
    (should (string-match-p ":type \"radio\"[[:ascii:][:nonascii:]]*:resolved {[[:ascii:][:nonascii:]]*:resolved-type :radio-target" edn))))

(ert-deftest ox-edn-leaves-broken-fuzzy-links-unresolved ()
  (let ((edn (ox-edn-test--export-string "[[missing target]]\n")))
    (should (string-match-p ":type \"fuzzy\"" edn))
    (should-not (string-match-p ":resolved" edn))))

(ert-deftest ox-edn-renders-caption-secondary-strings ()
  (let ((edn (ox-edn-test--export-string "#+CAPTION: A sample table\n| A |\n|---|\n| 1 |\n")))
    (should (string-match-p ":caption" edn))
    (should (string-match-p "A sample table" edn))))

(ert-deftest ox-edn-legacy-bare-ast-api-remains-compatible ()
  (let ((edn (ox-edn-test--export-string "* Legacy\nBody\n")))
    (should (string-match-p ":type :org-data" edn))
    (should-not (string-match-p ":ox-edn/schema-version" edn))))

(ert-deftest ox-edn-envelope-v1-is-deterministic-and-repo-relative ()
  (let* ((source (ox-edn-test--fixture-string "minimal.org"))
         (first (ox-edn-export-string-v1
                 source "test/fixtures/minimal.org" 'strict))
         (second (ox-edn-export-string-v1
                  source "test/fixtures/minimal.org" 'strict))
         (expected-sha (secure-hash
                        'sha256 (encode-coding-string source 'utf-8-unix))))
    (should (string= first second))
    (should (string-match-p ":ox-edn/schema-version 1" first))
    (should (string-match-p ":version \"0\\.3\\.0\"" first))
    (should (string-match-p ":path \"test/fixtures/minimal\\.org\"" first))
    (should (string-match-p (regexp-quote expected-sha) first))
    (should (string-match-p
             (regexp-quote ":ox-edn/diagnostics []") first))
    (should-not (string-match-p (regexp-quote ox-edn-test--root) first))
    (should-not (string-match-p "Generated:" first))))

(ert-deftest ox-edn-ephemeral-buffer-kills-without-user-queries ()
  (let (query-ran scratch)
    (should
     (eq 'ok
         (ox-edn--with-ephemeral-buffer
           (setq scratch (current-buffer))
           (setq buffer-file-name "/tmp/ox-edn-ephemeral.org")
           (setq-local kill-buffer-query-functions
                       (list (lambda ()
                               (setq query-ran t)
                               nil)))
           (set-buffer-modified-p t)
           'ok)))
    (should-not query-ran)
    (should-not (buffer-live-p scratch))))

(ert-deftest ox-edn-latex-preview-metadata-never-exports-cache-path ()
  (let ((svg-file (make-temp-file "ox-edn-latex-" nil ".svg")))
    (unwind-protect
        (progn
          (with-temp-file svg-file
            (insert "<svg xmlns='http://www.w3.org/2000/svg'><g fill='currentColor'/></svg>"))
          (let ((metadata
                 (ox-edn--latex-preview-metadata
                  (cons svg-file '(:image-type svg :width 1.5 :height 0.8 :depth 0.1)))))
            (should (equal :org-latex-preview (alist-get :provider metadata)))
            (should (equal :svg (alist-get :format metadata)))
            (should (equal 1.5 (alist-get :width metadata)))
            (should (string-match-p "currentColor" (alist-get :svg metadata)))
            (should-not (string-match-p (regexp-quote svg-file) (prin1-to-string metadata)))
            (should (string-match-p "\\`[0-9a-f]\\{64\\}\\'"
                                    (alist-get :sha256 metadata)))))
      (delete-file svg-file))))

(ert-deftest ox-edn-attaches-org-latex-preview-to-latex-node ()
  (let ((svg-file (make-temp-file "ox-edn-latex-" nil ".svg")))
    (unwind-protect
        (progn
          (with-temp-file svg-file
            (insert "<svg xmlns='http://www.w3.org/2000/svg'><path d='m0 0'/></svg>"))
          (with-temp-buffer
            (insert "Inline $x^2$.\n")
            (org-mode)
            (let* ((tree (org-element-parse-buffer))
                   (latex (org-element-map tree 'latex-fragment #'identity nil t)))
              (let ((real-require (symbol-function 'require)))
                (cl-letf (((symbol-function 'require)
                           (lambda (feature &rest args)
                             (if (eq feature 'org-latex-preview)
                                 t
                               (apply real-require feature args))))
                          ((symbol-function 'org-latex-preview-cache-images)
                           (lambda (&rest _)
                           (let ((table (make-hash-table :test #'eq)))
                             (puthash latex
                                      (cons svg-file '(:image-type svg :width 1.0
                                                       :height 0.8 :depth 0.1))
                                      table)
                             table))))
                  (ox-edn--attach-latex-previews tree)))
              (let ((preview (org-element-property :ox-edn/latex-preview latex)))
                (should (equal :svg (alist-get :format preview)))
                (should (string-match-p "<svg" (alist-get :svg preview)))))))
      (delete-file svg-file))))

(ert-deftest ox-edn-fontifies-src-blocks-with-org-effective-major-mode ()
  (let* ((ox-edn-fontify-src-blocks t)
         (edn (ox-edn-export-string-v1
               "#+begin_src emacs-lisp\n(defun demo (value) \"doc\" value)\n#+end_src\n"
               "docs/font-lock.org" 'strict)))
    (should (string-match-p ":ox-edn/font-lock" edn))
    (should (string-match-p ":provider :emacs-font-lock" edn))
    (should (string-match-p ":mode \"emacs-lisp-mode\"" edn))
    (should (string-match-p "font-lock-keyword-face" edn))
    ;; Theme colors and face attribute plists are deliberately not serialized.
    (should-not (string-match-p ":foreground" edn))))

(ert-deftest ox-edn-envelope-v1-keeps-canonical-top-level-key-order ()
  (let* ((edn (ox-edn-export-string-v1 "Text\n" "docs/order.org" 'strict))
         (keys '(":ox-edn/schema-version"
                 ":ox-edn/exporter"
                 ":ox-edn/source"
                 ":ox-edn/document"
                 ":ox-edn/diagnostics"))
         (position -1))
    (dolist (key keys)
      (let ((next (string-match (regexp-quote key) edn (1+ position))))
        (should next)
        (should (> next position))
        (setq position next)))))

(ert-deftest ox-edn-envelope-v1-handles-unicode-and-crlf-spans ()
  (let* ((source "#+title: CRLF\r\n* 文档 🧪\r\nCafé\r\n")
         (sha (secure-hash
               'sha256 (encode-coding-string source 'utf-8-unix)))
         (edn (ox-edn-export-string-v1
               source "docs/unicode-crlf.org" 'strict)))
    (should (string-match-p (regexp-quote sha) edn))
    (should (string-match-p "文档" edn))
    (should (string-match-p
             (regexp-quote ":ox-edn/diagnostics []") edn))))

(ert-deftest ox-edn-envelope-v1-adds-resolved-node-key-and-position ()
  (let ((edn (ox-edn-export-string-v1
              "* Target\n:PROPERTIES:\n:CUSTOM_ID: target\n:END:\n[[#target]]\n"
              "docs/resolved.org" 'strict)))
    (should (string-match-p ":resolved-begin [0-9]+" edn))
    (should (string-match-p ":resolved-end [0-9]+" edn))
    (should (string-match-p
             ":resolved-node-key \"headline@[0-9]+:[0-9]+\"" edn))))

(ert-deftest ox-edn-strict-rejects-source-hash-mismatch ()
  (let* ((source "Text\n")
         (diagnostics
          (ox-edn-test--strict-diagnostics
           (lambda ()
             (ox-edn-export-string-v1
              source "docs/hash.org" 'strict (make-string 64 ?0))))))
    (should diagnostics)
    (should (seq-some
             (lambda (diagnostic)
               (eq :ox-edn/source-hash-mismatch
                   (alist-get :code diagnostic)))
             diagnostics))))

(ert-deftest ox-edn-strict-rejects-invalid-source-span ()
  (let ((source "Text\n"))
    (with-temp-buffer
      (insert source)
      (org-mode)
      (let ((tree (org-element-parse-buffer)))
        (org-element-put-property tree :end 999)
        (let ((diagnostics
               (ox-edn-test--strict-diagnostics
                (lambda ()
                  (ox-edn-export-tree-v1
                   tree "docs/span.org" source
                   :diagnostic-policy 'strict)))))
          (should (seq-some
                   (lambda (diagnostic)
                     (eq :ox-edn/invalid-source-span
                         (alist-get :code diagnostic)))
                   diagnostics)))))))

(ert-deftest ox-edn-strict-rejects-unknown-node-types ()
  (let ((source "Text\n"))
    (with-temp-buffer
      (insert source)
      (org-mode)
      (let* ((tree (org-element-parse-buffer))
             (tree (append tree
                           '((majutsu-mystery (:begin 1 :end 5) "Text"))))
             (diagnostics
              (ox-edn-test--strict-diagnostics
               (lambda ()
                 (ox-edn-export-tree-v1
                  tree "docs/unknown.org" source
                  :diagnostic-policy 'strict)))))
        (should (seq-some
                 (lambda (diagnostic)
                   (eq :ox-edn/unknown-node-type
                       (alist-get :code diagnostic)))
                 diagnostics))))))

(ert-deftest ox-edn-strict-rejects-unserializable-property-values ()
  (let ((source "Text\n"))
    (with-temp-buffer
      (insert source)
      (org-mode)
      (let ((tree (org-element-parse-buffer)))
        (org-element-put-property tree :bad-value (current-buffer))
        (let ((diagnostics
               (ox-edn-test--strict-diagnostics
                (lambda ()
                  (ox-edn-export-tree-v1
                   tree "docs/value.org" source
                   :diagnostic-policy 'strict)))))
          (should (seq-some
                   (lambda (diagnostic)
                     (eq :ox-edn/unserializable-value
                         (alist-get :code diagnostic)))
                   diagnostics)))))))

(ert-deftest ox-edn-strict-rejects-property-read-errors ()
  (let ((source "Text\n"))
    (with-temp-buffer
      (insert source)
      (org-mode)
      ;; A recognized node with malformed property storage makes the real
      ;; org-element property accessor signal, without mocking exporter code.
      (let* ((tree (append (org-element-parse-buffer)
                           '((headline broken "Text"))))
             (diagnostics
              (ox-edn-test--strict-diagnostics
               (lambda ()
                 (ox-edn-export-tree-v1
                  tree "docs/property.org" source
                  :diagnostic-policy 'strict)))))
          (should (seq-some
                   (lambda (diagnostic)
                     (memq (alist-get :code diagnostic)
                           '(:ox-edn/property-read-error
                             :ox-edn/property-enumeration-error)))
                   diagnostics))))))

(ert-deftest ox-edn-warn-policy-emits-structured-diagnostics ()
  (let ((source "Text\n"))
    (with-temp-buffer
      (insert source)
      (org-mode)
      (let* ((tree (org-element-parse-buffer))
             (tree (append tree
                           '((majutsu-mystery (:begin 1 :end 5) "Text"))))
             (edn (ox-edn-export-tree-v1
                   tree "docs/warn.org" source
                   :diagnostic-policy 'warn)))
        (should (string-match-p ":severity :warning" edn))
        (should (string-match-p ":code :ox-edn/unknown-node-type" edn))
        (should (string-match-p ":source-span" edn))
        (should (string-match-p ":node-type :majutsu-mystery" edn))))))

(ert-deftest ox-edn-v1-rejects-absolute-or-parent-source-paths ()
  (should-error (ox-edn-export-string-v1 "Text\n" "/tmp/source.org" 'strict)
                :type 'ox-edn-source-error)
  (should-error (ox-edn-export-string-v1 "Text\n" "../source.org" 'strict)
                :type 'ox-edn-source-error))

(ert-deftest ox-edn-v1-strict-exports-all-curated-fixtures ()
  (dolist (fixture '("minimal.org" "edge-cases.org"
                     "majutsu-representative.org"))
    (let ((edn (ox-edn-export-string-v1
                (ox-edn-test--fixture-string fixture)
                (concat "test/fixtures/" fixture) 'strict)))
      (should (string-match-p ":ox-edn/schema-version 1" edn))
      (should (string-match-p
               (regexp-quote ":ox-edn/diagnostics []") edn)))))

(ert-deftest ox-edn-v1-strict-exports-full-majutsu-manual-when-configured ()
  (let ((manual (getenv "MAJUTSU_ORG")))
    (unless (and manual (file-readable-p manual))
      (ert-skip "Set MAJUTSU_ORG to enable the cross-repository corpus gate"))
    (let* ((root (or (getenv "MAJUTSU_ROOT")
                     (locate-dominating-file manual ".jj")
                     (locate-dominating-file manual ".git")))
           (output (make-temp-file "ox-edn-majutsu-" nil ".edn")))
      (unwind-protect
          (progn
            (ox-edn-export-file-v1 manual output root 'strict)
            (with-temp-buffer
              (insert-file-contents output)
              (should (search-forward ":ox-edn/schema-version 1" nil t))
              (should-not (search-forward (expand-file-name root) nil t))))
        (when (file-exists-p output) (delete-file output))))))

(provide 'ox-edn-test)
;;; ox-edn-test.el ends here
