;;; ox-edn-test.el --- Tests for ox-edn  -*- lexical-binding: t; -*-

(require 'ert)
(require 'ox-edn)
(require 'org)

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

(provide 'ox-edn-test)
;;; ox-edn-test.el ends here
