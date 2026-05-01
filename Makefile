EMACS ?= emacs
BB ?= bb
ORG_LISP ?= /home/_WD_/.config/emacs/.local/straight/repos/org/lisp

.PHONY: test test-elisp test-render byte-compile

test: test-elisp test-render

test-elisp:
	$(EMACS) --batch -Q \
	  --eval "(add-to-list 'load-path \"$(ORG_LISP)\")" \
	  --eval "(add-to-list 'load-path default-directory)" \
	  --eval "(setq max-lisp-eval-depth 5000 max-specpdl-size 5000)" \
	  --load test/ox-edn-test.el \
	  --funcall ert-run-tests-batch-and-exit

test-render:
	$(BB) -cp src:test -e '(require (quote ox-edn.render-test) (quote ox-edn.index-test)) (let [result (clojure.test/run-tests (quote ox-edn.render-test) (quote ox-edn.index-test))] (when (pos? (+ (:fail result) (:error result))) (System/exit 1)))'

byte-compile:
	$(EMACS) --batch -Q \
	  --eval "(add-to-list 'load-path \"$(ORG_LISP)\")" \
	  --eval "(add-to-list 'load-path default-directory)" \
	  --eval "(batch-byte-compile \"ox-edn.el\")"
