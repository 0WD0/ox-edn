EMACS ?= emacs
BB ?= bb
ORG_LISP ?= /home/_WD_/.config/emacs/.local/straight/repos/org/lisp
ROAM_DIR ?= /home/_WD_/org/roam
BUILD_DIR ?= build
EDN_DIR ?= $(BUILD_DIR)/edn
SITE_DIR ?= $(BUILD_DIR)/site
URL_PREFIX ?= /notes/
PORT ?= 8080

.PHONY: test test-elisp test-render byte-compile export-roam site build-site serve clean

test: test-elisp test-render

test-elisp:
	$(EMACS) --batch -Q \
	  --eval "(add-to-list 'load-path \"$(ORG_LISP)\")" \
	  --eval "(add-to-list 'load-path default-directory)" \
	  --eval "(setq max-lisp-eval-depth 5000 max-specpdl-size 5000)" \
	  --load test/ox-edn-test.el \
	  --funcall ert-run-tests-batch-and-exit

test-render:
	$(BB) -cp src:test -e '(require (quote ox-edn.render-test) (quote ox-edn.index-test) (quote ox-edn.html-test) (quote ox-edn.static-test)) (let [result (clojure.test/run-tests (quote ox-edn.render-test) (quote ox-edn.index-test) (quote ox-edn.html-test) (quote ox-edn.static-test))] (when (pos? (+ (:fail result) (:error result))) (System/exit 1)))'

byte-compile:
	$(EMACS) --batch -Q \
	  --eval "(add-to-list 'load-path \"$(ORG_LISP)\")" \
	  --eval "(add-to-list 'load-path default-directory)" \
	  --eval "(batch-byte-compile \"ox-edn.el\")"

export-roam:
	mkdir -p "$(EDN_DIR)"
	$(EMACS) --batch -Q \
	  --eval "(add-to-list 'load-path \"$(ORG_LISP)\")" \
	  --eval "(add-to-list 'load-path default-directory)" \
	  --eval "(setq max-lisp-eval-depth 5000 max-specpdl-size 5000)" \
	  --eval "(require 'ox-edn)" \
	  --eval "(ox-edn-export-roam-directory \"$(ROAM_DIR)\" \"$(EDN_DIR)\")"

site:
	$(BB) -cp src -m ox-edn.static \
	  --edn-dir "$(EDN_DIR)" \
	  --output-dir "$(SITE_DIR)" \
	  --url-prefix "$(URL_PREFIX)"

build-site: export-roam site

serve:
	cd "$(SITE_DIR)" && python3 -m http.server "$(PORT)"

clean:
	rm -rf "$(BUILD_DIR)"
