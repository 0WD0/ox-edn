EMACS ?= emacs
BB ?= bb
ORG_LISP ?=
ORG_LOAD_PATH = $(if $(strip $(ORG_LISP)),--directory "$(ORG_LISP)",)
ROAM_DIR ?= org
BUILD_DIR ?= build
EDN_DIR ?= $(BUILD_DIR)/edn
SITE_DIR ?= $(BUILD_DIR)/site
URL_PREFIX ?= /notes/
PORT ?= 8080
SOURCE ?=
OUTPUT ?= $(BUILD_DIR)/export.edn
REPO_ROOT ?=
DIAGNOSTIC_POLICY ?= strict
MAJUTSU_ORG ?=
REPRO_DIR ?= $(BUILD_DIR)/repro

.PHONY: docs-doctor test test-elisp test-render test-repro test-majutsu \
	byte-compile export-v1 export-roam site build-site serve clean

docs-doctor:
	@$(EMACS) --batch -Q $(ORG_LOAD_PATH) \
	  --eval "(require 'org)" \
	  --eval "(princ (format \"emacs=%s org=%s\\n\" emacs-version (org-version)))"
	@$(BB) --version
	@echo "license-policy=BLOCKED_EXTERNAL (owner authorization required; LICENSE intentionally absent)"

test: test-elisp test-render test-repro

test-elisp:
	$(EMACS) --batch -Q $(ORG_LOAD_PATH) \
	  --directory . \
	  --eval "(setq max-lisp-eval-depth 5000 max-specpdl-size 5000)" \
	  --load ox-edn.el \
	  --load test/ox-edn-test.el \
	  --funcall ert-run-tests-batch-and-exit

test-render:
	$(BB) -cp src:test -e '(require (quote ox-edn.envelope-test) (quote ox-edn.render-test) (quote ox-edn.index-test) (quote ox-edn.html-test) (quote ox-edn.static-test)) (let [result (clojure.test/run-tests (quote ox-edn.envelope-test) (quote ox-edn.render-test) (quote ox-edn.index-test) (quote ox-edn.html-test) (quote ox-edn.static-test))] (when (pos? (+ (:fail result) (:error result))) (System/exit 1)))'

test-repro:
	mkdir -p "$(REPRO_DIR)"
	$(EMACS) --batch -Q $(ORG_LOAD_PATH) --directory . --load ox-edn.el \
	  --eval "(ox-edn-export-file-v1 \"test/fixtures/minimal.org\" \"$(REPRO_DIR)/first.edn\" default-directory 'strict)" \
	  --eval "(ox-edn-export-file-v1 \"test/fixtures/minimal.org\" \"$(REPRO_DIR)/second.edn\" default-directory 'strict)"
	cmp "$(REPRO_DIR)/first.edn" "$(REPRO_DIR)/second.edn"

test-majutsu:
	@test -n "$(MAJUTSU_ORG)" || { echo "MAJUTSU_ORG is required" >&2; exit 2; }
	mkdir -p "$(BUILD_DIR)/verification"
	MAJUTSU_ORG="$(MAJUTSU_ORG)" \
	  $(EMACS) --batch -Q $(ORG_LOAD_PATH) --directory . --load ox-edn.el \
	  --eval "(ox-edn-export-file-v1 (getenv \"MAJUTSU_ORG\") \"$(BUILD_DIR)/verification/majutsu.edn\" nil 'strict)"

byte-compile:
	$(EMACS) --batch -Q $(ORG_LOAD_PATH) \
	  --directory . \
	  --eval "(batch-byte-compile \"ox-edn.el\")"

export-v1:
	@test -n "$(SOURCE)" || { echo "SOURCE is required" >&2; exit 2; }
	mkdir -p "$(dir $(OUTPUT))"
	$(EMACS) --batch -Q $(ORG_LOAD_PATH) --directory . --load ox-edn.el \
	  --eval "(ox-edn-export-file-v1 \"$(SOURCE)\" \"$(OUTPUT)\" $(if $(strip $(REPO_ROOT)),\"$(REPO_ROOT)\",nil) '$(DIAGNOSTIC_POLICY))"

export-roam:
	mkdir -p "$(EDN_DIR)"
	$(EMACS) --batch -Q $(ORG_LOAD_PATH) \
	  --directory . \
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
