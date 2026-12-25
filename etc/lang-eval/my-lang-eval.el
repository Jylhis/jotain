;;; my-lang-eval.el --- Tier-1 static per-language capability probe -*- lexical-binding: t; -*-

;;; Commentary:

;; With the full config loaded, inspects the live config for every entry in
;; `my-lang-registry' to see which IDE features are wired up.  Needs no
;; language toolchains.  Whether a server actually responds is the Tier-2
;; probe's job (`my-lang-live.el').
;;
;; Per language it records:
;;   • the major mode a sample file resolves to (via `set-auto-mode') and
;;     whether the tree-sitter grammar is loadable (`treesit-ready-p');
;;   • whether eglot resolves a language server for the buffer
;;     (reusing `my-prog--eglot-guess-program') and whether any declared
;;     server binary is on PATH in the build environment;
;;   • the apheleia formatter mapping and its binary's availability;
;;   • the declared DAP adapter and whether a `dape-configs' entry targets
;;     the mode;
;;   • whether templates/default.eld has a section for the mode, and the
;;     registry's inlay-hint flag.
;;
;; Each inspection runs under `condition-case', so a broken language
;; records an error cell instead of aborting the run.
;;
;; Batch entry point (nix/lang-eval.nix `lang-eval-matrix'):
;;   emacs --batch -l <config copy>/early-init.el -l <config copy>/init.el \
;;     -L <this dir> -l my-lang-eval.el
;; with EMACS_CONFIG_LANG_EVAL_OUT pointing at the output directory.  The
;; derivation also sets EMACS_CONFIG_LANG_EVAL_STRICT=1, which exits non-zero on
;; a routing or override regression.
;;
;; Outside lisp/ and test/ on purpose (see my-lang-registry.el).

;;; Code:

(require 'my-lang-registry)
(require 'seq)
(require 'subr-x)

;; Load the lazy prog packages so their `:config' forms populate
;; `eglot-server-programs', `apheleia-mode-alist', and `dape-configs'.
(require 'eglot)
(require 'apheleia nil t)
(require 'dape nil t)
(declare-function my-prog--eglot-guess-program "init-prog")

;;;; Helpers

(defun my-lang-eval--snippet-modes ()
  "Return the major-mode symbols that have a tempel section.
Reads templates/default.eld directly: bare symbols are section headers,
lists are templates."
  (let* ((root (locate-dominating-file
                (or load-file-name buffer-file-name default-directory) "init.el"))
         (eld (and root (expand-file-name "templates/default.eld" root)))
         (modes '()))
    (when (and eld (file-readable-p eld))
      (with-temp-buffer
        (insert-file-contents eld)
        (goto-char (point-min))
        (condition-case nil
            (while t
              (let ((form (read (current-buffer))))
                (when (symbolp form) (push form modes))))
          (end-of-file nil))))
    modes))

(defun my-lang-eval--formatter-symbol ()
  "Return the apheleia formatter symbol for the current buffer's mode, or nil."
  (when (boundp 'apheleia-mode-alist)
    (cdr (seq-find (lambda (cell)
                     (and (symbolp (car cell))
                          (provided-mode-derived-p major-mode (car cell))))
                   apheleia-mode-alist))))

(defun my-lang-eval--dape-configured-p ()
  "Return non-nil when some `dape-configs' entry targets the current mode."
  (when (boundp 'dape-configs)
    (seq-some
     (lambda (config)
       (let* ((plist (cdr config))
              (modes (or (plist-get plist 'modes) (plist-get plist :modes))))
         (seq-some (lambda (m) (provided-mode-derived-p major-mode m))
                   (if (listp modes) modes (list modes)))))
     dape-configs)))

(defun my-lang-eval--any-executable (names)
  "Return the first of NAMES found on PATH, or nil."
  (seq-find #'executable-find names))

;;;; Per-language evaluation

(defun my-lang-eval--one (entry snippet-modes)
  "Evaluate one registry ENTRY, returning a result plist.
SNIPPET-MODES is the set of modes with a tempel section."
  (condition-case err
      (with-temp-buffer
        (let ((buffer-file-name
               (expand-file-name (plist-get entry :sample) temporary-file-directory)))
          ;; Routing and the globals read here do not depend on mode hooks;
          ;; running them for every throwaway buffer only adds noise and
          ;; spurious errors.
          (delay-mode-hooks (set-auto-mode))
          (let* ((expected (plist-get entry :mode))
                 (classic (my-lang-get entry :classic))
                 (grammar (my-lang-get entry :grammar))
                 (servers (my-lang-get entry :servers))
                 (formatter (my-lang-get entry :formatter))
                 (dape (my-lang-get entry :dape))
                 (mode-ok (or (eq major-mode expected)
                              (and classic (eq major-mode classic))
                              (provided-mode-derived-p major-mode expected)))
                 (guessed (ignore-errors (my-prog--eglot-guess-program))))
            (list :id (plist-get entry :id)
                  :name (plist-get entry :name)
                  :expected-mode expected
                  :actual-mode major-mode
                  :mode-ok mode-ok
                  :skip-mode (my-lang-get entry :skip-mode)
                  :grammar grammar
                  :grammar-ready (and grammar
                                      (fboundp 'treesit-ready-p)
                                      (treesit-ready-p grammar t))
                  :servers servers
                  :override (my-lang-get entry :override)
                  :server-wired (and guessed t)
                  :server-guessed guessed
                  :server-avail (and servers (my-lang-eval--any-executable servers))
                  :formatter formatter
                  :formatter-mapped (and (my-lang-eval--formatter-symbol) t)
                  :formatter-avail (and formatter (executable-find formatter))
                  :dape dape
                  :dape-configured (my-lang-eval--dape-configured-p)
                  :snippets (and (memq expected snippet-modes) t)
                  :inlay (and (my-lang-get entry :inlay) t)
                  :live (and (my-lang-get entry :live) t)))))
    (error (list :id (plist-get entry :id)
                 :name (plist-get entry :name)
                 :error (error-message-string err)))))

(defun my-lang-eval-run ()
  "Evaluate every registry entry, returning a list of result plists."
  (let ((snippet-modes (my-lang-eval--snippet-modes)))
    (mapcar (lambda (e) (my-lang-eval--one e snippet-modes))
            my-lang-registry)))

;;;; Rendering

(defun my-lang-eval--cell (result key)
  "Render RESULT's KEY as a matrix cell string."
  (pcase key
    (:mode
     (let ((m (plist-get result :actual-mode)))
       (cond ((not m) "—")
             ((plist-get result :mode-ok) (format "`%s`" m))
             ((plist-get result :skip-mode) (format "`%s`" m))
             (t (format "⚠ `%s` (want `%s`)" m (plist-get result :expected-mode))))))
    (:grammar
     (cond ((not (plist-get result :grammar)) "—")
           ((plist-get result :grammar-ready) "✓")
           (t "✗ not loadable")))
    (:lsp
     (let ((servers (plist-get result :servers)))
       (cond ((not servers) "—")
             (t (format "%s`%s`%s"
                        (if (plist-get result :server-wired) "" "⚠ ")
                        (car servers)
                        (if (plist-get result :server-avail) " ·on PATH" ""))))))
    (:format
     (let ((f (plist-get result :formatter)))
       (cond ((not f) "—")
             (t (format "`%s`%s" f (if (plist-get result :formatter-avail) " ·on PATH" ""))))))
    (:debug
     (let ((d (plist-get result :dape)))
       (if d (format "`%s`" d) "—")))
    (:snippets (if (plist-get result :snippets) "✓" "—"))
    (:inlay (if (plist-get result :inlay) "✓" "—"))
    (:live (if (plist-get result :live) "✓" "—"))))

(defconst my-lang-eval--legend
  "\
**Baseline for every `prog-mode` buffer, no server required:** in-buffer
completion (corfu + cape), on-the-fly diagnostics (flymake), echo-area
documentation (eldoc), and code navigation (xref + imenu + tree-sitter fold +
breadcrumb). A language server, when its binary is on the project's PATH,
*upgrades* completion, docs, navigation, and diagnostics to semantic LSP and
adds go-to-definition into dependencies, references, rename, code actions, and
workspace-symbol search. The columns below capture the language-specific
wiring on top of that baseline.

Legend: ✓ wired · — not wired · ⚠ wired but the live config disagrees with the
registry · *·on PATH* the binary was found in this build environment (servers
normally come from the project's own devenv, so absence here is expected).")

(defun my-lang-eval--render-markdown (results)
  "Return the capability matrix for RESULTS as a Markdown string."
  (let ((rows
         (mapconcat
          (lambda (r)
            (if (plist-get r :error)
                (format "| %s | ERROR: %s | | | | | | |"
                        (plist-get r :name) (plist-get r :error))
              (format "| %s | %s | %s | %s | %s | %s | %s | %s |"
                      (plist-get r :name)
                      (my-lang-eval--cell r :mode)
                      (my-lang-eval--cell r :grammar)
                      (my-lang-eval--cell r :lsp)
                      (my-lang-eval--cell r :format)
                      (my-lang-eval--cell r :debug)
                      (my-lang-eval--cell r :snippets)
                      (my-lang-eval--cell r :inlay))))
          results "\n")))
    (concat
     "# Language support matrix\n\n"
     "Which editor features the configuration wires up for each language it supports, "
     "generated by inspecting the live configuration. Do not edit by hand — "
     "regenerate with `just docs-refresh-lang-matrix`.\n\n"
     my-lang-eval--legend
     "\n\n"
     "| Language | Major mode | Tree-sitter | Language server | Formatter | Debug (DAP) | Snippets | Inlay hints |\n"
     "| --- | --- | --- | --- | --- | --- | --- | --- |\n"
     rows
     "\n")))

(defun my-lang-eval--plist->alist (pl)
  "Convert plist PL to an alist with string keys and JSON-friendly values."
  (let (out)
    (while pl
      (let ((k (substring (symbol-name (pop pl)) 1))
            (v (pop pl)))
        (push (cons k (cond ((and (symbolp v) (not (memq v '(t nil)))) (symbol-name v))
                            ((eq v t) t)
                            ((null v) json-null)
                            ((and (listp v) (seq-every-p #'stringp v)) (vconcat v))
                            ((symbolp v) (symbol-name v))
                            (t v)))
              out)))
    (nreverse out)))

(defun my-lang-eval--json (results)
  "Return RESULTS as a pretty JSON array string."
  (require 'json)
  (let ((json-encoding-pretty-print t))
    (json-encode (vconcat (mapcar #'my-lang-eval--plist->alist results)))))

;;;; Batch driver

(defun my-lang-eval--strict-failures (results)
  "Return a list of human-readable regression strings in RESULTS."
  (let (fails)
    (dolist (r results)
      (let ((name (plist-get r :name)))
        (cond
         ((plist-get r :error)
          (push (format "%s: probe errored: %s" name (plist-get r :error)) fails))
         ((and (not (plist-get r :skip-mode)) (not (plist-get r :mode-ok)))
          (push (format "%s: routed to `%s`, expected `%s`"
                        name (plist-get r :actual-mode) (plist-get r :expected-mode))
                fails))
         ((and (plist-get r :override) (not (plist-get r :server-wired)))
          (push (format "%s: has an explicit eglot-server-programs override but eglot resolved no server"
                        name)
                fails)))))
    (nreverse fails)))

(defun my-lang-eval-batch ()
  "Run the probe and write matrix.md + matrix.json to EMACS_CONFIG_LANG_EVAL_OUT.
With EMACS_CONFIG_LANG_EVAL_STRICT set, exit non-zero on any regression."
  (let* ((out (or (getenv "EMACS_CONFIG_LANG_EVAL_OUT")
                  (error "EMACS_CONFIG_LANG_EVAL_OUT is not set")))
         (results (my-lang-eval-run)))
    (make-directory out t)
    (with-temp-file (expand-file-name "matrix.md" out)
      (insert (my-lang-eval--render-markdown results)))
    (with-temp-file (expand-file-name "matrix.json" out)
      (insert (my-lang-eval--json results)))
    (let ((fails (my-lang-eval--strict-failures results)))
      (when fails
        (message "my-lang-eval: %d regression(s):" (length fails))
        (dolist (f fails) (message "  - %s" f))
        (when (getenv "EMACS_CONFIG_LANG_EVAL_STRICT")
          (kill-emacs 1))))
    (message "my-lang-eval: wrote matrix for %d languages to %s"
             (length results) out)))

;; Auto-run only in batch with an output directory set, so `require' has
;; no side effects.
(when (and noninteractive (getenv "EMACS_CONFIG_LANG_EVAL_OUT"))
  (my-lang-eval-batch))

(provide 'my-lang-eval)
;;; my-lang-eval.el ends here
