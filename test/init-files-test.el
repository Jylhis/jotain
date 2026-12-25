;;; init-files-test.el --- lisp/init-*.el holds only configuration -*- lexical-binding: t; -*-

;;; Commentary:

;; The rule: an init module configures packages and defines none.  It may
;; hold `use-package' forms, `setopt', bindings, hooks and functions of at
;; most `init-files-test-max-lines' lines.  Options, groups, macros, modes
;; and longer functions belong in a package under projects/libs.
;;
;; The scan is textual, so a definition inside a `:preface', `:init' or
;; `:config' body counts like a top-level one.
;;
;; test/init-files-allow.eld lists the definitions that predate the rule,
;; as (FILE NAME...) entries.  An entry that no longer offends fails the
;; test too, so the list only shrinks.

;;; Code:

(require 'ert)
(require 'test-helper)

(defconst init-files-test-max-lines 5
  "The most lines a function in an init module may span.")

(defconst init-files-test--banned
  (rx "(" (or "defcustom" "defgroup" "defmacro" "cl-defmacro"
              (seq "define-" (* (any "a-z-")) "mode"))
      symbol-end)
  "Definition heads an init module may not hold.")

(defconst init-files-test--function
  (rx "(" (or "defun" "cl-defun" "defsubst") symbol-end)
  "Definition heads an init module may hold when the form is short.")

(defun init-files-test--offenders (file)
  "Return the names FILE defines against the rule, as strings."
  (with-temp-buffer
    (insert-file-contents file)
    (emacs-lisp-mode)
    (let ((head (rx (or (regexp init-files-test--banned)
                        (regexp init-files-test--function))))
          names)
      (goto-char (point-min))
      (while (re-search-forward head nil t)
        (let ((start (match-beginning 0))
              ;; `syntax-ppss' moves point to its argument.
              (state (save-excursion
                       (save-match-data (syntax-ppss (match-beginning 0))))))
          (unless (or (nth 3 state) (nth 4 state))
            (let* ((short (save-excursion
                            (goto-char start)
                            (looking-at-p init-files-test--function)))
                   (name (progn (skip-chars-forward " \t\n")
                                (thing-at-point 'symbol t)))
                   (end (save-excursion (goto-char start) (scan-sexps start 1)))
                   (lines (count-lines start end)))
              (unless (and short (<= lines init-files-test-max-lines))
                (push name names))))))
      (nreverse names))))

(defun init-files-test--found ()
  "Return an alist of init module name to its offending definitions."
  (let (found)
    (dolist (file (directory-files (test-helper-file "lisp") t
                                   "\\`init-.*\\.el\\'"))
      (when-let* ((names (init-files-test--offenders file)))
        (push (cons (file-name-nondirectory file) names) found)))
    (nreverse found)))

(defun init-files-test--allowed ()
  "Return the alist read from test/init-files-allow.eld, or nil."
  (let ((file (test-helper-file "test/init-files-allow.eld")))
    (when (file-readable-p file)
      (with-temp-buffer
        (insert-file-contents file)
        (read (current-buffer))))))

(defun init-files-test--difference (left right)
  "Return the \"FILE: NAME\" strings of alist LEFT that RIGHT lacks."
  (let (out)
    (pcase-dolist (`(,file . ,names) left)
      (dolist (name names)
        (unless (member name (cdr (assoc file right)))
          (push (format "%s: %s" file name) out))))
    (nreverse out)))

(ert-deftest init-files-test-scanner-finds-definitions ()
  "The scanner reports banned heads and long functions, nested ones too."
  (let ((file (make-temp-file "init-files-test" nil ".el")))
    (unwind-protect
        (progn
          (with-temp-file file
            (insert ";; (defcustom in-a-comment nil)\n"
                    "(defvar v \"(defgroup in-a-string nil)\")\n"
                    "(defun short () 1)\n"
                    "(defun long ()\n  1\n  2\n  3\n  4\n  5)\n"
                    "(use-package x\n  :config\n  (defcustom nested nil \"Doc.\")\n"
                    "  (define-minor-mode x-mode \"Doc.\"))\n"
                    "(defmacro m () nil)\n"))
          (should (equal (init-files-test--offenders file)
                         '("long" "nested" "x-mode" "m"))))
      (delete-file file))))

(ert-deftest init-files-test-modules-hold-only-configuration ()
  "No init module defines an option, group, macro, mode or long function.
Move the definition to a package under projects/libs."
  (should-not (init-files-test--difference (init-files-test--found)
                                           (init-files-test--allowed))))

(ert-deftest init-files-test-allowlist-has-no-stale-entry ()
  "Every entry of test/init-files-allow.eld still offends.
Delete the entry when its definition has moved out."
  (should-not (init-files-test--difference (init-files-test--allowed)
                                           (init-files-test--found))))

(provide 'init-files-test)
;;; init-files-test.el ends here
