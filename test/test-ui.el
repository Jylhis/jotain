;;; test-ui.el --- Theme wiring regression tests -*- lexical-binding: t; -*-

;;; Commentary:

;; The Jylhis themes come from the in-tree design system (projects/libs/design),
;; so the theme symbols `init-ui.el' names can drift from the theme files
;; it generates (as renames have done).  On drift `load-theme'
;; signals and init-ui falls back to Modus.  Byte compilation can't
;; catch it: the `load-theme' calls are skipped in batch.
;;
;; The tests read `init-ui.el' as data instead of loading it, which would
;; pull in doom-modeline, auto-dark, and friends.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'seq)

(defconst test-ui--init-ui-file
  (expand-file-name "lisp/init-ui.el"
                    (locate-dominating-file
                     (or load-file-name buffer-file-name default-directory)
                     "init.el"))
  "Absolute path to the init-ui module under test.")

(defun test-ui--defcustom-default (symbol)
  "Return the default-value form of the defcustom named SYMBOL.
Reads `test-ui--init-ui-file' as data, so no module is loaded.  Returns
nil when SYMBOL has no defcustom in that file."
  (with-temp-buffer
    (insert-file-contents test-ui--init-ui-file)
    (goto-char (point-min))
    (catch 'found
      (condition-case nil
          (while t
            (let ((form (read (current-buffer))))
              (when (and (consp form)
                         (eq (car form) 'defcustom)
                         (eq (nth 1 form) symbol))
                (throw 'found (nth 2 form)))))
        (end-of-file nil)))))

(ert-deftest test-ui-theme-defaults-are-quoted-symbols ()
  "`init-ui.el' names a theme symbol for each system appearance."
  (dolist (var '(my-theme-light my-theme-dark))
    (let ((default (test-ui--defcustom-default var)))
      (should (eq (car-safe default) 'quote))
      (should (symbolp (cadr default))))))

(ert-deftest test-ui-named-themes-are-loadable ()
  "Every theme `init-ui.el' names is one Emacs can actually load.
Skipped when the Jylhis theme package is absent — `init-ui.el' falls
back to Modus in that case, which is a supported configuration."
  (skip-unless (require 'jylhis-themes nil t))
  (let ((available (custom-available-themes)))
    (dolist (var '(my-theme-light my-theme-dark))
      (should (memq (cadr (test-ui--defcustom-default var)) available)))))

(defun test-ui--defun-form (name)
  "Return the `defun' form of NAME read from `test-ui--init-ui-file'."
  (with-temp-buffer
    (insert-file-contents test-ui--init-ui-file)
    (goto-char (point-min))
    (catch 'found
      (condition-case nil
          (while t
            (let ((form (read (current-buffer))))
              (when (and (eq (car-safe form) 'defun) (eq (nth 1 form) name))
                (throw 'found form))))
        (end-of-file nil)))))

(ert-deftest test-ui-modeline-icons-follow-the-frame ()
  "The icon switch follows the frame it is given and skips redundant sets."
  (eval (test-ui--defun-form 'my-ui--apply-modeline-icons) t)
  (defvar doom-modeline-icon)
  (let* ((sets 0)
         (watcher (lambda (&rest _) (setq sets (1+ sets))))
         (old (default-boundp 'doom-modeline-icon)))
    (set-default 'doom-modeline-icon t)
    (add-variable-watcher 'doom-modeline-icon watcher)
    (unwind-protect
        (cl-letf (((symbol-function 'force-mode-line-update) #'ignore)
                  ((symbol-function 'display-graphic-p) (lambda (&optional _f) nil)))
          (my-ui--apply-modeline-icons)
          (should-not doom-modeline-icon)
          (should (= sets 1))
          (my-ui--apply-modeline-icons)
          (should (= sets 1))
          (cl-letf (((symbol-function 'display-graphic-p) (lambda (&optional _f) t)))
            (my-ui--apply-modeline-icons (selected-frame))
            (should (eq doom-modeline-icon t))
            (should (= sets 2))))
      (remove-variable-watcher 'doom-modeline-icon watcher)
      (unless old (makunbound 'doom-modeline-icon)))))

(defun test-ui--use-package-custom (package)
  "Return the `:custom' entries of PACKAGE's `use-package' form as an alist."
  (with-temp-buffer
    (insert-file-contents test-ui--init-ui-file)
    (goto-char (point-min))
    (catch 'found
      (condition-case nil
          (while t
            (let ((form (read (current-buffer))))
              (when (and (eq (car-safe form) 'use-package) (eq (nth 1 form) package))
                (throw 'found
                       (seq-take-while #'consp (cdr (memq :custom form)))))))
        (end-of-file nil)))))

(ert-deftest test-ui-touchpad-scrolling-does-not-accelerate ()
  "Touchpad scrolling uses precision mode and no progressive wheel speed.
The theme's `pixel-scroll-mode' with progressive speed sent touchpad
gestures through `mwheel-scroll' with a growing line count, which ran on
to the end of the buffer."
  (let ((custom (test-ui--use-package-custom 'pixel-scroll)))
    (should (equal (assq 'pixel-scroll-mode custom) '(pixel-scroll-mode nil)))
    (should (equal (assq 'pixel-scroll-precision-mode custom)
                   '(pixel-scroll-precision-mode t)))
    (should (equal (assq 'mouse-wheel-progressive-speed custom)
                   '(mouse-wheel-progressive-speed nil)))))

(provide 'test-ui)
;;; test-ui.el ends here
