;;; systems-test.el --- Tests for the logview wiring -*- lexical-binding: t; -*-

;;; Commentary:

;; `init-systems.el' is read as data, so the module is not loaded.  The
;; nix-fast-build submode must be selected for a log that starts with
;; unprefixed lines, which logview's own guessing gives up on.

;;; Code:

(require 'ert)
(require 'test-helper)

(defvar logview-additional-submodes)
(defvar logview-auto-revert-mode)
(defvar logview-cache-filename)
(defvar logview--entry-regexp)
(defvar logview--submode-name)
(declare-function logview-mode "logview")

(defconst systems-test--log
  (concat "INFO:nix_fast_build.processes:run nix-eval-jobs --workers 1\n"
          "INFO:nix_fast_build.workers:builds: 0\n"
          "memory budget of 4096 MiB exceeded (4145 MiB in use)\n"
          "▶ atlas-vm started\n"
          "INFO:nix_fast_build.workers:builds: 1\n"
          "atlas-vm> created 3 symlinks in user environment\n"
          "atlas-vm> \e[2mmachine # [    0.491409] pci 0000:00:02.0\e[0m\n"
          "atlas-vm> \e[2m[0.00s]\e[0m start all VLans\n"
          "bugsink-vm>   dbus                2 local\n")
  "The line shapes of a nix-fast-build log.")

(defun systems-test--submodes ()
  "Return the `logview-additional-submodes' value of `init-systems.el'."
  (let*((form (test-helper-form "lisp/init-systems.el" 'use-package 'logview))
         (custom (seq-find (lambda (f) (eq (car-safe f) 'logview-additional-submodes))
                           form))
         (format (eval (nth 2 (test-helper-form
                               "lisp/init-systems.el"
                               'defconst 'my-logview-nix-fast-build-format))
                       t)))
    (eval `(let ((my-logview-nix-fast-build-format ,format)) ,(nth 1 custom)) t)))

(defmacro systems-test--with-log (&rest body)
  "Run BODY in a `logview-mode' buffer that holds `systems-test--log'."
  (declare (indent 0))
  `(let ((logview-additional-submodes
          (list (assoc "nix-fast-build" (systems-test--submodes))))
         (logview-auto-revert-mode nil)
         (logview-cache-filename
          (expand-file-name (make-temp-name "logview-cache") temporary-file-directory))
         (logview-mode-hook '(my-logview-nix-fast-build-h)))
     (test-helper-load-defuns "lisp/init-systems.el" 'my-logview-nix-fast-build-h)
     (unwind-protect
         (with-temp-buffer
           (insert systems-test--log)
           (logview-mode)
           ,@body)
       (when (file-exists-p logview-cache-filename)
         (delete-file logview-cache-filename)))))

(defun systems-test--fields (prefix)
  "Return the name and thread of the entry that starts with PREFIX."
  (goto-char (point-min))
  (search-forward prefix)
  (goto-char (line-beginning-position))
  (should (looking-at logview--entry-regexp))
  (list (match-string 3) (match-string 4)))

(ert-deftest systems-test-logview-hook-is-registered ()
  "The `logview' form hooks `my-logview-nix-fast-build-h'."
  (let ((form (test-helper-form "lisp/init-systems.el" 'use-package 'logview)))
    (should (equal (cadr (memq :hook form))
                   '(logview-mode . my-logview-nix-fast-build-h)))))

(ert-deftest systems-test-logview-selects-nix-fast-build ()
  "A log with unprefixed leading lines gets the nix-fast-build submode."
  (skip-unless (require 'logview nil t))
  (systems-test--with-log
    (should (equal logview--submode-name "nix-fast-build"))))

(ert-deftest systems-test-logview-name-and-thread ()
  "The build is the name and the NixOS test node is the thread."
  (skip-unless (require 'logview nil t))
  (systems-test--with-log
    (should (equal (systems-test--fields "atlas-vm> created") '("atlas-vm" "")))
    (should (equal (systems-test--fields "atlas-vm> \e[2mmachine")
                   '("atlas-vm" "machine #")))
    (should (equal (systems-test--fields "atlas-vm> \e[2m[0.00s]") '("atlas-vm" "")))
    (should (equal (systems-test--fields "bugsink-vm>") '("bugsink-vm" "")))
    (goto-char (point-min))
    (should-not (looking-at logview--entry-regexp))))

(provide 'systems-test)
;;; systems-test.el ends here
