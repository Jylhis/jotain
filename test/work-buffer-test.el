;;; work-buffer-test.el --- Unibyte work buffer leak and raw byte trap -*- lexical-binding: t; -*-

;;; Commentary:

;; BUGS.md `emacs-mdx-raw-bytes-json'.  `work-buffer--release' keeps a
;; unibyte work buffer unibyte, so the next `with-work-buffer' user fills a
;; unibyte buffer and `replace-region-contents' copies raw bytes into a
;; multibyte buffer.  lisp/init-core.el carries the advice and the trap;
;; init-core.el is read as data and only the two defuns are evaluated.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'subr-x)
(require 'test-helper)

(defvar-local my-core--raw-bytes-reported nil)
(defvar my-core--raw-bytes-buffer "*raw-bytes*")

(defconst work-buffer-test--advice #'my-core--work-buffer-reset-multibyte
  "The advice function of lisp/init-core.el.")

(defun work-buffer-test--load ()
  "Evaluate the functions under test out of lisp/init-core.el."
  (test-helper-load-defuns "lisp/init-core.el"
                           'my-core--work-buffer-reset-multibyte
                           'my-core--log-raw-bytes
                           'my-core--report-raw-bytes))

(defun work-buffer-test--poison ()
  "Leave a unibyte buffer in the work buffer pool."
  (with-work-buffer (set-buffer-multibyte nil)))

(defmacro work-buffer-test--with-advice (&rest body)
  "Run BODY with the reset advice on `work-buffer--release'."
  (declare (indent 0))
  `(let ((was-present (advice-member-p work-buffer-test--advice
                                       'work-buffer--release)))
     (work-buffer-test--load)
     (advice-add 'work-buffer--release :before work-buffer-test--advice)
     (unwind-protect (progn ,@body)
       (unless was-present
         (advice-remove 'work-buffer--release work-buffer-test--advice)))))

(defmacro work-buffer-test--clean-pool (&rest body)
  "Run BODY with an empty work buffer pool, killing the buffers it fills."
  (declare (indent 0))
  `(let ((work-buffer--list nil))
     (unwind-protect (progn ,@body)
       (mapc #'kill-buffer (seq-filter #'buffer-live-p work-buffer--list)))))

(ert-deftest work-buffer-leak-upstream ()
  "Canary: a pooled work buffer stays unibyte without the advice.
When this fails, upstream Emacs resets `enable-multibyte-characters' in
`work-buffer--release'.  Then remove `my-core--work-buffer-reset-multibyte'
from lisp/init-core.el and drop this test."
  (let ((present (advice-member-p work-buffer-test--advice
                                  'work-buffer--release)))
    (advice-remove 'work-buffer--release work-buffer-test--advice)
    (unwind-protect
        (work-buffer-test--clean-pool
          (work-buffer-test--poison)
          (with-work-buffer
            (should-not enable-multibyte-characters)))
      (when present
        (advice-add 'work-buffer--release :before work-buffer-test--advice)))))

(ert-deftest work-buffer-released-multibyte ()
  "With the advice the next work buffer user gets a multibyte buffer."
  (work-buffer-test--clean-pool
    (work-buffer-test--with-advice
      (work-buffer-test--poison)
      (with-work-buffer
        (should enable-multibyte-characters)))))

(ert-deftest work-buffer-replace-keeps-text ()
  "UTF-8 text read in a pooled work buffer survives `replace-region-contents'."
  (let ((file (make-temp-file "work-buffer-test" nil ".txt")))
    (unwind-protect
        (work-buffer-test--clean-pool
          (work-buffer-test--with-advice
            (let ((coding-system-for-write 'utf-8))
              (write-region "résumé and more text\n" nil file nil 'silent))
            (work-buffer-test--poison)
            (with-work-buffer
              (insert-file-contents file)
              (let ((source (current-buffer)))
                (with-temp-buffer
                  (insert "resume or less text\n")
                  (replace-region-contents (point-min) (point-max) source)
                  (should (equal (buffer-string)
                                 "r\u00e9sum\u00e9 and more text\n"))
                  (should-not (string-match-p "[\x3FFF80-\x3FFFFF]" (buffer-string)))
                  (should (json-serialize (list :text (buffer-string)))))))))
      (delete-file file))))

(defmacro work-buffer-test--with-trap (&rest body)
  "Run BODY in a file buffer with the trap, a private log and a warning count.
BODY sees `warnings'; the log buffer is `my-core--raw-bytes-buffer'."
  (declare (indent 0))
  `(let ((my-core--raw-bytes-buffer "*raw-bytes-test*")
         (warnings 0))
     (work-buffer-test--load)
     (unwind-protect
         (cl-letf (((symbol-function 'display-warning)
                    (lambda (&rest _) (cl-incf warnings))))
           (with-temp-buffer
             (setq buffer-file-name "/nonexistent/raw-bytes-test.txt")
             (add-hook 'after-change-functions #'my-core--report-raw-bytes nil t)
             ,@body
             (set-buffer-modified-p nil)))
       (when (get-buffer my-core--raw-bytes-buffer)
         (kill-buffer my-core--raw-bytes-buffer)))))

(ert-deftest raw-bytes-trap-reports ()
  "The first raw byte in a file buffer is reported once, with a backtrace."
  (work-buffer-test--with-trap
    (insert "plain text ")
    (should-not (get-buffer my-core--raw-bytes-buffer))
    (insert (unibyte-char-to-multibyte #xC3))
    (should (get-buffer my-core--raw-bytes-buffer))
    (insert (unibyte-char-to-multibyte #xA9))
    (with-current-buffer my-core--raw-bytes-buffer
      (should (= 1 (how-many "^20[0-9T:+-]+ raw bytes in " (point-min))))
      (should (string-match-p "my-core--report-raw-bytes" (buffer-string))))
    (should (= warnings 1))))

(ert-deftest raw-bytes-trap-keeps-match-data ()
  "The report leaves the caller's match data alone."
  (work-buffer-test--with-trap
    (string-match "c" "abc")
    (let ((before (match-data)))
      (insert (unibyte-char-to-multibyte #xC3))
      (should (get-buffer my-core--raw-bytes-buffer))
      (should (equal (match-data) before)))))

(ert-deftest raw-bytes-trap-writes-read-only-log ()
  "A read-only log buffer still receives the entry."
  (work-buffer-test--with-trap
    (with-current-buffer (get-buffer-create my-core--raw-bytes-buffer)
      (setq buffer-read-only t))
    (insert (unibyte-char-to-multibyte #xC3))
    (with-current-buffer my-core--raw-bytes-buffer
      (should (= 1 (how-many "^20[0-9T:+-]+ raw bytes in " (point-min)))))
    (should (= warnings 1))))

(ert-deftest work-buffer-fix-registered ()
  "lisp/init-core.el installs the advice and the after-change hook."
  (let ((forms (test-helper-forms "lisp/init-core.el")))
    (should (seq-some
             (lambda (f)
               (equal f '(advice-add 'work-buffer--release :before
                                     #'my-core--work-buffer-reset-multibyte)))
             forms))
    (should (seq-some
             (lambda (f)
               (equal f '(add-hook 'after-change-functions
                                   #'my-core--report-raw-bytes)))
             forms))))

(provide 'work-buffer-test)
;;; work-buffer-test.el ends here
