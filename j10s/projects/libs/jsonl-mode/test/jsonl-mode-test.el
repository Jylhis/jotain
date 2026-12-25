;;; jsonl-mode-test.el --- ERT tests for jsonl-mode -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Markus Jylhänkangas

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'jsonl-mode)

(defmacro jsonl-mode-test--with-buffer (text &rest body)
  "Run BODY in a `jsonl-mode' buffer holding TEXT, drawn once."
  (declare (indent 1) (debug t))
  `(with-temp-buffer
     (insert ,text)
     (set-buffer-modified-p nil)
     (setq buffer-undo-list nil)
     (jsonl-mode)
     (font-lock-mode 1)
     (when jsonl-pretty-mode
       (jit-lock-fontify-now))
     ,@body))

(defun jsonl-mode-test--shown ()
  "Return the buffer as drawn: each `jsonl-display' run folded to its string."
  (let ((pos (point-min))
        (out ""))
    (while (< pos (point-max))
      (let ((next (or (next-single-property-change pos 'jsonl-display)
                      (point-max)))
            (shown (get-text-property pos 'jsonl-display)))
        (setq out (concat out (or shown (buffer-substring-no-properties pos next)))
              pos next)))
    out))

(ert-deftest jsonl-mode-draw-leaves-text-flag-and-undo-alone ()
  (skip-unless (treesit-ready-p 'json t))
  (let ((text "{\"a\":1,\"b\":[1,2]}\n{\"c\":{}}\n"))
    (jsonl-mode-test--with-buffer text
      (should (equal (buffer-substring-no-properties (point-min) (point-max)) text))
      (should-not (buffer-modified-p))
      (should-not buffer-undo-list)
      (should (text-property-not-all (point-min) (point-max) 'jsonl-display nil)))))

(ert-deftest jsonl-mode-displayed-form-is-pretty ()
  (skip-unless (treesit-ready-p 'json t))
  (jsonl-mode-test--with-buffer "{\"a\":1,\"b\":[1,2]}\n"
    (should (equal (jsonl-mode-test--shown)
                   (concat "{\n  \"a\": 1,\n  \"b\": [\n    1,\n    2\n  ]\n}\n")))))

(ert-deftest jsonl-mode-empty-containers-stay-raw ()
  (skip-unless (treesit-ready-p 'json t))
  (jsonl-mode-test--with-buffer "{}\n[]\n"
    (should-not (text-property-not-all (point-min) (point-max) 'jsonl-display nil))
    (should (equal (jsonl-mode-test--shown) "{}\n[]\n"))))

(ert-deftest jsonl-mode-blanks-between-tokens-are-not-doubled ()
  (skip-unless (treesit-ready-p 'json t))
  (jsonl-mode-test--with-buffer "{\"a\": 1,  \"b\" :2}\n"
    (should (equal (jsonl-mode-test--shown)
                   "{\n  \"a\": 1,\n  \"b\": 2\n}\n"))))

(ert-deftest jsonl-mode-edit-redraws-with-new-depth ()
  (skip-unless (treesit-ready-p 'json t))
  (jsonl-mode-test--with-buffer "{\"a\":1}\n"
    (goto-char (point-min))
    (search-forward ":")
    (delete-char 1)
    (insert "{\"x\":2}")
    (jit-lock-fontify-now)
    (should (equal (jsonl-mode-test--shown)
                   "{\n  \"a\": {\n    \"x\": 2\n  }\n}\n"))))

(ert-deftest jsonl-mode-off-removes-the-property ()
  (skip-unless (treesit-ready-p 'json t))
  (jsonl-mode-test--with-buffer "{\"a\":1}\n"
    (jsonl-pretty-mode -1)
    (should-not (text-property-not-all (point-min) (point-max) 'jsonl-display nil))
    (should-not (assq 'display char-property-alias-alist))
    (should-not (buffer-modified-p))))

(ert-deftest jsonl-mode-off-under-narrowing-clears-the-whole-buffer ()
  (skip-unless (treesit-ready-p 'json t))
  (jsonl-mode-test--with-buffer "{\"a\":1}\n{\"b\":2}\n"
    (goto-char (point-min))
    (forward-line 1)
    (narrow-to-region (point) (point-max))
    (jsonl-pretty-mode -1)
    (widen)
    (should-not (text-property-not-all (point-min) (point-max) 'jsonl-display nil))))

(ert-deftest jsonl-mode-draws-under-narrowing ()
  (skip-unless (treesit-ready-p 'json t))
  (jsonl-mode-test--with-buffer "{\"a\":1}\n{\"b\":2}\n"
    (goto-char (point-min))
    (forward-line 1)
    (narrow-to-region (point) (point-max))
    (jsonl-pretty-mode -1)
    (jsonl-pretty-mode 1)
    (jit-lock-fontify-now)
    (widen)
    (should (equal (jsonl-mode-test--shown) "{\"a\":1}\n{\n  \"b\": 2\n}\n"))))

(ert-deftest jsonl-mode-major-mode-change-clears-the-drawing ()
  (skip-unless (treesit-ready-p 'json t))
  (jsonl-mode-test--with-buffer "{\"a\":1}\n"
    (should (text-property-not-all (point-min) (point-max) 'jsonl-display nil))
    (fundamental-mode)
    (should-not (text-property-not-all (point-min) (point-max) 'jsonl-display nil))
    (should-not (buffer-modified-p))))

(ert-deftest jsonl-mode-alias-entry-is-added-once-and-removed ()
  (skip-unless (treesit-ready-p 'json t))
  (with-temp-buffer
    (let ((other '(face font-lock-face)))
      (setq-local char-property-alias-alist (list other))
      (jsonl-pretty-mode 1)
      (jsonl-pretty-mode 1)
      (should (equal (cl-count '(display jsonl-display) char-property-alias-alist
                               :test #'equal)
                     1))
      (jsonl-pretty-mode -1)
      (should (equal char-property-alias-alist (list other))))))

(ert-deftest jsonl-mode-big-buffer-opens-raw ()
  (skip-unless (treesit-ready-p 'json t))
  (let ((jsonl-pretty-max-size 4))
    (jsonl-mode-test--with-buffer "{\"a\":1}\n"
      (should-not jsonl-pretty-mode)
      (should truncate-lines)
      (should-not (text-property-not-all (point-min) (point-max) 'jsonl-display nil)))))

(ert-deftest jsonl-mode-kill-text-has-no-drawing-property ()
  (skip-unless (treesit-ready-p 'json t))
  (jsonl-mode-test--with-buffer "{\"a\":1}\n"
    (let ((text (filter-buffer-substring (point-min) (point-max))))
      (should-not (text-property-not-all 0 (length text) 'jsonl-display nil text)))))

(ert-deftest jsonl-mode-write-region-keeps-the-bytes ()
  (skip-unless (treesit-ready-p 'json t))
  (let ((file (make-temp-file "jsonl-mode-" nil ".jsonl"))
        (text "{\"a\":1,\"b\":[1,2]}\n{\"c\": 3}\n"))
    (unwind-protect
        (progn
          (let ((coding-system-for-write 'utf-8-unix))
            (write-region text nil file))
          (with-current-buffer (find-file-noselect file)
            (jsonl-mode)
            (jit-lock-fontify-now)
            (should (text-property-not-all (point-min) (point-max) 'jsonl-display nil))
            (save-buffer)
            (kill-buffer))
          (should (equal (with-temp-buffer
                           (insert-file-contents-literally file)
                           (buffer-string))
                         text)))
      (delete-file file))))

(defun jsonl-mode-test--apply-read-only (regexp name)
  "Return `buffer-read-only' after REGEXP is applied to a buffer visiting NAME."
  (with-temp-buffer
    (setq buffer-file-name name)
    (jsonl-mode)
    (setq-local jsonl-read-only-regexp regexp)
    (run-hooks 'hack-local-variables-hook)
    (set-buffer-modified-p nil)
    (prog1 buffer-read-only
      (setq buffer-file-name nil))))

(ert-deftest jsonl-mode-read-only-matching-name ()
  (should (jsonl-mode-test--apply-read-only "/TODO[^/]*\\.jsonl\\'" "/r/TODO.agents.jsonl")))

(ert-deftest jsonl-mode-read-only-skips-other-names ()
  (should-not (jsonl-mode-test--apply-read-only "/TODO[^/]*\\.jsonl\\'" "/r/data.jsonl")))

(ert-deftest jsonl-mode-read-only-nil-does-nothing ()
  (should-not (jsonl-mode-test--apply-read-only nil "/r/TODO.agents.jsonl")))

(ert-deftest jsonl-mode-draws-in-a-read-only-buffer ()
  (skip-unless (treesit-ready-p 'json t))
  (let ((text "{\"a\":1}\n"))
    (jsonl-mode-test--with-buffer text
      (jsonl-pretty-mode -1)
      (read-only-mode 1)
      (jsonl-pretty-mode 1)
      (jit-lock-fontify-now)
      (should buffer-read-only)
      (should (equal (jsonl-mode-test--shown) "{\n  \"a\": 1\n}\n"))
      (should (equal (buffer-substring-no-properties (point-min) (point-max)) text))
      (should-not (buffer-modified-p)))))

(provide 'jsonl-mode-test)
;;; jsonl-mode-test.el ends here
