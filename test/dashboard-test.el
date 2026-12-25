;;; dashboard-test.el --- Tests for the dashboard menu in init-dashboard.el -*- lexical-binding: t; -*-

;;; Commentary:

;; `init-dashboard.el' is read as data; only the menu constant is evaluated.

;;; Code:

(require 'ert)
(require 'seq)
(require 'test-helper)

(defun dashboard-test--menu ()
  "Return the value of `my-dashboard--menu' without loading the module."
  (eval (nth 2 (test-helper-form "lisp/init-dashboard.el"
                                 'defconst 'my-dashboard--menu))
        t))

(defun dashboard-test--entries ()
  "Return every (LABEL ACTION KEY) entry of the menu, groups flattened."
  (seq-mapcat #'cdr (dashboard-test--menu)))

(ert-deftest dashboard-test-keys-are-unique ()
  "No two entries share a key, across all groups."
  (let ((keys (mapcar (lambda (entry) (nth 2 entry))
                      (dashboard-test--entries))))
    (should keys)
    (should (= (length keys) (length (seq-uniq keys))))))

(ert-deftest dashboard-test-keys-leave-enlight-bindings ()
  "No entry takes `g' or `q', which `enlight-mode-map' binds itself."
  (dolist (entry (dashboard-test--entries))
    (should-not (member (nth 2 entry) '("g" "q")))))

(ert-deftest dashboard-test-entries-are-well-formed ()
  "Each entry has a label, a symbol or form action and a one-character key."
  (dolist (entry (dashboard-test--entries))
    (pcase-let ((`(,label ,action ,key) entry))
      (should (and (stringp label) (not (string-empty-p label))))
      (should (or (symbolp action) (consp action)))
      (should action)
      (should (and (stringp key) (= (length key) 1))))))

(provide 'dashboard-test)
;;; dashboard-test.el ends here
