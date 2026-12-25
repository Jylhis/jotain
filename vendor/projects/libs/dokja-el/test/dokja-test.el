;;; dokja-test.el --- ERT tests for dokja -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Markus Jylhänkangas

;;; Commentary:

;; The fixtures in test/fixtures are the unedited output of `dokja explore --json'
;; and `dokja query' on a three-file repository (a Go file, an mdoc page and a
;; Markdown file).  The tests stub `process-file' with them.  The last test
;; builds a real index and skips without the `dokja' program.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'dokja)

(defconst dokja-test--dir
  (file-name-directory (or load-file-name buffer-file-name)))

(defun dokja-test--fixture (name)
  "Return the text of the fixture file NAME."
  (with-temp-buffer
    (insert-file-contents (expand-file-name (concat "fixtures/" name) dokja-test--dir))
    (buffer-string)))

(defvar dokja-test--calls nil
  "The argument lists that the stubbed `process-file' received, newest first.")

(defmacro dokja-test--with-index (replies &rest body)
  "Run BODY in a directory with a `.dokja' index and a stubbed `process-file'.
REPLIES is a list of (EXIT . FIXTURE) pairs, one per call in order; the last
one repeats.  `dokja-test--root' is the directory."
  (declare (indent 1))
  `(let* ((dokja-test--root (file-name-as-directory (make-temp-file "dokja-idx" t)))
          (default-directory dokja-test--root)
          (dokja-test--calls nil)
          (replies ,replies))
     (unwind-protect
         (progn
           (make-directory (expand-file-name ".dokja" dokja-test--root))
           (cl-letf (((symbol-function 'executable-find) (lambda (&rest _) "/bin/dokja"))
                     ((symbol-function 'process-file)
                      (lambda (_program _in _dest _display &rest args)
                        (push args dokja-test--calls)
                        (let ((reply (if (cdr replies) (pop replies) (car replies))))
                          (insert (if (cdr reply) (dokja-test--fixture (cdr reply)) ""))
                          (car reply)))))
             ,@body))
       (delete-directory dokja-test--root t))))

(defvar dokja-test--root)

(defun dokja-test--summaries (xrefs)
  "Return the summaries of XREFS."
  (mapcar #'xref-item-summary xrefs))

(ert-deftest dokja-symbols-of-fixture ()
  (let* ((result (dokja--parse-json (dokja-test--fixture "explore-greet.json")))
         (symbols (dokja--symbols result)))
    (should (equal (mapcar (lambda (s) (alist-get 'name s)) symbols) '("Greet")))
    (should (equal (alist-get 'line (car symbols)) 4))))

(ert-deftest dokja-symbols-without-match ()
  (let ((result (dokja--parse-json (dokja-test--fixture "explore-nomatch.json"))))
    (should-not (dokja--symbols result))))

(ert-deftest dokja-cypher-string-escapes ()
  (should (equal (dokja--cypher-string "a\"b\\c") "\"a\\\"b\\\\c\"")))

(ert-deftest dokja-site-line ()
  (should (equal (dokja--site-line "pkg/greet.go:13") 13))
  (should (equal (dokja--site-line "pkg/greet.go:13:7") 13))
  (should-not (dokja--site-line "pkg/greet.go"))
  (should-not (dokja--site-line nil)))

(ert-deftest dokja-xref-definitions ()
  (dokja-test--with-index '((0 . "explore-greet.json"))
    (let ((xrefs (xref-backend-definitions 'dokja "Greet")))
      (should (equal (dokja-test--summaries xrefs) '("Function Greet")))
      (let ((loc (xref-item-location (car xrefs))))
        (should (equal (xref-location-group loc)
                       (expand-file-name "pkg/greet.go" dokja-test--root)))
        (should (equal (xref-file-location-line loc) 4)))
      (should (equal (car dokja-test--calls)
                     '("explore" "--json" "--sections" "source" "--" "Greet"))))))

(ert-deftest dokja-xref-references-use-the-call-site ()
  (dokja-test--with-index '((0 . "explore-greet.json"))
    (let ((xrefs (xref-backend-references 'dokja "Greet")))
      (should (equal (dokja-test--summaries xrefs) '("Function Main")))
      (should (equal (xref-file-location-line (xref-item-location (car xrefs))) 13)))))

(ert-deftest dokja-xref-apropos-searches ()
  (dokja-test--with-index '((0 . "explore-search.json"))
    (let ((xrefs (xref-backend-apropos 'dokja "greet name")))
      (should (equal (sort (dokja-test--summaries xrefs) #'string<)
                     '("Function Greet" "Function Main" "Function Name")))
      (should (equal (car dokja-test--calls)
                     '("explore" "--json" "--sections" "source" "--search" "--" "greet"
                       "name"))))))

(ert-deftest dokja-xref-no-match-is-empty ()
  (dokja-test--with-index '((1 . "explore-nomatch.json"))
    (should-not (xref-backend-definitions 'dokja "Nothing"))))

(ert-deftest dokja-explore-failure-signals ()
  (dokja-test--with-index '((2 . nil))
    (should-error (xref-backend-definitions 'dokja "x") :type 'user-error)))

(ert-deftest dokja-backend-needs-binary-and-index ()
  (dokja-test--with-index '((0 . "explore-greet.json"))
    (should (eq (dokja-xref-backend) 'dokja))
    (cl-letf (((symbol-function 'executable-find) (lambda (&rest _) nil)))
      (should-not (dokja-xref-backend))
      (should-error (dokja--require) :type 'user-error))
    (delete-directory (expand-file-name ".dokja" dokja-test--root))
    (should-not (dokja-xref-backend))
    (should-error (dokja--require) :type 'user-error)))

(ert-deftest dokja-commands-signal-without-index ()
  (let ((default-directory temporary-file-directory))
    (cl-letf (((symbol-function 'executable-find) (lambda (&rest _) "/bin/dokja"))
              ((symbol-function 'locate-dominating-file) (lambda (&rest _) nil)))
      (dolist (command '(dokja-explore dokja-docs-for-symbol-at-point dokja-code-for-doc))
        (should-error (call-interactively command) :type 'user-error)))))

(ert-deftest dokja-commands-signal-without-binary ()
  (cl-letf (((symbol-function 'executable-find) (lambda (&rest _) nil)))
    (dolist (command '(dokja-explore dokja-docs-for-symbol-at-point dokja-code-for-doc))
      (let ((err (should-error (call-interactively command) :type 'user-error)))
        (should (string-match-p "dokja-command" (error-message-string err)))))))

(ert-deftest dokja-loading-adds-no-backend ()
  (should-not (memq 'dokja-xref-backend (default-value 'xref-backend-functions))))

(ert-deftest dokja-xref-mode-is-buffer-local ()
  (with-temp-buffer
    (dokja-xref-mode 1)
    (should (memq 'dokja-xref-backend xref-backend-functions))
    (should-not (memq 'dokja-xref-backend (default-value 'xref-backend-functions)))
    (dokja-xref-mode -1)
    (should-not (memq 'dokja-xref-backend xref-backend-functions))))

(ert-deftest dokja-search-candidates ()
  (dokja-test--with-index '((0 . "explore-search.json"))
    (let* ((table (make-hash-table :test #'equal))
           (cands (dokja--search-candidates dokja-test--root "greet name" table)))
      (should (equal (length cands) 3))
      (should (member "Greet  Function  pkg/greet.go:4" cands))
      (should (equal (alist-get 'line (gethash "Name  Function  pkg/greet.go:8" table)) 8)))))

(ert-deftest dokja-search-candidates-repeat-across-queries ()
  (dokja-test--with-index '((0 . "explore-search.json") (0 . "explore-search.json"))
    (let ((table (make-hash-table :test #'equal)))
      (dokja--search-candidates dokja-test--root "greet name" table)
      (should (equal (length (dokja--search-candidates dokja-test--root "greet name" table))
                     3)))))

(ert-deftest dokja-search-failure-is-reported-not-signalled ()
  (dokja-test--with-index '((2 . nil))
    (let ((dokja--last-message nil)
          (table (make-hash-table :test #'equal)))
      (should-not (dokja--search-candidates dokja-test--root "greet" table))
      (should dokja--last-message))))

(ert-deftest dokja-docs-of-symbol-then-file-without-duplicates ()
  (let* ((result (dokja--parse-json (dokja-test--fixture "explore-greet.json")))
         (docs (dokja--symbol-docs result)))
    (should (equal (mapcar (lambda (d) (alist-get 'id d)) docs)
                   '("page:man:7:greet" "page:md:NOTES.md")))
    (should (equal (alist-get 'line (car docs)) 9))))

(ert-deftest dokja-doc-man-name ()
  (should (equal (dokja--doc-man-name '((id . "page:man:7:dokja-el"))) "dokja-el"))
  (should-not (dokja--doc-man-name '((id . "page:md:NOTES.md")))))

(defun dokja-test--pick-docs (index source)
  "Run the docs command on Greet and pick the doc at INDEX; return what it opened.
SOURCE is the prefix argument."
  (dokja-test--with-index '((0 . "explore-greet.json"))
    (let (opened)
      (cl-letf (((symbol-function 'completing-read)
                 (lambda (_prompt candidates &rest _) (nth index candidates)))
                ((symbol-function 'thing-at-point) (lambda (&rest _) "Greet"))
                ((symbol-function 'dokja--visit)
                 (lambda (file line) (push (list 'file (file-relative-name file dokja-test--root)
                                                 line)
                                           opened)))
                ((symbol-function 'dokja--open-man)
                 (lambda (_root doc) (push (list 'man (alist-get 'id doc)) opened))))
        (dokja-docs-for-symbol-at-point source))
      (car opened))))

(ert-deftest dokja-docs-for-symbol-opens-man-page ()
  (should (equal (dokja-test--pick-docs 0 nil) '(man "page:man:7:greet"))))

(ert-deftest dokja-docs-for-symbol-source-prefix ()
  (should (equal (dokja-test--pick-docs 0 t) '(file "greet.7" 9))))

(ert-deftest dokja-docs-for-symbol-opens-markdown-at-the-line ()
  (should (equal (dokja-test--pick-docs 1 nil) '(file "NOTES.md" 5))))

(ert-deftest dokja-docs-for-symbol-none ()
  (dokja-test--with-index '((0 . "explore-greet.json"))
    (cl-letf (((symbol-function 'thing-at-point) (lambda (&rest _) "Greet"))
              ((symbol-function 'dokja--symbol-docs) (lambda (_) nil)))
      (should-error (dokja-docs-for-symbol-at-point) :type 'user-error))))

(ert-deftest dokja-man-page-opens-the-indexed-file-never-by-name ()
  (let* ((root (file-name-as-directory (make-temp-file "dokja-man" t)))
         (file (expand-file-name "greet.7" root))
         topic)
    (unwind-protect
        (progn
          (write-region "" nil file)
          (require (quote man))
          (cl-letf (((symbol-function 'man)
                     (lambda (&rest _) (ert-fail "opened by name")))
                    ((symbol-function 'Man-getpage-in-background)
                     (lambda (arg) (setq topic arg))))
            (dokja--open-man root '((id . "page:man:7:greet") (section . "7")
                                    (path . "greet.7"))))
          (should (equal topic (concat "-l " (shell-quote-argument file)))))
      (delete-directory root t))))

(ert-deftest dokja-references-ask-for-callers-and-references-only ()
  (dokja-test--with-index '((0 . "explore-greet.json"))
    (xref-backend-references 'dokja "Greet")
    (should (equal (seq-take (car dokja-test--calls) 4)
                   '("explore" "--json" "--sections" "callers,references")))))

(ert-deftest dokja-docs-lookup-asks-for-the-docs-section ()
  (dokja-test--with-index '((0 . "explore-greet.json"))
    (dokja--explore dokja-test--root '("Greet") "docs")
    (should (equal (seq-take (car dokja-test--calls) 4)
                   '("explore" "--json" "--sections" "docs")))))

(ert-deftest dokja-words-follow-double-dash-and-lose-later-dashes ()
  (dokja-test--with-index '((0 . "explore-search.json"))
    (dokja--explore dokja-test--root '("-x" "--help" "-" "y") "source" t)
    (should (equal (nthcdr 4 (car dokja-test--calls))
                   '("--search" "--" "-x" "help" "y")))
    (should-error (dokja--explore dokja-test--root '("") "source") :type 'user-error)))

(ert-deftest dokja-process-uses-utf-8 ()
  (let (seen)
    (dokja-test--with-index '((0 . "explore-greet.json"))
      (cl-letf (((symbol-function 'process-file)
                 (lambda (&rest _)
                   (setq seen (list coding-system-for-read coding-system-for-write
                                    locale-coding-system))
                   0)))
        (dokja--run dokja-test--root "version")))
    (should (equal seen '(utf-8-unix utf-8-unix utf-8-unix)))))

(ert-deftest dokja-page-only-match-offers-the-page ()
  (let* ((result (dokja--parse-json (dokja-test--fixture "explore-page.json")))
         (docs (dokja--symbol-docs result)))
    (should-not (dokja--symbols result))
    (should (equal (mapcar (lambda (d) (alist-get 'path d)) docs) '("NOTES.md")))
    (should (equal (alist-get 'line (car docs)) 1))))

(ert-deftest dokja-two-sections-of-one-page-stay-apart ()
  (let* ((one '((id . "page:man:7:x") (sectionId . "page:man:7:x#a") (line . 5)
                (heading . "A") (path . "x.7")))
         (two '((id . "page:man:7:x") (sectionId . "page:man:7:x#b") (line . 9)
                (heading . "B") (path . "x.7")))
         (result `((files . (((docs . (,one ,two ,one)) (symbols . nil)))))))
    (should (equal (dokja--symbol-docs result) (list one two)))
    (should (string-match-p "  B\\'" (dokja--doc-label two)))))

(ert-deftest dokja-mentions-without-section-id-key-on-id-and-line ()
  (let* ((one '((id . "page:md:N.md") (line . 3) (path . "N.md")))
         (two '((id . "page:md:N.md") (line . 8) (path . "N.md")))
         (result `((files . (((docs . (,one ,two ,one)) (symbols . nil)))))))
    (should (equal (dokja--symbol-docs result) (list one two)))))

(ert-deftest dokja-code-for-doc-jumps-to-the-target ()
  (dokja-test--with-index '((0 . "query-documents.json"))
    (let ((page (expand-file-name "greet.7" dokja-test--root))
          visited)
      (with-temp-buffer
        (setq buffer-file-name page)
        (cl-letf (((symbol-function 'completing-read)
                   (lambda (_prompt candidates &rest _)
                     (seq-find (lambda (c) (string-prefix-p "Greet" c)) candidates)))
                  ((symbol-function 'dokja--visit)
                   (lambda (file line)
                     (setq visited (list (file-relative-name file dokja-test--root) line)))))
          (dokja-code-for-doc))
        (setq buffer-file-name nil))
      (should (equal visited '("pkg/greet.go" 4)))
      (let ((query (cadr (car dokja-test--calls))))
        (should (string-match-p "p\\.path = \"greet\\.7\"" query))
        (should (equal (car (last (car dokja-test--calls) 2)) "query"))))))

(ert-deftest dokja-code-for-doc-info-buffer-matches-by-name ()
  (dokja-test--with-index '((0 . "query-documents.json"))
    (with-temp-buffer
      (setq major-mode 'Info-mode)
      (defvar Info-current-file)
      (let ((Info-current-file "/share/info/emacs-config.info.gz"))
        (cl-letf (((symbol-function 'derived-mode-p) (lambda (&rest _) t)))
          (should (equal (dokja--buffer-doc-match) "p.name = \"emacs-config\"")))))))

(ert-deftest dokja-code-for-doc-needs-a-page-buffer ()
  (dokja-test--with-index '((0 . "query-documents.json"))
    (with-temp-buffer
      (should-error (dokja-code-for-doc) :type 'user-error))))

(ert-deftest dokja-code-for-doc-empty-result ()
  (dokja-test--with-index '((0 . nil))
    (with-temp-buffer
      (setq buffer-file-name (expand-file-name "greet.7" dokja-test--root))
      (unwind-protect
          (should-error (dokja-code-for-doc) :type 'user-error)
        (setq buffer-file-name nil)))))

(ert-deftest dokja-real-index ()
  (skip-unless (and (executable-find "dokja") (executable-find "git")))
  (let* ((dir (file-name-as-directory (make-temp-file "dokja-real" t)))
         (default-directory dir))
    (unwind-protect
        (progn
          (make-directory (expand-file-name "pkg" dir))
          (with-temp-file (expand-file-name "pkg/greet.go" dir)
            (insert "package pkg\n\nfunc Greet() {}\n\nfunc Main() { Greet() }\n"))
          (with-temp-file (expand-file-name "greet.7" dir)
            (insert ".Dd November 22, 2026\n.Dt GREET 7\n.Os\n.Sh NAME\n.Nm greet\n"
                    ".Nd demo\n.Sh DESCRIPTION\nThe function\n.Fn Greet\ngreets.\n"))
          (should (eq 0 (process-file "git" nil nil nil "init" "-q" ".")))
          (should (eq 0 (process-file "dokja" nil nil nil "update" "--init" "--go-ast" "--docs")))
          (should (equal (mapcar #'xref-item-summary (xref-backend-definitions 'dokja "Greet"))
                         '("Function Greet")))
          (should (equal (mapcar #'xref-item-summary (xref-backend-references 'dokja "Greet"))
                         '("Function Main"))))
      (delete-directory dir t))))

(provide 'dokja-test)
;;; dokja-test.el ends here
