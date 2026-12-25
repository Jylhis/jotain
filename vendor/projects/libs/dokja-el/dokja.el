;;; dokja.el --- Client for the dokja code graph -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Markus Jylhänkangas

;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: tools, matching

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; A client for the `dokja' code graph.  Commands:
;;
;;   `dokja-xref-mode'                    xref definitions, references and
;;                                        apropos from `dokja explore --json'
;;   `dokja-explore'                      search the graph with consult and
;;                                        jump to the symbol
;;   `dokja-docs-for-symbol-at-point'     open a page that documents the symbol
;;   `dokja-code-for-doc'                 list the code that the page in the
;;                                        buffer documents
;;
;; Every command needs the `dokja' program and a `.dokja' index in the
;; current directory or above, and signals a `user-error' without them.
;; The xref backend returns nil instead, so the next backend runs.
;; Loading the file changes nothing: turn `dokja-xref-mode' on where wanted.
;;
;; The search command uses `consult--dynamic-collection' and `consult--read',
;; which are internal to consult.  Pages open
;; from the file that the index names, below the root of the index.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'xref)

(declare-function consult--read "consult")
(declare-function consult--dynamic-collection "consult")
(declare-function man "man")
(declare-function Man-getpage-in-background "man")
(defvar Info-current-file)

(defgroup dokja nil
  "Client for the dokja code graph."
  :group 'tools
  :prefix "dokja-")

(defcustom dokja-command "dokja"
  "The dokja program."
  :type 'string)

(defcustom dokja-index-directory ".dokja"
  "Name of the index directory that dokja keeps at the root of a repository."
  :type 'string)

(defcustom dokja-xref-depth 90
  "Depth of `dokja-xref-backend' in `xref-backend-functions' of a buffer.
A language server backend such as Eglot sits at depth 0, so a higher
depth lets it answer first."
  :type 'integer)

;;;; Running dokja

(defun dokja--binary ()
  "Return the path of `dokja-command' for the current directory, or nil."
  (executable-find dokja-command (file-remote-p default-directory)))

(defun dokja--root ()
  "Return the directory that holds the index of the current directory, or nil."
  (when-let* ((dir (locate-dominating-file default-directory dokja-index-directory)))
    (and (file-directory-p (expand-file-name dokja-index-directory dir))
         (file-name-as-directory (expand-file-name dir)))))

(defun dokja--available-p ()
  "Return non-nil when the program and an index are present."
  (and (dokja--binary) (dokja--root) t))

(defun dokja--require ()
  "Return the root of the index.
Signal a `user-error' that says what is missing."
  (unless (dokja--binary)
    (user-error "Cannot find `%s': install dokja or set `dokja-command'" dokja-command))
  (or (dokja--root)
      (user-error "No `%s' index here or above: run `%s update --init' in the repository"
                  dokja-index-directory dokja-command)))

(defun dokja--first-line (&rest texts)
  "Return the first non-empty line of TEXTS, or \"no output\"."
  (or (seq-some (lambda (text)
                  (seq-find (lambda (l) (not (string-empty-p l)))
                            (mapcar #'string-trim (split-string (or text "") "\n"))))
                texts)
      "no output"))

(defun dokja--run (root &rest args)
  "Run dokja with ARGS in ROOT and return (EXIT STDOUT STDERR).
EXIT is -1 when the program did not start."
  (let ((default-directory root)
        (coding-system-for-read 'utf-8-unix)
        (coding-system-for-write 'utf-8-unix)
        (locale-coding-system 'utf-8-unix)
        (errfile (make-temp-file "dokja-err")))
    (unwind-protect
        (with-temp-buffer
          (let* ((err nil)
                 (code (condition-case e
                           (apply #'process-file dokja-command nil (list t errfile) nil args)
                         (error (setq err (error-message-string e)) -1))))
            (list code (buffer-string)
                  (or err (with-temp-buffer
                            (insert-file-contents errfile)
                            (buffer-string))))))
      (delete-file errfile))))

(defun dokja--parse-json (text)
  "Parse the JSON in TEXT into alists and lists, or return nil."
  (condition-case nil
      (json-parse-string text :object-type 'alist :array-type 'list
                         :null-object nil :false-object nil)
    (error nil)))

(defun dokja--words (words)
  "Return WORDS as dokja takes them after the first word.
The CLI reads a flag again after its first word, so a later word loses
its leading dashes, and an empty word goes."
  (cons (car words)
        (seq-remove #'string-empty-p
                    (mapcar (lambda (w) (string-trim-left w "-+")) (cdr words)))))

(defun dokja--explore (root words sections &optional search)
  "Run `dokja explore --json' for WORDS in ROOT and return the result alist.
SECTIONS is the comma-separated list for `--sections', so that dokja
computes only what the caller reads.  SEARCH non-nil adds `--search'.
Exit status 1 means that nothing matched and still prints a result.
Any other failure is a `user-error'."
  (let ((words (dokja--words (seq-remove #'string-empty-p words))))
    (unless (car words)
      (user-error "Nothing to look up"))
    (pcase-let ((`(,code ,out ,err)
                 (apply #'dokja--run root "explore" "--json" "--sections" sections
                        (append (and search '("--search")) (cons "--" words)))))
      (or (and (memq code '(0 1)) (dokja--parse-json out))
          (user-error "Dokja explore failed: %s" (dokja--first-line err out))))))

(defun dokja--query (root cypher)
  "Run the Cypher statement CYPHER in ROOT and return the rows as alists."
  (pcase-let ((`(,code ,out ,err) (dokja--run root "query" cypher)))
    (if (eq code 0)
        (dokja--parse-json out)
      (user-error "Dokja query failed: %s" (dokja--first-line err out)))))

(defun dokja--cypher-string (string)
  "Return STRING as a double-quoted Cypher literal."
  (concat "\"" (replace-regexp-in-string "[\\\"]" "\\\\\\&" string) "\""))

;;;; Reading a result

(defun dokja--symbols (result)
  "Return the matched symbols of the explore RESULT, across its files."
  (mapcan (lambda (file) (copy-sequence (alist-get 'symbols file)))
          (alist-get 'files result)))

(defun dokja--ref-location (root ref &optional line)
  "Return an xref location for REF, a symbol or reference alist, below ROOT.
LINE overrides the line of REF.  Return nil when REF has no path."
  (when-let* ((path (alist-get 'path ref))
              ((not (string-empty-p path))))
    (xref-make-file-location (expand-file-name path root)
                             (max 1 (or line (alist-get 'line ref) 1)) 0)))

(defun dokja--summary (ref)
  "Return the one-line xref summary of REF."
  (format "%s %s" (or (alist-get 'kind ref) "symbol") (alist-get 'name ref)))

(defun dokja--symbol-xref (root symbol)
  "Return the xref of the definition SYMBOL below ROOT, or nil."
  (when-let* ((loc (dokja--ref-location root symbol)))
    (xref-make (dokja--summary symbol) loc)))

(defun dokja--site-line (site)
  "Return the line number that the edge SITE string ends in, or nil."
  (and (stringp site)
       (string-match "[:@]\\([0-9]+\\)\\(?::[0-9]+\\)?\\'" site)
       (string-to-number (match-string 1 site))))

(defun dokja--edge-xref (root edge)
  "Return the xref of the caller or referrer of EDGE below ROOT, or nil."
  (let ((from (alist-get 'from edge)))
    (when-let* ((loc (dokja--ref-location root from (dokja--site-line (alist-get 'site edge)))))
      (xref-make (dokja--summary from) loc))))

(defun dokja--uniq-xrefs (xrefs)
  "Return XREFS without duplicates of summary and location."
  (let ((seen (make-hash-table :test #'equal)))
    (seq-filter (lambda (x)
                  (let* ((loc (xref-item-location x))
                         (key (list (xref-item-summary x)
                                    (xref-location-group loc)
                                    (xref-location-line loc))))
                    (unless (gethash key seen)
                      (puthash key t seen))))
                (delq nil xrefs))))

;;;; Xref backend

(defun dokja-xref-backend ()
  "Return `dokja' when the program and an index are present, else nil."
  (and (dokja--available-p) 'dokja))

;;;###autoload
(define-minor-mode dokja-xref-mode
  "Find definitions and references of the current buffer with dokja.
The backend steps aside when there is no dokja program or index."
  :lighter nil
  (if dokja-xref-mode
      (add-hook 'xref-backend-functions #'dokja-xref-backend dokja-xref-depth t)
    (remove-hook 'xref-backend-functions #'dokja-xref-backend t)))

(cl-defmethod xref-backend-identifier-completion-table ((_backend (eql dokja)))
  "Offer no completions: dokja has no cheap listing of names."
  nil)

(cl-defmethod xref-backend-definitions ((_backend (eql dokja)) identifier)
  "Return the definitions of IDENTIFIER from the dokja index."
  (let ((root (dokja--require)))
    (dokja--uniq-xrefs
     (mapcar (lambda (s) (dokja--symbol-xref root s))
             (dokja--symbols (dokja--explore root (list identifier) "source"))))))

(cl-defmethod xref-backend-references ((_backend (eql dokja)) identifier)
  "Return the callers and references of IDENTIFIER from the dokja index."
  (let ((root (dokja--require)))
    (dokja--uniq-xrefs
     (mapcan (lambda (s)
               (mapcar (lambda (edge) (dokja--edge-xref root edge))
                       (append (alist-get 'callers s) (alist-get 'references s))))
             (dokja--symbols (dokja--explore root (list identifier) "callers,references"))))))

(cl-defmethod xref-backend-apropos ((_backend (eql dokja)) pattern)
  "Return the symbols that PATTERN finds in the dokja index."
  (let ((root (dokja--require)))
    (dokja--uniq-xrefs
     (mapcar (lambda (s) (dokja--symbol-xref root s))
             (dokja--symbols (dokja--explore root (split-string pattern) "source" t))))))

;;;; Search

(defvar dokja--last-message nil
  "The last failure that `dokja--report' showed.")

(defvar dokja--explore-history nil
  "History of `dokja-explore' queries.")

(defun dokja--report (err)
  "Show the message of the `user-error' ERR once per distinct text."
  (let ((text (error-message-string err)))
    (unless (equal text dokja--last-message)
      (setq dokja--last-message text)
      (message "%s" text))))

(defun dokja--symbol-label (symbol)
  "Return the completion label of SYMBOL: name, kind and place."
  (format "%s  %s  %s:%s" (alist-get 'name symbol) (or (alist-get 'kind symbol) "")
          (or (alist-get 'path symbol) "") (or (alist-get 'line symbol) 1)))

(defun dokja--search-candidates (root query table)
  "Return the candidates of QUERY in ROOT.
Record each symbol in the hash TABLE, which the selection reads; a
label that an earlier query returned still counts as a candidate."
  (condition-case err
      (let ((seen (make-hash-table :test #'equal)) cands)
        (dolist (symbol (dokja--symbols
                         (dokja--explore root (split-string query) "source" t)))
          (let ((label (dokja--symbol-label symbol)))
            (unless (gethash label seen)
              (puthash label t seen)
              (puthash label symbol table)
              (push label cands))))
        (nreverse cands))
    (user-error (dokja--report err) nil)))

(defun dokja--visit (file line)
  "Open FILE at LINE, or the directory FILE in Dired."
  (unless (file-exists-p file)
    (user-error "No such path: %s" file))
  (if (file-directory-p file)
      (dired file)
    (find-file file)
    (when (and line (> line 0))
      (goto-char (point-min))
      (forward-line (1- line)))))

(defun dokja--visit-symbol (root symbol)
  "Jump to SYMBOL, a ref alist, below ROOT."
  (dokja--visit (expand-file-name (or (alist-get 'path symbol) "") root)
                (alist-get 'line symbol)))

;;;###autoload
(defun dokja-explore (&optional initial)
  "Search the dokja graph with consult and jump to the selected symbol.
INITIAL is the initial input."
  (interactive)
  (let ((root (dokja--require))
        (table (make-hash-table :test #'equal)))
    (require 'consult)
    (when-let* ((symbol
                 (consult--read
                  (consult--dynamic-collection
                      (lambda (input) (dokja--search-candidates root input table))
                    :min-input 2)
                  :prompt "Dokja: "
                  :category 'dokja-symbol
                  :sort nil
                  :require-match t
                  :initial initial
                  :lookup (lambda (cand &rest _) (gethash cand table))
                  :history 'dokja--explore-history)))
      (dokja--visit-symbol root symbol))))

;;;; Pages that document a symbol

(defun dokja--doc-man-name (doc)
  "Return the page name of the Doc alist DOC when it is a manual page."
  (when (string-match "\\`page:man:[^:]*:\\(.+\\)\\'" (or (alist-get 'id doc) ""))
    (match-string 1 (alist-get 'id doc))))

(defun dokja--page-doc (page)
  "Return the Doc alist of the PageReport alist PAGE, at its first line."
  `((id . ,(alist-get 'id page))
    (title . ,(alist-get 'title page))
    (section . ,(alist-get 'section page))
    (path . ,(alist-get 'path page))
    (line . 1)))

(defun dokja--doc-key (doc)
  "Return the key that tells the Doc alist DOC from the others.
A section of a page has its own key, a mention with no section is keyed
by page and line."
  (or (alist-get 'sectionId doc)
      (cons (alist-get 'id doc) (alist-get 'line doc))))

(defun dokja--symbol-docs (result)
  "Return the pages that document the matched symbols of the explore RESULT.
The pages of a symbol come first, then those of its file, then the pages
that a query word named.  A section of a page appears once."
  (let (docs)
    (dolist (doc (append (mapcan (lambda (s) (copy-sequence (alist-get 'docs s)))
                                 (dokja--symbols result))
                         (mapcan (lambda (f) (copy-sequence (alist-get 'docs f)))
                                 (alist-get 'files result))))
      (unless (seq-find (lambda (d) (equal (dokja--doc-key d) (dokja--doc-key doc))) docs)
        (push doc docs)))
    (dolist (page (alist-get 'pages result))
      (unless (seq-find (lambda (d) (equal (alist-get 'id d) (alist-get 'id page))) docs)
        (push (dokja--page-doc page) docs)))
    (nreverse docs)))

(defun dokja--doc-label (doc)
  "Return the completion label of the Doc alist DOC."
  (let ((section (alist-get 'section doc))
        (heading (alist-get 'heading doc)))
    (format "%s%s  %s:%s%s"
            (or (alist-get 'title doc) (alist-get 'id doc))
            (if (and section (not (string-empty-p section))) (format " (%s)" section) "")
            (alist-get 'path doc) (or (alist-get 'line doc) 1)
            (if (and heading (not (string-empty-p heading))) (format "  %s" heading) ""))))

(defun dokja--read-doc (docs)
  "Return the member of DOCS that the user picks."
  (if (null (cdr docs))
      (car docs)
    (let ((table (mapcar (lambda (d) (cons (dokja--doc-label d) d)) docs)))
      (cdr (assoc (completing-read "Page: " (mapcar #'car table) nil t) table)))))

(defun dokja--open-man (root doc)
  "Show the manual page DOC of the index ROOT as a manual page.
The file is the one the index names: a page of the indexed repository may
share its name with a page of another repository."
  (let ((file (expand-file-name (alist-get 'path doc) root)))
    (if (and (not (file-remote-p file)) (file-readable-p file))
        (progn
          (require 'man)
          (Man-getpage-in-background (concat "-l " (shell-quote-argument file))))
      (dokja--visit file (alist-get 'line doc)))))

(defun dokja--open-doc (root doc source)
  "Open the page DOC of the index ROOT.
A manual page shows as a manual page, other pages as their file at the line.
SOURCE non-nil opens the file at the line for a manual page as well."
  (let ((section (alist-get 'section doc)))
    (if (and (not source) (dokja--doc-man-name doc)
             section (not (string-empty-p section)))
        (dokja--open-man root doc)
      (dokja--visit (expand-file-name (alist-get 'path doc) root) (alist-get 'line doc)))))

;;;###autoload
(defun dokja-docs-for-symbol-at-point (&optional source)
  "List the pages that document the symbol at point and open the chosen one.
A manual page opens as a manual page, a Markdown page as its file at the
mention.  With a prefix argument SOURCE, open the file at the mention in
both cases."
  (interactive "P")
  (let* ((root (dokja--require))
         (symbol (or (thing-at-point 'symbol t) (user-error "No symbol at point")))
         (docs (dokja--symbol-docs (dokja--explore root (list symbol) "docs"))))
    (unless docs
      (user-error "No page documents `%s'" symbol))
    (dokja--open-doc root (dokja--read-doc docs) source)))

;;;; Code that a page documents

(defun dokja--buffer-doc-match ()
  "Return the Cypher predicate over the Doc p that matches the current buffer.
Signal a `user-error' when the buffer is no page."
  (cond ((and (derived-mode-p 'Info-mode) (bound-and-true-p Info-current-file))
         (format "p.name = %s"
                 (dokja--cypher-string
                  (file-name-sans-extension
                   (string-remove-suffix ".gz"
                                         (file-name-nondirectory Info-current-file))))))
        ((buffer-file-name)
         (format "p.path = %s"
                 (dokja--cypher-string
                  (file-relative-name (file-truename (buffer-file-name))
                                      (file-truename (dokja--require))))))
        (t (user-error "This buffer is no manual page, Info file or Markdown file"))))

(defun dokja--code-for-doc-query (match)
  "Return the Cypher statement for what the page selected by MATCH documents."
  (concat "MATCH (p:Doc) WHERE " match " WITH p.id AS pid "
          "MATCH (d:Doc:DocSection)-[r:documents]->(t) "
          "WHERE d.id = pid OR d.id STARTS WITH concat(pid, \"#\") "
          "RETURN t.id AS id, t.name AS name, label(t) AS kind, t.path AS path, "
          "t.startLine AS line, d.name AS heading "
          "ORDER BY path, line LIMIT 200"))

(defun dokja--target-label (target)
  "Return the completion label of the documented TARGET."
  (format "%s  %s  %s%s" (or (alist-get 'name target) (alist-get 'path target))
          (or (alist-get 'kind target) "")
          (or (alist-get 'path target) "")
          (if-let* ((line (alist-get 'line target))) (format ":%s" line) "")))

;;;###autoload
(defun dokja-code-for-doc ()
  "List the code that the page in the current buffer documents and jump to it.
The buffer is a manual page source, a Markdown file or an Info buffer, and
dokja must have indexed the page."
  (interactive)
  (let* ((root (dokja--require))
         (rows (dokja--query root (dokja--code-for-doc-query (dokja--buffer-doc-match))))
         (rows (seq-filter (lambda (r) (alist-get 'path r)) rows)))
    (unless rows
      (user-error "The index has no page for this buffer, or the page documents no code"))
    (let* ((table (mapcar (lambda (r) (cons (dokja--target-label r) r)) rows))
           (pick (if (cdr table)
                     (cdr (assoc (completing-read "Code: " (mapcar #'car table) nil t) table))
                   (cdar table))))
      (dokja--visit-symbol root pick))))

(provide 'dokja)
;;; dokja.el ends here
