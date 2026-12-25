;;; {{slug}}-theme.el --- {{label}} theme  -*- lexical-binding: t; -*-
;;
;; GENERATED from the design tokens. Do not edit by hand.
;; Run: bun scripts/generate.mjs
;;
;; Author:      Markus Jylhänkangas
;; Homepage:    https://jylhis.com
;; Keywords:    faces, theme
;; Package-Requires: ((emacs "28.1"))
;;
;;; Commentary:
;;
;;  The {{label}} variant of the Jylhis design system for Emacs.
;;  Modus-style semantic face targeting.  The values come from the design
;;  tokens; design-components(7) Keyboard describes the shared primitives (focus, kbd,
;;  selected-item language).  The package ships light, dark
;;  and their contrast variants from one semantic face map.
;;
;;  Install:
;;    (add-to-list 'custom-theme-load-path "~/.config/emacs/themes/")
;;    (load-theme '{{slug}} t)
;;
;;  `jylhis-theme-toggle.el' adds `jylhis-toggle-theme' for a manual switch.
;;
;;; Code:

(deftheme {{slug}}
  "{{label}}, from the Jylhis design tokens. Modus-derived syntax.")

(let ((class '((class color) (min-colors 256)))

      ;; ── Core palette ──
      (bg            "{{token:bg}}")
      (bg-subtle     "{{token:bg-subtle}}")
      (surface       "{{token:surface}}")
      (surface-raised "{{token:surface-raised}}")
      (fg            "{{token:text}}")
      (fg-muted      "{{token:text-muted}}")
      (fg-heading    "{{token:text-heading}}")
      (fg-faint      "{{token:text-faint}}")
      (accent        "{{token:accent}}")
      (accent-subtle "{{token:accent-subtle}}")
      (label         "{{token:label}}")
      (cursor        "{{token:cursor}}")
      (rule          "{{token:rule}}")
      (border        "{{token:border}}")
      (border-strong "{{token:border-strong}}")
      (decorator     "{{token:border-strong}}")

      ;; ── Syntax / semantic — Modus role taxonomy ──
      (syn-keyword   "{{token:syn-keyword}}") ; violet
      (syn-string    "{{token:syn-string}}") ; green
      (syn-number    "{{token:syn-number}}") ; blue
      (syn-function  "{{token:syn-function}}") ; magenta
      (syn-builtin   "{{token:syn-builtin}}") ; olive
      (syn-type      "{{token:syn-type}}") ; teal
      (syn-variable  "{{token:syn-variable}}") ; sky
      (syn-tag       "{{token:syn-type}}") ; alias of type
      (syn-comment   "{{token:syn-comment}}") ; from red-faint
      (syn-docstring "{{token:syn-docstring}}") ; muted green
      ;; Semantic status — Modus red/yellow/green/blue accents
      (err  "{{token:status-err}}")
      (warn "{{token:status-warn}}")
      (ok   "{{token:status-ok}}")
      (info "{{token:status-info}}"))

  (custom-theme-set-faces
   '{{slug}}

   ;; ─────────────────────────────────────────────
   ;; Frame / base
   ;; ─────────────────────────────────────────────
   `(default             ((,class :background ,bg :foreground ,fg)))
   `(cursor              ((,class :background ,cursor)))
   `(fringe              ((,class :background ,bg)))
   `(vertical-border     ((,class :foreground ,border)))
   `(window-divider      ((,class :foreground ,border)))
   `(window-divider-first-pixel  ((,class :foreground ,border)))
   `(window-divider-last-pixel   ((,class :foreground ,border)))
   `(shadow              ((,class :foreground ,fg-muted)))

   ;; ─────────────────────────────────────────────
   ;; Text emphasis
   ;; ─────────────────────────────────────────────
   `(bold                ((,class :weight bold :foreground ,fg-heading)))
   `(italic              ((,class :slant italic)))
   `(underline           ((,class :underline (:color ,fg-muted))))
   `(link                ((,class :foreground ,accent :underline (:color ,accent))))
   `(link-visited        ((,class :foreground ,syn-number :underline (:color ,syn-number))))

   ;; ─────────────────────────────────────────────
   ;; Selection + region  (design-components(7) Keyboard)
   ;; ─────────────────────────────────────────────
   `(region              ((,class :background ,accent-subtle :extend t)))
   `(secondary-selection ((,class :background ,surface :extend t)))
   `(highlight           ((,class :background ,surface-raised :extend t)))
   `(hl-line             ((,class :background ,bg-subtle :extend t)))
   `(match               ((,class :background ,accent-subtle :foreground ,accent :weight bold)))
   `(isearch             ((,class :background ,accent :foreground ,bg :weight bold)))
   `(isearch-fail        ((,class :background ,err :foreground ,bg)))
   `(lazy-highlight      ((,class :background ,accent-subtle :foreground ,fg)))

   ;; ─────────────────────────────────────────────
   ;; Mode line
   ;; ─────────────────────────────────────────────
   ;; The bar in miniature: the active line has a rule, the inactive one has none. Emacs
   ;; cannot draw the top edge of a box alone, so the rule is above and below. The box of
   ;; the inactive line keeps both lines at one height.
   `(mode-line
     ((,class :background ,bg-subtle :foreground ,fg
              :box (:line-width (1 . {{dim:border.rule}}) :color ,rule))))
   `(mode-line-inactive
     ((,class :background ,bg-subtle :foreground ,fg-muted
              :box (:line-width (1 . {{dim:border.rule}}) :color ,bg-subtle))))
   `(mode-line-highlight ((,class :foreground ,accent :background ,surface-raised)))
   `(mode-line-emphasis  ((,class :foreground ,accent :weight bold)))
   `(mode-line-buffer-id ((,class :foreground ,fg-heading :weight bold)))

   ;; doom-modeline
   `(doom-modeline-bar              ((,class :background ,accent)))
   `(doom-modeline-bar-inactive     ((,class :background ,surface)))
   `(doom-modeline-buffer-file      ((,class :foreground ,fg-heading :weight bold)))
   `(doom-modeline-buffer-modified  ((,class :foreground ,warn :weight bold)))
   `(doom-modeline-buffer-major-mode ((,class :foreground ,syn-tag :weight bold)))
   `(doom-modeline-project-dir      ((,class :foreground ,fg-muted)))
   `(doom-modeline-info             ((,class :foreground ,ok)))
   `(doom-modeline-warning          ((,class :foreground ,warn)))
   `(doom-modeline-urgent           ((,class :foreground ,err)))
   `(doom-modeline-lsp-success      ((,class :foreground ,ok)))
   `(doom-modeline-lsp-warning      ((,class :foreground ,warn)))
   `(doom-modeline-lsp-error        ((,class :foreground ,err)))

   ;; Header-line = the "second toolbar". Kept quiet.
   `(header-line          ((,class :background ,bg-subtle :foreground ,fg-muted
                                   :box (:line-width 3 :color ,bg-subtle))))

   ;; Tab-bar / tab-line — selected tab uses the canonical language
   `(tab-bar              ((,class :background ,bg-subtle :foreground ,fg-muted)))
   `(tab-bar-tab          ((,class :background ,surface :foreground ,fg
                                   :box (:line-width 3 :color ,surface)
                                   :weight bold)))
   `(tab-bar-tab-inactive ((,class :background ,bg-subtle :foreground ,fg-muted
                                   :box (:line-width 3 :color ,bg-subtle))))

   ;; ─────────────────────────────────────────────
   ;; Minibuffer / echo area
   ;; ─────────────────────────────────────────────
   `(minibuffer-prompt    ((,class :foreground ,label :weight bold)))
   `(error                ((,class :foreground ,err   :weight bold)))
   `(warning              ((,class :foreground ,warn  :weight bold)))
   `(success              ((,class :foreground ,ok    :weight bold)))

   ;; ─────────────────────────────────────────────
   ;; Font-lock  (semantic face mapping)
   ;; ─────────────────────────────────────────────
   `(font-lock-builtin-face          ((,class :foreground ,syn-builtin)))
   `(font-lock-comment-face          ((,class :foreground ,syn-comment :slant italic)))
   `(font-lock-comment-delimiter-face ((,class :foreground ,syn-comment)))
   `(font-lock-constant-face         ((,class :foreground ,syn-number)))
   `(font-lock-doc-face              ((,class :foreground ,syn-docstring :slant italic)))
   `(font-lock-function-name-face    ((,class :foreground ,syn-function :weight bold)))
   `(font-lock-keyword-face          ((,class :foreground ,syn-keyword :weight bold)))
   `(font-lock-negation-char-face    ((,class :foreground ,err)))
   `(font-lock-preprocessor-face     ((,class :foreground ,syn-builtin)))
   `(font-lock-regexp-grouping-backslash ((,class :foreground ,syn-function :weight bold)))
   `(font-lock-regexp-grouping-construct ((,class :foreground ,syn-keyword :weight bold)))
   `(font-lock-string-face           ((,class :foreground ,syn-string)))
   `(font-lock-type-face             ((,class :foreground ,syn-type)))
   `(font-lock-variable-name-face    ((,class :foreground ,syn-variable)))
   `(font-lock-warning-face          ((,class :foreground ,warn :weight bold)))

   ;; Tree-sitter richer faces (Emacs 29+)
   `(font-lock-bracket-face          ((,class :foreground ,fg-muted)))
   `(font-lock-delimiter-face        ((,class :foreground ,fg-muted)))
   `(font-lock-escape-face           ((,class :foreground ,syn-function)))
   `(font-lock-misc-punctuation-face ((,class :foreground ,fg-muted)))
   `(font-lock-number-face           ((,class :foreground ,syn-number)))
   `(font-lock-operator-face         ((,class :foreground ,syn-keyword)))
   `(font-lock-property-name-face    ((,class :foreground ,syn-tag)))
   `(font-lock-property-use-face     ((,class :foreground ,syn-tag)))
   `(font-lock-punctuation-face      ((,class :foreground ,fg-muted)))

   ;; ─────────────────────────────────────────────
   ;; Line numbers
   ;; ─────────────────────────────────────────────
   `(line-number              ((,class :background ,bg :foreground ,fg-muted)))
   `(line-number-current-line ((,class :background ,bg-subtle :foreground ,fg :weight bold)))
   `(line-number-major-tick   ((,class :foreground ,fg)))
   `(line-number-minor-tick   ((,class :foreground ,fg-muted)))

   ;; ─────────────────────────────────────────────
   ;; Parens / structure
   ;; ─────────────────────────────────────────────
   `(show-paren-match         ((,class :background ,accent-subtle :foreground ,accent :weight bold)))
   `(show-paren-mismatch      ((,class :background ,err :foreground ,bg :weight bold)))

   ;; rainbow-delimiters
   `(rainbow-delimiters-depth-1-face ((,class :foreground ,syn-keyword)))
   `(rainbow-delimiters-depth-2-face ((,class :foreground ,syn-string)))
   `(rainbow-delimiters-depth-3-face ((,class :foreground ,syn-tag)))
   `(rainbow-delimiters-depth-4-face ((,class :foreground ,syn-number)))
   `(rainbow-delimiters-depth-5-face ((,class :foreground ,syn-function)))
   `(rainbow-delimiters-depth-6-face ((,class :foreground ,accent)))
   `(rainbow-delimiters-depth-7-face ((,class :foreground ,fg-muted)))
   `(rainbow-delimiters-unmatched-face ((,class :foreground ,err :weight bold)))

   ;; ─────────────────────────────────────────────
   ;; Vertico / Consult / Marginalia / Corfu / Orderless
   ;; — this IS the command palette (design-components(7) Keyboard)
   ;; ─────────────────────────────────────────────
   `(vertico-current        ((,class :background ,accent-subtle
                                     :foreground ,fg :extend t
                                     :weight normal)))
   `(vertico-group-title    ((,class :foreground ,fg-muted :slant italic)))
   `(vertico-group-separator ((,class :foreground ,decorator :strike-through t)))

   `(marginalia-key          ((,class :foreground ,label :weight bold)))
   `(marginalia-documentation ((,class :foreground ,fg-muted :slant italic)))
   `(marginalia-date         ((,class :foreground ,syn-number)))
   `(marginalia-file-name    ((,class :foreground ,fg)))
   `(marginalia-size         ((,class :foreground ,fg-muted)))
   `(marginalia-mode         ((,class :foreground ,syn-tag)))
   `(marginalia-function     ((,class :foreground ,syn-function)))
   `(marginalia-type         ((,class :foreground ,syn-tag)))
   `(marginalia-null         ((,class :foreground ,fg-muted)))
   `(marginalia-value        ((,class :foreground ,fg)))

   `(consult-file           ((,class :foreground ,fg)))
   `(consult-bookmark       ((,class :foreground ,syn-number)))
   `(consult-line-number    ((,class :foreground ,fg-muted)))
   `(consult-preview-line   ((,class :background ,bg-subtle :extend t)))
   `(consult-preview-match  ((,class :background ,accent-subtle :foreground ,accent)))

   `(orderless-match-face-0  ((,class :foreground ,accent :weight bold)))
   `(orderless-match-face-1  ((,class :foreground ,syn-string :weight bold)))
   `(orderless-match-face-2  ((,class :foreground ,syn-tag :weight bold)))
   `(orderless-match-face-3  ((,class :foreground ,syn-number :weight bold)))

   `(corfu-default           ((,class :background ,surface-raised :foreground ,fg)))
   `(corfu-current           ((,class :background ,accent-subtle :foreground ,fg)))
   `(corfu-border            ((,class :background ,border-strong)))
   `(corfu-bar               ((,class :background ,accent)))
   `(corfu-echo              ((,class :foreground ,fg-muted :slant italic)))

   ;; Eldoc / tooltip
   `(eldoc-highlight-function-argument ((,class :foreground ,accent :weight bold)))
   `(tooltip                 ((,class :background ,surface-raised :foreground ,fg
                                      :inherit variable-pitch)))

   ;; which-key — the leader cheatsheet (design-components(7) Keyboard)
   `(which-key-key-face        ((,class :foreground ,label :weight bold)))
   `(which-key-group-description-face ((,class :foreground ,syn-tag)))
   `(which-key-command-description-face ((,class :foreground ,fg)))
   `(which-key-local-map-description-face ((,class :foreground ,syn-string)))
   `(which-key-separator-face  ((,class :foreground ,decorator)))
   `(which-key-note-face       ((,class :foreground ,fg-muted)))

   ;; ─────────────────────────────────────────────
   ;; Org
   ;; ─────────────────────────────────────────────
   `(org-level-1    ((,class :foreground ,accent       :weight bold :height 1.4)))
   `(org-level-2    ((,class :foreground ,syn-tag      :weight bold :height 1.2)))
   `(org-level-3    ((,class :foreground ,syn-string   :weight bold :height 1.1)))
   `(org-level-4    ((,class :foreground ,syn-number   :weight bold)))
   `(org-level-5    ((,class :foreground ,syn-function :weight bold)))
   `(org-level-6    ((,class :foreground ,syn-keyword)))
   `(org-level-7    ((,class :foreground ,fg-muted)))
   `(org-level-8    ((,class :foreground ,fg-muted)))

   `(org-document-title      ((,class :foreground ,fg-heading :weight bold :height 1.6)))
   `(org-document-info       ((,class :foreground ,fg-muted)))
   `(org-document-info-keyword ((,class :foreground ,fg-muted)))
   `(org-meta-line           ((,class :foreground ,fg-muted :slant italic)))
   `(org-drawer              ((,class :foreground ,fg-muted)))
   `(org-special-keyword     ((,class :foreground ,syn-tag)))

   `(org-todo                ((,class :foreground ,warn :weight bold :box (:line-width 1 :color ,warn))))
   `(org-done                ((,class :foreground ,ok :weight bold :box (:line-width 1 :color ,ok))))
   `(org-headline-done       ((,class :foreground ,fg-muted :strike-through nil)))

   `(org-date                ((,class :foreground ,syn-number :underline nil)))
   `(org-tag                 ((,class :foreground ,fg-muted :weight normal)))
   `(org-priority            ((,class :foreground ,accent :weight bold)))

   `(org-block               ((,class :background ,bg-subtle :extend t)))
   `(org-block-begin-line    ((,class :background ,bg-subtle :foreground ,fg-muted :extend t)))
   `(org-block-end-line      ((,class :background ,bg-subtle :foreground ,fg-muted :extend t)))
   `(org-code                ((,class :foreground ,syn-string :background ,bg-subtle)))
   `(org-verbatim            ((,class :foreground ,syn-string)))
   `(org-quote               ((,class :foreground ,fg-muted :slant italic)))

   `(org-table               ((,class :foreground ,fg :background ,bg-subtle)))
   `(org-table-header        ((,class :foreground ,fg-heading :background ,surface :weight bold)))

   `(org-link                ((,class :inherit link)))
   `(org-footnote            ((,class :foreground ,syn-number :underline t)))
   `(org-ellipsis            ((,class :foreground ,fg-muted :underline nil)))
   `(org-hide                ((,class :foreground ,bg)))

   ;; org-modern helpers
   `(org-modern-tag          ((,class :foreground ,bg :background ,syn-tag :weight bold)))
   `(org-modern-date-active  ((,class :foreground ,bg :background ,accent :weight bold)))

   ;; Agenda
   `(org-agenda-structure    ((,class :foreground ,accent :weight bold)))
   `(org-agenda-date         ((,class :foreground ,syn-tag :weight bold)))
   `(org-agenda-date-today   ((,class :foreground ,accent :weight bold :underline t)))
   `(org-agenda-date-weekend ((,class :foreground ,fg-muted)))
   `(org-scheduled           ((,class :foreground ,syn-string)))
   `(org-scheduled-today     ((,class :foreground ,ok :weight bold)))
   `(org-scheduled-previously ((,class :foreground ,warn)))
   `(org-upcoming-deadline   ((,class :foreground ,warn)))
   `(org-warning             ((,class :foreground ,warn :weight bold)))

   ;; ─────────────────────────────────────────────
   ;; Dired
   ;; ─────────────────────────────────────────────
   `(dired-directory         ((,class :foreground ,syn-tag :weight bold)))
   `(dired-symlink           ((,class :foreground ,info)))
   `(dired-broken-symlink    ((,class :foreground ,err :strike-through t)))
   `(dired-header            ((,class :foreground ,accent :weight bold)))
   `(dired-mark              ((,class :foreground ,accent)))
   `(dired-marked            ((,class :background ,accent-subtle :foreground ,accent :weight bold)))
   `(dired-perm-write        ((,class :foreground ,warn)))
   `(dired-flagged           ((,class :foreground ,err :weight bold)))
   `(dired-ignored           ((,class :foreground ,fg-muted)))

   ;; ─────────────────────────────────────────────
   ;; Magit / diff
   ;; ─────────────────────────────────────────────
   `(diff-added              ((,class :background ,bg-subtle :foreground ,ok)))
   `(diff-removed            ((,class :background ,bg-subtle :foreground ,err)))
   `(diff-context            ((,class :foreground ,fg-muted)))
   `(diff-hunk-header        ((,class :background ,surface :foreground ,fg-heading :weight bold)))
   `(diff-file-header        ((,class :background ,surface :foreground ,accent :weight bold)))
   `(diff-refine-added       ((,class :background ,accent-subtle :foreground ,fg-heading :weight bold)))
   `(diff-refine-removed     ((,class :background ,accent-subtle :foreground ,fg-heading :weight bold)))

   `(magit-section-heading           ((,class :foreground ,accent :weight bold)))
   `(magit-section-highlight         ((,class :background ,bg-subtle :extend t)))
   `(magit-branch-local              ((,class :foreground ,syn-tag :weight bold)))
   `(magit-branch-remote             ((,class :foreground ,syn-string :weight bold)))
   `(magit-branch-current            ((,class :foreground ,accent :weight bold
                                              :box (:line-width 1 :color ,accent))))
   `(magit-tag                       ((,class :foreground ,syn-number)))
   `(magit-hash                      ((,class :foreground ,fg-muted)))
   `(magit-log-author                ((,class :foreground ,syn-function)))
   `(magit-log-date                  ((,class :foreground ,fg-muted)))
   `(magit-diff-added                ((,class :background ,bg-subtle :foreground ,ok)))
   `(magit-diff-added-highlight      ((,class :background ,surface :foreground ,ok)))
   `(magit-diff-removed              ((,class :background ,bg-subtle :foreground ,err)))
   `(magit-diff-removed-highlight    ((,class :background ,surface :foreground ,err)))
   `(magit-diff-context              ((,class :foreground ,fg-muted)))
   `(magit-diff-context-highlight    ((,class :background ,bg-subtle :foreground ,fg)))
   `(magit-diff-hunk-heading         ((,class :background ,surface :foreground ,fg-heading)))
   `(magit-diff-hunk-heading-highlight ((,class :background ,surface-raised :foreground ,fg-heading :weight bold)))
   `(magit-diffstat-added            ((,class :foreground ,ok)))
   `(magit-diffstat-removed          ((,class :foreground ,err)))

   ;; ─────────────────────────────────────────────
   ;; Flymake / Flycheck
   ;; ─────────────────────────────────────────────
   `(flymake-error           ((,class :underline (:style wave :color ,err))))
   `(flymake-warning         ((,class :underline (:style wave :color ,warn))))
   `(flymake-note            ((,class :underline (:style wave :color ,info))))
   `(flycheck-error          ((,class :underline (:style wave :color ,err))))
   `(flycheck-warning        ((,class :underline (:style wave :color ,warn))))
   `(flycheck-info           ((,class :underline (:style wave :color ,info))))
   `(compilation-error       ((,class :foreground ,err :weight bold)))
   `(compilation-warning     ((,class :foreground ,warn :weight bold)))
   `(compilation-info        ((,class :foreground ,info)))

   ;; ─────────────────────────────────────────────
   ;; Company + Eglot
   ;; ─────────────────────────────────────────────
   `(company-tooltip                      ((,class :background ,surface-raised :foreground ,fg)))
   `(company-tooltip-selection            ((,class :background ,accent-subtle :foreground ,fg)))
   `(company-tooltip-common               ((,class :foreground ,accent :weight bold)))
   `(company-tooltip-annotation           ((,class :foreground ,fg-muted)))
   `(company-scrollbar-bg                 ((,class :background ,surface)))
   `(company-scrollbar-fg                 ((,class :background ,border-strong)))

   `(eglot-highlight-symbol-face          ((,class :background ,surface :weight bold)))
   `(eglot-mode-line                      ((,class :foreground ,accent)))
   `(eglot-diagnostic-tag-deprecated-face ((,class :strike-through t :foreground ,fg-muted)))

   ;; ─────────────────────────────────────────────
   ;; Terminal (vterm / ansi-term)  — ANSI palette
   ;; ─────────────────────────────────────────────
   `(ansi-color-black               ((,class :foreground "{{token:ansi-black}}" :background "{{token:ansi-black}}")))
   `(ansi-color-red                 ((,class :foreground "{{token:ansi-red}}" :background "{{token:ansi-red}}")))
   `(ansi-color-green               ((,class :foreground "{{token:ansi-green}}" :background "{{token:ansi-green}}")))
   `(ansi-color-yellow              ((,class :foreground "{{token:ansi-yellow}}" :background "{{token:ansi-yellow}}")))
   `(ansi-color-blue                ((,class :foreground "{{token:ansi-blue}}" :background "{{token:ansi-blue}}")))
   `(ansi-color-magenta             ((,class :foreground "{{token:ansi-magenta}}" :background "{{token:ansi-magenta}}")))
   `(ansi-color-cyan                ((,class :foreground "{{token:ansi-cyan}}" :background "{{token:ansi-cyan}}")))
   `(ansi-color-white               ((,class :foreground "{{token:ansi-white}}" :background "{{token:ansi-white}}")))
   `(ansi-color-bright-black        ((,class :foreground "{{token:ansi-bright-black}}" :background "{{token:ansi-bright-black}}")))
   `(ansi-color-bright-red          ((,class :foreground "{{token:ansi-bright-red}}" :background "{{token:ansi-bright-red}}")))
   `(ansi-color-bright-green        ((,class :foreground "{{token:ansi-bright-green}}" :background "{{token:ansi-bright-green}}")))
   `(ansi-color-bright-yellow       ((,class :foreground "{{token:ansi-bright-yellow}}" :background "{{token:ansi-bright-yellow}}")))
   `(ansi-color-bright-blue         ((,class :foreground "{{token:ansi-bright-blue}}" :background "{{token:ansi-bright-blue}}")))
   `(ansi-color-bright-magenta      ((,class :foreground "{{token:ansi-bright-magenta}}" :background "{{token:ansi-bright-magenta}}")))
   `(ansi-color-bright-cyan         ((,class :foreground "{{token:ansi-bright-cyan}}" :background "{{token:ansi-bright-cyan}}")))
   `(ansi-color-bright-white        ((,class :foreground "{{token:ansi-bright-white}}" :background "{{token:ansi-bright-white}}")))

   ;; ─────────────────────────────────────────────
   ;; Misc
   ;; ─────────────────────────────────────────────
   `(trailing-whitespace       ((,class :background ,err)))
   `(whitespace-tab            ((,class :foreground ,fg-faint)))
   `(whitespace-space          ((,class :foreground ,fg-faint)))
   `(whitespace-newline        ((,class :foreground ,fg-faint)))
   `(whitespace-indentation    ((,class :foreground ,fg-faint)))
   `(whitespace-line           ((,class :background ,bg-subtle)))
   `(whitespace-trailing       ((,class :background ,err)))

   `(hi-yellow                 ((,class :background ,warn :foreground ,bg)))
   `(hi-pink                   ((,class :background ,syn-number :foreground ,bg)))
   `(hi-green                  ((,class :background ,ok :foreground ,bg)))

   ;; tab-line / centaur-tabs
   `(tab-line-tab-current      ((,class :background ,surface :foreground ,accent :weight bold)))
   `(tab-line-tab              ((,class :background ,bg-subtle :foreground ,fg-muted)))

   ;; hl-todo
   `(hl-todo                   ((,class :foreground ,warn :weight bold)))

   ;; indent-bars
   `(indent-bars-face          ((,class :foreground ,fg-faint)))))

(custom-theme-set-variables
 '{{slug}}
 '(ansi-color-names-vector
   ["{{token:ansi-black}}" "{{token:ansi-red}}" "{{token:ansi-green}}" "{{token:ansi-yellow}}"
    "{{token:ansi-blue}}" "{{token:ansi-magenta}}" "{{token:ansi-cyan}}" "{{token:ansi-white}}"])
 '(ansi-color-faces-vector
   [default default default italic underline success warning error])
 '(hl-todo-keyword-faces
   '(("FIXME"      . "{{token:status-err}}")
     ("BUG"        . "{{token:status-err}}")
     ("TODO"       . "{{token:status-warn}}")
     ("HACK"       . "{{token:status-warn}}")
     ("NOTE"       . "{{token:status-info}}")
     ("REVIEW"     . "{{token:status-info}}")
     ("DEPRECATED" . "{{token:text-muted}}"))))

(provide-theme '{{slug}})

;;;###autoload
(and load-file-name
     (boundp 'custom-theme-load-path)
     (add-to-list 'custom-theme-load-path
                  (file-name-as-directory
                   (file-name-directory load-file-name))))

;;; {{slug}}-theme.el ends here
