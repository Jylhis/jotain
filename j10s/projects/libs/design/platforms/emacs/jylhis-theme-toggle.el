;;; jylhis-theme-toggle.el --- Switch Jylhis light/dark -*- lexical-binding: t; -*-

;;; Commentary:
;;  Minimal toggle helper. Binds to M-x jylhis-toggle-theme.
;;
;;  If you use auto-dark to follow system appearance, you do not need
;;  this file.  Configure auto-dark-light-theme / auto-dark-dark-theme
;;  instead (see jylhis-themes.el for an example).  This toggle helper
;;  is for consumers who want a manual keybinding to switch themes.

;;; Code:

(require 'seq)
(require 'subr-x)

;; To toggle between the contrast variants, set both:
;;   (setq jylhis-theme-light 'jylhis-light-contrast
;;         jylhis-theme-dark  'jylhis-dark-contrast)
;; Without that, the toggle still keeps the contrast of the theme that is on.
(defvar jylhis-theme-light 'jylhis-light
  "The Jylhis theme for light mode.")
(defvar jylhis-theme-dark 'jylhis-dark
  "The Jylhis theme for dark mode.")

(defun jylhis--current-theme ()
  "Return the enabled Jylhis theme, or nil."
  (seq-find (lambda (theme) (string-prefix-p "jylhis-" (symbol-name theme)))
            custom-enabled-themes))

(defun jylhis--theme-for (mode)
  "Return the theme for MODE (`light' or `dark') in the contrast of the current theme."
  (let ((theme (if (eq mode 'light) jylhis-theme-light jylhis-theme-dark))
        (current (jylhis--current-theme)))
    (if (and current
             (string-suffix-p "-contrast" (symbol-name current))
             (not (string-suffix-p "-contrast" (symbol-name theme))))
        (intern (format "%s-contrast" theme))
      theme)))

;;;###autoload
(defun jylhis-load-theme (&optional mode)
  "Load the Jylhis theme for MODE (`light' or `dark')."
  (interactive
   (list (intern (completing-read "Mode: " '(light dark) nil t))))
  (let ((target (jylhis--theme-for mode)))
    (mapc #'disable-theme custom-enabled-themes)
    (load-theme target t)))

;;;###autoload
(defun jylhis-toggle-theme ()
  "Toggle between the light (Paper) and the dark (Amber) Jylhis theme."
  (interactive)
  (let ((current (jylhis--current-theme)))
    (jylhis-load-theme
     (if (and current (string-prefix-p "jylhis-dark" (symbol-name current))) 'light 'dark))))

(provide 'jylhis-theme-toggle)
;;; jylhis-theme-toggle.el ends here
