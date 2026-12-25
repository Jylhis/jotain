;;; init-ai.el --- AI assistants -*- lexical-binding: t; -*-

;; Copyright (C) 2026 Markus Jylhänkangas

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

;; AI tool hierarchy:
;;
;;   claude-code-ide  C-c q         Agentic editing — autonomous multi-file
;;                                  changes via the Claude Code CLI.
;;
;;   my-screenshot              Capture the frame to var/screenshots/;
;;                                  also the `emacs_screenshot' MCP tool,
;;                                  so Claude can see Emacs.
;;
;;   eca              C-c e         Editor Code Assistant — chat, inline
;;                                  completion, rewrite, and MCP through an
;;                                  external `eca' server (C-c . for the menu
;;                                  inside eca windows).
;;
;;   gptel            C-c s         Send region/buffer to an LLM.
;;                    C-c S         Full menu (model, backend, system prompt).
;;
;;   mcp              M-x mcp-connect-server + gptel-mcp-connect
;;                                  Model Context Protocol tool use via gptel.
;;                                  `devenv-mcp-setup' (init-devenv, C-c v M)
;;                                  registers the project's `devenv mcp'
;;                                  server here.
;;
;; gptel defaults to Mistral; Claude, OpenRouter, Gemini and Ollama are
;; selectable from the menu (C-c S, then -m).  There is no fallback: with
;; no Mistral key, sending fails with a message.
;;
;; Auth: API keys (MISTRAL_API_KEY / OPENROUTER_API_KEY / ANTHROPIC_API_KEY /
;; GEMINI_API_KEY) come from the environment, falling back to auth-source (1Password via
;; init-systems.el, or authinfo files from `services.emacsConfig.authSources').
;; The eca server reads keys only from its environment, so
;; `my-ai-export-api-keys' exports missing ones from auth-source before
;; a session starts.  Its OpenRouter and Mistral providers are in
;; config/eca/config.json (opt-in via services.emacsConfig.eca.openrouter.enable
;; and .mistral.enable in Home Manager).

;;; Code:

;;;; Frame screenshots for AI tooling
;;
;; `x-export-frames' needs a cairo build (Linux X11/pgtk), not noGui or NS.

(declare-function x-export-frames "xfns.c" (&optional frames type))
(declare-function my-var-file "init-core" (name))
(declare-function auth-source-pick-first-password "auth-source" (&rest spec))

(defun my-screenshot (&optional file format)
  "Capture the selected frame to FILE; return the absolute path.
FORMAT is one of the symbols `png' (default), `svg' or `pdf'.
FILE defaults to var/screenshots/<timestamp>.<format> under
`my-var-dir'.  Signals `user-error' on tty frames and on
builds without `x-export-frames' (noGui, macOS NS).
Interactively, echo the path and push it onto the kill ring."
  (interactive)
  (unless (display-graphic-p)
    (user-error "my-screenshot needs a graphical frame"))
  (unless (fboundp 'x-export-frames)
    (user-error "x-export-frames unavailable — needs a cairo build (Linux X11/pgtk)"))
  (let* ((format (or format 'png))
         (file (expand-file-name
                (or file
                    (my-var-file
                     (format "screenshots/%s.%s"
                             (format-time-string "%Y%m%dT%H%M%S") format))))))
    (make-directory (file-name-directory file) t)
    (redisplay t)
    (let ((coding-system-for-write 'binary))
      (write-region (x-export-frames nil format) nil file nil 'silent))
    (when (called-interactively-p 'interactive)
      (kill-new file)
      (message "Screenshot: %s" file))
    file))

(defun my-ai--with-global-env (fn &rest args)
  "Apply FN to ARGS outside the buffer's project shell (envrc, devenv)."
  (let ((process-environment (default-value 'process-environment))
        (exec-path (default-value 'exec-path)))
    (apply fn args)))

;;; @doc Agentic multi-file editing through the Claude Code CLI; C-c q
;;; opens its menu. Attached sessions also get an `emacs_screenshot` MCP
;;; tool. Sessions start with the daemon's environment, not the direnv or
;;; devenv environment of the current buffer, which the agent launcher
;;; refuses. Provided by Nix (manzaltu/claude-code-ide.el is not on MELPA).
(use-package claude-code-ide
  :ensure nil
  :defer t
  :bind ("C-c q" . claude-code-ide-menu)
  :functions (claude-code-ide-emacs-tools-setup claude-code-ide-make-tool)
  :custom
  (claude-code-ide-terminal-backend 'vterm)
  ;; Serve custom MCP tools (emacs_screenshot) to attached sessions.
  (claude-code-ide-enable-mcp-server t)
  :config
  (claude-code-ide-emacs-tools-setup)
  ;; The agent launcher refuses to start in a project shell, and the
  ;; package reports that as a missing CLI.  Both internal functions run
  ;; `claude' from the current buffer.
  (dolist (fn '(claude-code-ide--detect-cli claude-code-ide--start-session))
    (when (fboundp fn)
      (advice-add fn :around #'my-ai--with-global-env)))
  ;; Guarded so an upstream API rename degrades to a no-op.
  (when (fboundp 'claude-code-ide-make-tool)
    (claude-code-ide-make-tool
     :name "emacs_screenshot"
     :description "Capture a screenshot of the current Emacs GUI frame and return the absolute path of the written image file. View it by calling Read on the returned path. Fails in tty sessions and non-cairo builds."
     :args '((:name "format" :type string :enum ["png" "svg" "pdf"]
              :optional t :description "Image format; default png"))
     :function (lambda (&optional format)
                 (my-screenshot nil (and format (intern format)))))))

(defvar my-ai-provider-auth-keys
  '(("MISTRAL_API_KEY" "api.mistral.ai" "apikey")
    ("OPENROUTER_API_KEY" "openrouter.ai" "apikey")
    ("ANTHROPIC_API_KEY" "api.anthropic.com" "apikey")
    ("GEMINI_API_KEY" "generativelanguage.googleapis.com" "apikey"))
  "Provider API-key env vars and their auth-source lookup, as (VAR HOST USER).
Read by `my-ai-export-api-keys'.")

(defun my-ai-export-api-keys ()
  "Export any missing provider API key from auth-source into the environment.
For each unset variable in `my-ai-provider-auth-keys', look the
secret up by host and user and `setenv' it, so subprocesses such as the
eca server inherit it.  Set variables are left alone; missing secrets
are skipped."
  (require 'auth-source)
  (dolist (entry my-ai-provider-auth-keys)
    (pcase-let ((`(,var ,host ,user) entry))
      (unless (getenv var)
        (when-let* ((secret (auth-source-pick-first-password
                             :host host :user user)))
          (setenv var secret))))))

;;; @doc Editor Code Assistant: AI pair-programming client (chat, inline
;;; completion, rewrite, MCP) talking to an external `eca` server over
;;; JSONRPC. The server binary is on the wrapper PATH, so nothing is
;;; downloaded. Missing provider keys are exported from auth-source before
;;; a session starts. C-c e starts a session and opens the chat.
(use-package eca
  :defer t
  :bind ("C-c e" . eca)
  :init
  (advice-add 'eca :before #'my-ai-export-api-keys))

;;; @doc Conversational LLM front-end. The default backend is Mistral
;;; (`mistral-small-2603`); Claude on the direct Anthropic API, OpenRouter (an
;;; OpenAI-compatible aggregator behind one key), Gemini and local Ollama
;;; backends are selectable from the C-c S menu. C-c s sends. Keys come from
;;; the environment, then auth-source. Without a Mistral key, sending fails with
;;; a message; it does not fall back to another backend.
(use-package gptel
  :defer t
  :functions (gptel-make-openai gptel-make-anthropic gptel-make-gemini
                                gptel-make-ollama)
  :bind
  (("C-c s" . gptel-send)
   ("C-c S" . gptel-menu))
  :config
  ;; gptel reads only string content.  Mistral returns a list of chunks
  ;; when it reasons, so reasoning is off and Large 4, which always
  ;; reasons, is not offered.
  (setopt gptel-backend
          (gptel-make-openai "Mistral"
            :host "api.mistral.ai"
            :endpoint "/v1/chat/completions"
            :stream t
            ;; A missing key is an error, so a request never fails
            ;; silently and never goes to another provider.
            :key (lambda ()
                   (let ((env (getenv "MISTRAL_API_KEY")))
                     (or (and env (not (string-empty-p env)) env)
                         (auth-source-pick-first-password
                          :host "api.mistral.ai" :user "apikey")
                         (user-error
                          (concat "No Mistral API key: set MISTRAL_API_KEY or"
                                  " add an auth-source entry for"
                                  " api.mistral.ai; to use Claude instead,"
                                  " press C-c S, then -m, and pick a Claude"
                                  " model")))))
            :request-params '(:reasoning_effort "none")
            :models '((mistral-small-2603 :capabilities (tool-use json))))
          gptel-model 'mistral-small-2603)

  (gptel-make-anthropic "Claude"
    :stream t
    :models '(claude-opus-5-5 claude-sonnet-5-5 claude-haiku-5-5)
    :key (lambda ()
           (or (getenv "ANTHROPIC_API_KEY")
               (auth-source-pick-first-password
                :host "api.anthropic.com"
                :user "apikey"))))

  (gptel-make-openai "OpenRouter"
    :host "openrouter.ai"
    :endpoint "/api/v1/chat/completions"
    :stream t
    :key (lambda ()
           (or (getenv "OPENROUTER_API_KEY")
               (auth-source-pick-first-password
                :host "openrouter.ai"
                :user "apikey")))
    ;; Keep in sync with config/eca/config.json
    ;; (providers.openrouter.models); checked by eca-models-in-sync.
    :models '(anthropic/claude-opus-5.5
              anthropic/claude-sonnet-5.5
              anthropic/claude-haiku-5.5
              openai/gpt-5.5
              google/gemini-3.5-flash
              deepseek/deepseek-v4-pro
              qwen/qwen3.5-35b-a3b
              z-ai/glm-4.7))

  (gptel-make-gemini "Gemini"
    :stream t
    :key (lambda ()
           (or (getenv "GEMINI_API_KEY")
               (auth-source-pick-first-password
                :host "generativelanguage.googleapis.com"
                :user "apikey"))))

  ;; Local models, no key needed.
  (gptel-make-ollama "Ollama"
    :stream t
    :host "localhost:11434"
    :models '(llama3.1:latest)))

;;; @doc Model Context Protocol client: lets gptel call tools on
;;; registered MCP servers. Loaded on demand (M-x mcp-connect-server,
;;; `devenv-mcp-setup`).
(use-package mcp
  :defer t)

(provide 'init-ai)
;;; init-ai.el ends here
