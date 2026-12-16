;;; init-llm.el --- Set up LLM and Copilot -*- lexical-binding: nil -*-
(defun my-gptel-key-github-models ()
  "Return GitHub Models API key from auth-source-pass."
  (or (auth-get-passwd :host "Github" :max 1)
      (auth-get-passwd :host "github.com" :max 1)
      (user-error "No GitHub Models API key found in auth-source-pass")))

(defun my-gptel-key-gemini ()
  "Return Gemini API key from auth-source-pass."
  (or (auth-get-passwd :host "Gemini" :max 1)
      (user-error "No Gemini API key found in auth-source-pass")))

(use-package gptel
	     :ensure t
             :commands (gptel gptel-send gptel-menu)
	     :config
	     ;(setq gptel-debug t)
	     ;; OPTIONAL configuration
	;;     (setq gptel-model 'gpt-4o
	;;	   gptel-backend (gptel-make-openai "Github Models" ;Any name you want
	;;					    :host "models.inference.ai.azure.com"
	;;					    :endpoint "/chat/completions?api-version=2024-05-01-preview"
	;;					    :stream t
	;;					    :key #'my-gptel-key-github-models
	;;					    :models '("gpt-4o")))

	     (setq gptel-model 'gemini-3-flash-preview)
	     (setq gptel-backend (gptel-make-gemini "gemini" 
				:key #'my-gptel-key-gemini
				:stream t
				:models '("gemini-3-flash-preview" "gemini-2.5-pro" "gemini-2.5-flash")))


	     (gptel-make-ollama "Ollama"             ;Any name of your choosing
				:host "localhost:11434"               ;Where it's running
				:stream t                             ;Stream responses
				:models '("mistral:latest" "deepseek-r1:8b" "deepseek-r1:32b")))

(use-package copilot
  :ensure t 
  :custom
  (copilot-max-char 100000)
  (copilot-indent-offset-warning-disable t)

  :hook ((python-mode . copilot-mode)
         (python-ts-mode . copilot-mode)
         (emacs-lisp-mode . copilot-mode)
         (ess-r-mode . copilot-mode)
         (sh-mode . copilot-mode))

  :bind
  (:map copilot-completion-map
        ("<tab>" . copilot-accept-completion-by-line)
        ("M-<tab>" . copilot-accept-completion)
        ("M-k" . copilot-previous-completion)
        ("M-l" . copilot-next-completion)
        ("M-;" . copilot-accept-completion-by-word)))

(use-package agent-shell
  :ensure t
  :commands (agent-shell
             agent-shell-anthropic-start-claude-code
             agent-shell-openai-start-codex))

(provide 'init-llm)
