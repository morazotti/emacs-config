;; -*- lexical-binding: t; -*-
(require 'ai-agent-omp-config)

(use-package agent-shell
  :ensure t
  :config

  (setq agent-shell-omp-models (vector "anthropic/claude-opus-5-5"
                                       "anthropic/claude-sonnet-5-5"
                                       "anthropic/claude-fable-5-1"
                                       "anthropic/claude-haiku-5-5"
                                       "openai/gpt-5.6"
                                       "openai/gpt-5.5"
                                       "openai/gpt-5.4-mini"
                                       "google/gemini-3.8-flash"
                                       "google/gemini-3.5-flash-lite"))
  (setq agent-shell-anthropic-authentication
        (agent-shell-anthropic-make-authentication :login t))
  
  (setq agent-shell-anthropic-claude-environment
        (let ((dwave-token (auth-source-pick-first-password
                            :host "dwave" :user "apikey")))
          (apply #'agent-shell-make-environment-variables
                 (append (when dwave-token
                           (list "DWAVE_API_TOKEN" dwave-token))
                         (list :inherit-env t)))))

  (setq agent-shell-preferred-agent-config
        (agent-shell-anthropic-make-claude-code-config))

  ;; Ao restaurar uma sessão, mostra o histórico completo no buffer (precisa
  ;; de `session/load' no agente; senão cai em `minimal'/`first-last').
  (setq agent-shell-session-restore-verbosity 'full)

  (setq agent-shell-google-authentication
        (agent-shell-google-make-authentication
         :api-key (lambda () (auth-source-pass-get 'secret "google-api-key"))))
  (setq agent-shell-google-gemini-environment
        (agent-shell-make-environment-variables :inherit-env t))
  (setq agent-shell-google-gemini-acp-command
        '("gemini" "--experimental-acp" "--allowed-tools" "run_shell_command"))

  ;; Só estes modelos aparecem no seletor (C-c C-v). Ids exatos
  ;; "provider/modelo"; veja com `omp models'. O omp lê o filtro de um arquivo
  ;; de config (--config), gerado aqui em JSON, que também é YAML válido.
  (let ((overlay (make-temp-file "omp-agent-shell-" nil ".yml"
                                 (json-encode
                                  `((enabledModels . ,agent-shell-omp-models))))))
    (add-hook 'kill-emacs-hook
              `(lambda () (ignore-errors (delete-file ,overlay))))
    (setq agent-shell-omp-acp-command (list "omp" "acp" "--config" overlay)))

  (setq agent-shell-omp-environment
        (let ((openai-key (auth-source-pick-first-password
                           :host "api.openai.com"))
              (gemini-key (auth-source-pick-first-password
                           :host "generativelanguage.googleapis.com")))
          (apply #'agent-shell-make-environment-variables
                 (append (when openai-key
                           (list "OPENAI_API_KEY" openai-key))
                         (when gemini-key
                           (list "GEMINI_API_KEY" gemini-key))
                         (list :inherit-env t)))))
  :bind (:map agent-shell-mode-map
              ("RET" . newline)
              ("C-c RET" . shell-maker-submit)
              ("C-c C-k" . agent-shell-interrupt)))

(straight-use-package
 '(agent-ui :host github :repo "smyrgeorge/agent-ui"
            :files (:defaults "bin" "skills" "assets")))

(straight-use-package
 '(agent-workspace :host github :repo "smyrgeorge/agent-workspace"
                   :files (:defaults "bin" "starters")))

(require 'agent-workspace)
(server-start)            ; bin/agent-workspace reaches Emacs through it
(agent-workspace-mode 1)
(with-eval-after-load 'agent-shell
  (define-key agent-shell-mode-map (kbd "C-c w") agent-workspace-session-map))

(use-package agent-shell-tramp
  :straight (:host github :repo "junyi-hou/agent-shell-tramp" :branch "main")
  :after agent-shell
  :config
  (agent-shell-tramp-mode 1))

(provide 'ai-agent-config)
