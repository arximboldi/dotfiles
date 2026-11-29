;;; emacs config file -- Juan Pedro Bolívar Puente  -*- lexical-binding: t; -*-

(use-package gptel
  :bind (("C-c g g" . gptel-send)
         ("C-c g c" . gptel)       ;; Open GPTel (or switch to it)
         ("C-c g s" . gptel-send)
         ("C-c g m" . gptel-menu)
         :map gptel-mode-map
         ("C-<return>" . gptel-send)
         ("C-c m"      . gptel-menu)
         ("C-c M-n"    . gptel-history-next)
         ("C-c M-p"    . gptel-history-previous))
  :config
  (setq gptel-backends (list (gptel-make-gh-copilot "Copilot")))
  (setq gptel-backend (gptel-make-gh-copilot "Copilot"))
  (setq gptel-default-backend "Copilot")
  (setq gptel-default-mode 'org-mode))

(defun @gptel-switch-to ()
    "Switch to the existing GPTel chat buffer, or raise an error if none is found."
    (interactive)
    (require 'gptel)
    (let ((buf (get-buffer "*Copilot*")))
      (if buf
          (switch-to-buffer buf)
        (gptel "Copilot"))))

(defun @gptel-send-buffer ()
  "Send the entire current buffer content to the GPTel buffer."
  (interactive)
  (require 'gptel)
  (gptel-send-region (point-min) (point-max)))

(defun @gptel-send-region (start end)
  "Send the selected region between START and END to the current GPTel buffer."
  (interactive "r")
  (require 'gptel)
  (let ((text (buffer-substring-no-properties start end))
        (buf (get-buffer "*Copilot*")))
    (if buf
        (with-current-buffer buf
          (goto-char (point-max))
          (insert text)
          (gptel-send))
      (message "GPTel buffer doesn't exist. Use `C-c g c` to create one."))))

(global-set-key (kbd "C-c g r") #'@gptel-send-region) ;; Send selected region
(global-set-key (kbd "C-c g b") #'@gptel-send-buffer) ;; Send entire buffer
(global-set-key (kbd "C-c g t") #'@gptel-switch-to)

(use-package elysium)
(use-package magit-gptcommit) ;; doesn't support 'gptel on main branch yet...

;;(use-package aider
;;  :config
;;  (global-set-key (kbd "C-c a") 'aider-transient-menu))

(use-package copilot
  :hook (prog-mode . copilot-mode)
  :bind (("M-P" . copilot-panel-complete)
         :map copilot-completion-map
         ;; ("C-<tab>" . copilot-accept-completion)
         ("M-p" . copilot-accept-completion)
         ("M-]" . copilot-next-completion)
         ("M-[" . copilot-previous-completion)
         ("M-o" . copilot-clear-overlay))
  :config
  (add-to-list 'copilot-indentation-alist '(prog-mode 4))
  (add-to-list 'copilot-indentation-alist '(org-mode 2))
  (add-to-list 'copilot-indentation-alist '(text-mode 2))
  (add-to-list 'copilot-indentation-alist '(closure-mode 2))
  (add-to-list 'copilot-indentation-alist '(emacs-lisp-mode 2)))

;; (define-key copilot-completion-map (kbd "<tab>") 'copilot-accept-completion)
;; (define-key copilot-completion-map (kbd "TAB") 'copilot-accept-completion)
;; (define-key copilot-completion-map (kbd "C-TAB") 'copilot-accept-completion-by-word))
;; (define-key copilot-completion-map (kbd "C-<tab>") 'copilot-accept-completion-by-word))
;; (define-key copilot-completion-map (kbd "C-n") 'copilot-next-completion))
;; (define-key copilot-completion-map (kbd "C-p") 'copilot-previous-completion))

;;(use-package claude-code :ensure t
;;  :vc (:url "https://github.com/stevemolitor/claude-code.el" :rev :newest)
;;  :config (claude-code-mode)
;;  :bind-keymap ("C-c c" . claude-code-command-map))

(provide 'init-ai)
