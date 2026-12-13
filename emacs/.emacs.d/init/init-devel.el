;;; emacs config file -- Juan Pedro Bolívar Puente  -*- lexical-binding: t; -*-

(require 'compile)

(defun @fill-mode ()
  (interactive)
  (setq fill-column 80)
  (display-fill-column-indicator-mode))

;; Autocompletion
(use-package company
  :hook (after-init . global-company-mode)
  :config
  ;; Trigger completion immediately.
  (setq company-idle-delay 0)
  (setq company-show-numbers t))

(use-package lsp-mode
  :commands lsp
  :config
  (add-hook 'lsp-mode-hook #'lsp-enable-which-key-integration))

(use-package dap-mode
  :demand t
  :after lsp-mode
  :config
  (require 'dap-cpptools))

;;(add-hook 'c-mode-hook 'lsp)
;;(add-hook 'c++-mode-hook 'lsp)

;;(setq gc-cons-threshold (* 100 1024 1024)
;;      read-process-output-max (* 1024 1024)
;;      treemacs-space-between-root-nodes nil
;;      company-idle-delay 0.0
;;      company-minimum-prefix-length 1
;;      lsp-idle-delay 0.1)

;; Documentatio
(add-hook 'after-init-hook 'global-eldoc-mode)

;; Projects
(use-package projectile
  :demand t
  :bind (:map projectile-mode-map
              ("C-c p" . projectile-command-map))
  :config
  (add-to-list 'projectile-project-root-files ".travis.yml")
  (add-to-list 'projectile-project-root-files ".editorconfig")
  (add-to-list 'projectile-globally-ignored-directories "third-party")
  (add-to-list 'projectile-globally-ignored-directories "third_party")
  (add-to-list 'projectile-globally-ignored-directories "Third_Party")
  (setq projectile-indexing-method 'alien)
  (setq projectile-completion-system 'helm)
  (projectile-mode 1))

(use-package helm-projectile
  :demand t
  :after (helm projectile)
  :bind (:map projectile-mode-map
              ("C-c p s a" . helm-projectile-ag)
              ("C-c p s s" . helm-projectile-grep))
  :config
  (helm-projectile-on))

;;
;; GIT
;;

;; (add-hook 'magit-status-mode-hook 'magit-filenotify-mode)

;;
;; Yasnippet
;;

;; (require 'yasnippet)
;; (yas-global-mode 1)

;;
;; Python
;;

(use-package flycheck)

(add-hook 'python-mode-hook 'flycheck-mode)

;;
;; LaTeX
;;

(add-hook 'LaTeX-mode-hook 'auto-fill-mode)
(add-hook 'LaTeX-mode-hook 'flyspell-mode)
(add-hook 'LaTeX-mode-hook 'LaTeX-math-mode)
(add-hook 'LaTeX-mode-hook 'turn-on-reftex)
(add-hook 'LaTeX-mode-hook 'flycheck-mode)
(add-hook 'LaTeX-mode-hook 'TeX-PDF-mode)

(add-hook 'rst-mode-hook 'auto-fill-mode)
(add-hook 'rst-mode-hook 'flyspell-mode)

(setq reftex-plug-into-AUCTeX t)
(setq-default TeX-master nil)

(use-package tex
  :ensure auctex
  :config
  (add-to-list 'TeX-command-list
               '("Make" "make" TeX-run-compile nil t)))

;; Formatters
(use-package format-all)
(use-package clang-format)

(use-package reformatter
  :demand t
  :config
  (reformatter-define cmake-format
    :program "cmake-format"
    :args '("-")))

;;
;; C++
;;

;; ycmd
;; (company-ycmd-setup)
;; (flycheck-ycmd-setup)
;; (ycmd-eldoc-setup)
;; (set-variable 'ycmd-extra-conf-whitelist '("~/dev/*"))
;; (add-hook 'c-mode-hook 'ycmd-mode)
;; (add-hook 'c-mode-hook 'flycheck-mode)
;; (add-hook 'c-mode-hook 'ycmd-eldoc-setup)
;; (add-hook 'c++-mode-hook 'ycmd-mode)
;; (add-hook 'c++-mode-hook 'flycheck-mode)
;; (add-hook 'c++-mode-hook 'ycmd-eldoc-setup)

(add-to-list 'auto-mode-alist '("\\.mm\\'" . c++-mode))

(c-add-style "arximboldi"
             '("stroustrup"
               (indent-tabs-mode . nil)
               (c-basic-offset . 4)
               (c-offsets-alist . ((inline-open . 0)
                                   (brace-list-open . 0)
                                   (innamespace . 0)
                                   (inlambda . 0)
                                   (statement-case-open . +)))))

(add-hook 'c++-mode-hook
          (lambda ()
            (setq fill-column 80)
            (c-set-style "arximboldi")))

(add-to-list 'auto-mode-alist '("\\.tpp\\'" . c++-mode))
(add-to-list 'auto-mode-alist '("\\.ipp\\'" . c++-mode))

(add-hook 'c-mode-common-hook #'auto-fill-mode)

(defun @enable-cpp-headers ()
  (interactive)
  (add-to-list 'auto-mode-alist '("\\.h\\'" . c++-mode)))

(defun @disable-cpp-headers ()
  (interactive)
  (setq auto-mode-alist (remove '("\\.h\\'" . c++-mode) auto-mode-alist)))

;;
;; Compilation
;;

(setq compilation-window-height 12)

(defun @compile-here ()
  "Set the compilation directory to the current one"
  (interactive)
  (setq compile-command
        (concat "cd " (file-name-directory (buffer-file-name)) "; make")))

(defun @compile-this ()
  "Set the compile command to make this file if there is no makefile around"
  (interactive)
  (unless (or (file-exists-p "makefile")
              (file-exists-p "Makefile"))
    (set (make-local-variable 'compile-command)
         (concat "make -k "
                 (file-name-sans-extension (buffer-file-name))))))

(defun @compile-at (str)
  "Set the compile command to build a selected directory"
  (interactive "DCompilation directory: ")
  (setq gud-gdb-command-name
        (concat "cd " str "; gdb -i=mi"))
  (setq compile-command
        (concat "cd " str "; make")))

(defun @compile-leave ()
  (interactive)
  (setq compilation-finish-function nil))

(defun @compile-close ()
  (interactive)
  (setq compilation-finish-function
        (lambda (buf str)
          (if (string-match "exited abnormally" str)
              (message "Compilation errors, press C-x ` to visit")
            (run-at-time 0.5 nil 'delete-windows-on buf)
            (message "NO COMPILATION ERRORS :-)")))))

;;
;; Debug
;;

(setq gdb-many-windows nil)

(defun @gdb-file (fname)
  "Set the compile command to build a selected directory"
  (interactive "fExecutable: ")
  (gdb (concat "gdb -i=mi " fname)))

(defun @gdb-at (loc)
  "Set the compile command to build a selected directory"
  (interactive "DLocation: \n")
  (gdb (concat "gdb --cd=\"" loc "\" -i=mi")))

;; Force gdb-mi to not dedicate any windows
(defadvice gdb-display-buffer
    (after undedicate-gdb-display-buffer)
  (set-window-dedicated-p ad-return-value nil))
(ad-activate 'gdb-display-buffer)

(defadvice gdb-set-window-buffer
    (after undedicate-gdb-set-window-buffer
           (name &optional ignore-dedi window))
  (set-window-dedicated-p window nil))
(ad-activate 'gdb-set-window-buffer)

;;
;; Bazel
;;
(use-package bazel
  :mode (("\\BUILD\\'"   . bazel-build-mode)
         ("\\.bazel\\'" . bazel-build-mode)))

;;
;; QML
;;

(add-to-list 'auto-mode-alist '("\\.qml\\'" . js-mode))
(add-to-list 'auto-mode-alist '("\\.mjs\\'" . js-mode))

(font-lock-add-keywords
 'js-mode
 '(("\\<\\(readonly\\|signal\\|property\\)\\>[^:]" . font-lock-keyword-face)
   ("id:\\s-*?\\<\\([[:alpha:]_$]\\(?:\\s_\\|\\sw\\)*\\)\\>" . font-lock-variable-name-face)))

;; JS
(add-to-list 'auto-mode-alist '("\\.jsx\\'" . jsx-js-mode))
(add-to-list 'auto-mode-alist '("\\.tsx\\'" . tsx-ts-mode))


;;
;; Gtags
;;

(defun @-gtags-root-dir ()
  "Returns GTAGS root directory or nil if doesn't exist."
  (with-temp-buffer
    (if (zerop (call-process "global" nil t nil "-pr"))
        (buffer-substring (point-min) (1- (point-max)))
      nil)))

(defun @gtags-update ()
  "Make GTAGS incremental update"
  (interactive)
  (call-process "global" nil nil nil "-u"))

(defun @--gtags-update-hook ()
  (when (@-gtags-root-dir)
    (@gtags-update)))

;; Not needed, ggtags takes care of this now...
;;   (add-hook 'after-save-hook #'@--gtags-update-hook)

(defun @compile-gtags (str)
  "compile etags for the current project"
  (interactive "DSources directory: ")
  (compile (concat "cd " (expand-file-name str) "; gtags")))

;; (add-hook 'c-mode-common-hook
;;           (lambda ()
;;             (when (derived-mode-p 'c-mode 'c++-mode 'java-mode)
;;               (ggtags-mode 1))))

;;
;; Coffee
;;
(use-package coffee-mode
  :ensure nil                           ; in lisp/
  :mode (("\\.coffee\\'" . coffee-mode)
         ("\\.iced\\'" . coffee-mode)
         ("\\.litcoffee\\'" . litcoffee-mode)
         ("\\.coffee.md\\'" . litcoffee-mode)
         ("Cakefile\\'" . coffee-mode)))

;;
;; Update copyright
;;

;;(add-hook 'before-save-hook 'copyright-update)
;;(remove-hook 'before-save-hook 'copyright-update)

;; Python errors
(add-to-list 'compilation-error-regexp-alist '("^In file \\(.*?\\):\\([0-9]+\\)$" 1 2))

;; Ableton assertions
(add-to-list 'compilation-error-regexp-alist '("File \"\\(.*?\\)\", Line \\([0-9]+\\):$" 1 2))

;; Clang sanitizer errors
(add-to-list 'compilation-error-regexp-alist '("^    #[0-9]+ 0x[[:xdigit:]]+ in .* \\(.*?\\):\\([0-9]+\\):?\\([0-9]+\\)?$" 1 2 3))
(add-to-list 'compilation-error-regexp-alist '("^Assertion failed: .*, file \\(.*?\\), line \\([0-9]+\\)\.$" 1 2 3))

;; QML errors
(add-to-list 'compilation-error-regexp-alist '("^\\[\\(.*\\)\\] \\[\\(.*?\\)\\] file://\\(.*?\\):\\([0-9]+\\):\\([0-9]+\\) \\(.*\\)$" 3 4 5 2))
(add-to-list 'compilation-error-regexp-alist '("^file://\\(.*?\\):\\([0-9]+\\) \\(.*\\)$" 1 2))
(add-to-list 'compilation-error-regexp-alist '("^file://\\(.*?\\):\\([0-9]+\\):\\([0-9]+\\) \\(.*\\)$" 1 2 3))
(add-to-list 'compilation-error-regexp-alist '("^qt.qml.context: file://\\(.*?\\):\\([0-9]+\\):\\([0-9]+\\) \\(.*\\)$" 1 2))

;;
;; Web mode
;;
(use-package web-mode
  :mode ("\\.phtml\\'"
         "\\.tpl\\.php\\'"
         "\\.[agj]sp\\'"
         "\\.as[cp]x\\'"
         "\\.erb\\'"
         "\\.mustache\\'"
         "\\.djhtml\\'"
         "\\.html?\\'"))

(add-hook 'php-mode-hook
          (lambda ()
            (c-set-style "bsd")
            (setq c-basic-offset 4)
            (c-set-offset 'innamespace 0)
            (setq indent-tabs-mode nil)))

(use-package rainbow-delimiters
  :hook ((prog-mode c-mode-common) . rainbow-delimiters-mode))

;;
;; Clojure
;;

(use-package clojure-mode)
(use-package cider)

(defun @cider-connect ()
  (interactive)
  (cider-connect "localhost" "7888"))

(defun @cider-enable-figwheel-cljs ()
  (interactive)
  (cider-interactive-eval
   "(use 'figwheel-sidecar.repl-api) (cljs-repl)"
   nil
   nil))

;;(use-package parinfer
;;  :ensure t
;;  :config
;;  (parinfer-strategy-add 'instantly
;;    '(parinfer-smart-tab:dwim-right
;;      parinfer-smart-tab:dwim-left))
;;  :bind
;;  (:map parinfer-mode-map
;;        ("<tab>" . parinfer-smart-tab:dwim-right)
;;        ("S-<tab>" . parinfer-smart-tab:dwim-left)
;;        ("<backtab>" . parinfer-smart-tab:dwim-left)
;;        ("C-," . parinfer-toggle-mode)
;;        :map parinfer-region-mode-map
;;        ("<tab>" . parinfer-smart-tab:dwim-right)
;;        ("S-<tab>" . parinfer-smart-tab:dwim-left)
;;        ("<backtab>" . parinfer-smart-tab:dwim-left))
;;  :init
;;  (progn
;;    (setq parinfer-extensions
;;          '(defaults
;;             pretty-parens
;;             smart-tab
;;             smart-yank))))

;;
;; Octave
;;
(add-to-list 'auto-mode-alist '("\\.m$" . octave-mode))

;;
;; Go
;;
(use-package go-mode
  :mode "\\.go\\'")
(add-hook 'go-mode-hook 'flycheck-mode)
(add-hook 'go-mode-hook
          (lambda ()
            (add-hook 'before-save-hook 'gofmt-before-save)
            (setq tab-width 4)
            (setq indent-tabs-mode 0)))

;;
;; Gyp
;;
(use-package gyp
  :ensure nil                           ; in lisp/
  :mode (("\\.gyp\\'" . gyp-mode)
         ("\\.gypi\\'" . gyp-mode)
         ("/\\.gclient\\'" . gyp-mode)))

;;
;; Nix
;;
(use-package nix-mode
  :mode "\\.nix\\'")

;;
;; Other languages, set up by their own autoloads
;;
(use-package cmake-mode)
(use-package dockerfile-mode)
(use-package elm-mode)
(use-package geiser)
(use-package glsl-mode)
(use-package haskell-mode)
(use-package jade-mode)
(use-package kdl-mode)
(use-package nginx-mode)
(use-package nsis-mode)
(use-package rust-mode)
(use-package sass-mode)
(use-package scss-mode)
(use-package swift-mode)
(use-package typescript-mode)
(use-package yaml-mode)

;;
;; USDA
;;
;;(require 'usda-mode)
;;(add-to-list 'auto-mode-alist '("\\.usda\\'" . text-mode))

(defun @reformat-xml ()
  "Reformats xml to make it readable (respects current selection)."
  (interactive)
  (save-excursion
    (let ((beg (point-min))
          (end (point-max)))
      (if (and mark-active transient-mark-mode)
          (progn
            (setq beg (min (point) (mark)))
            (setq end (max (point) (mark))))
        (widen))
      (setq end (copy-marker end t))
      (goto-char beg)
      (while (re-search-forward ">\\s-*<" end t)
        (replace-match ">\n<" t t))
      (goto-char beg)
      (indent-region beg end nil))))

(use-package markdown-mode
  :config
  ;; markdown-preview / markdown-export: a readable page (light or dark, as
  ;; the system is), with the stylesheet inlined so exported files stand
  ;; alone.
  (setq markdown-xhtml-header-content
        (concat "<meta name=\"viewport\" content=\"width=device-width, initial-scale=1\">\n"
                "<style>\n"
                (with-temp-buffer
                  (insert-file-contents
                   (locate-file "markdown-preview.css" load-path))
                  (buffer-string))
                "</style>")))

;; for editing markdown code blocks in their own mode (C-c ')
(use-package edit-indirect)

(provide 'init-devel)
