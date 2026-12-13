;;; emacs config file -- Juan Pedro Bolívar Puente  -*- lexical-binding: t; -*-

;;
;; Naming
;;
;; Everything this config defines is prefixed with `@', which keeps it
;; apart from Emacs and the packages, and lists all of it on `apropos'
;; for "@".  `M-x @' still lists only the commands, since M-x shows
;; nothing else.
;;
;;   @foo    commands, functions, macros and variables meant to be used
;;           from elsewhere: M-x, keys, snippets, other init files
;;   @--foo  internals of one feature, of any kind: helpers, advice,
;;           hook functions, used only next to their definition
;;
;; Files vendored in lisp/ keep their own names.
;;

(setq byte-compile-warnings nil)

(set-face-attribute 'default nil
                    :family "Iosevka Nerd Font"
                    :height (if (eq system-type 'darwin)
                                150 110)
                    :weight 'normal)

;; start as server if it's not already running
(require 'server)
(unless (or noninteractive (server-running-p))
  (server-start))

(remove-hook 'kill-buffer-query-functions
	     'server-kill-buffer-query-function)

(defun @author-name  () "Juan Pedro Bolívar Puente")
(defun @author-email () "raskolnikov@es.gnu.org")

(add-to-list 'load-path (locate-user-emacs-file "init"))
(add-to-list 'load-path (locate-user-emacs-file "lisp"))
(add-to-list 'load-path (expand-file-name "~/.guix-profile/share/emacs/site-lisp"))

(require 'guix-autoloads nil t)

;;
;; Packages
;;
;; Every package is declared with `use-package' next to its config.  On
;; machines where Nix provides them (`@nix-packages-p', set in
;; early-init.el) nothing gets installed; elsewhere package.el installs
;; whatever is missing on startup.
;;
;; Packages are deferred by default: they load through their autoloads,
;; or through :bind, :hook, :mode and :commands.  Use :demand for the few
;; that must load on startup.
;;

(require 'package)
(add-to-list 'package-archives
             '("melpa" . "https://melpa.org/packages/") t)

;; For packages on both, prefer the releases on GNU and NonGNU ELPA over
;; MELPA's snapshots of whatever is on master.
(setq package-archive-priorities
      '(("gnu" . 10) ("nongnu" . 5) ("melpa" . 0)))

(defvar @nix-packages-p nil)            ; when early-init.el is not linked yet

(require 'use-package)
(setq use-package-always-ensure (not @nix-packages-p)
      use-package-always-defer t)

;; The packages to keep are the ones declared with use-package: collect
;; them, and keep package.el from recording what it installs in custom.el.
(defvar @packages nil
  "Packages that `use-package' declared, to keep on `@update-packages'.")

(defun @--use-package-ensure (name args state &optional no-refresh)
  (dolist (ensure args)
    (let ((package (cond ((eq ensure t) name)
                         ((consp ensure) (car ensure))
                         (t ensure))))
      (when package
        (add-to-list '@packages package))))
  (use-package-ensure-elpa name args state no-refresh))

(setq use-package-ensure-function #'@--use-package-ensure)

(advice-add 'package--save-selected-packages :override
            (lambda (&optional value)
              (when value (setq package-selected-packages value))))

(defun @update-packages ()
  "Upgrade all packages, then remove those no use-package declares."
  (interactive)
  (when @nix-packages-p
    (user-error "Nix provides the packages: update the flake in ~/dotfiles/nix/os"))
  (package-refresh-contents)
  (package-upgrade-all)
  (setq package-selected-packages @packages)
  (package-autoremove))

(setq custom-file (locate-user-emacs-file "custom.el"))
(load custom-file 'noerror)

;; Load the theme here rather than through `custom-enabled-themes', which
;; asks for confirmation whenever an update changes the theme file.
(use-package dracula-theme
  :init (load-theme 'dracula t))

(when (eq system-type 'darwin)
  (require 'init-macos))
(require 'init-generic)
(require 'init-mail)
(require 'init-devel)
(require 'init-keys)
(require 'init-ai)

(set-cursor-color "yellow")

;; (desktop-save-mode 1)
;; (add-hook 'find-file-hook 'desktop-auto-save-set-timer)
;; (add-hook 'after-save-hook 'desktop-auto-save-set-timer)
