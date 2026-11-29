;;; emacs config file -- Juan Pedro Bolívar Puente  -*- lexical-binding: t; -*-

;; Collect garbage less often while the config loads.
(setq gc-cons-threshold most-positive-fixnum)
(add-hook 'emacs-startup-hook
          (lambda () (setq gc-cons-threshold (* 16 1024 1024))))

;; The Emacs built by ~/dotfiles/nix/os comes with every package declared
;; with `use-package' and marks itself by shipping `nix-emacs-packages'.
;; There package.el must not install anything, nor activate what it once
;; installed in ~/.emacs.d/elpa, which would shadow the Nix packages.
;; Everywhere else package.el installs them, see `init.el'.
(defconst my/nix-packages-p (and (locate-library "nix-emacs-packages") t)
  "Non-nil when Nix provides the packages of this config.")

(when my/nix-packages-p
  (setq package-user-dir (locate-user-emacs-file "elpa-nix")))
