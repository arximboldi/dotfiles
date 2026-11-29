;;; emacs config file -- Juan Pedro Bolívar Puente  -*- lexical-binding: t; -*-

(setq user-mail-address "juanpe@sinusoid.es"
      user-full-name "Juan Pedro Bolivar Puente")

(global-unset-key (kbd "C-x m"))

(defun my/notmuch-search-tagger (doc tags)
  "A command that applies TAGS to the threads at point, then moves on."
  (lambda (&optional beg end)
    (:documentation doc)
    (interactive (notmuch-search-interactive-region))
    (notmuch-search-tag tags beg end)
    (notmuch-search-next-thread)))

(use-package notmuch
  :bind (("C-x m s" . notmuch-search)
         ("C-x m n" . notmuch-mua-new-mail)
         :map notmuch-show-mode-map
         ("C-." . browse-url-at-point))
  :config
  (define-key notmuch-search-mode-map "S"
    (my/notmuch-search-tagger "Mark thread as spam" '("+spam" "-inbox")))
  (define-key notmuch-search-mode-map "H"
    (my/notmuch-search-tagger "Mark thread as not spam" '("-spam" "+inbox")))
  (define-key notmuch-search-mode-map "f"
    (my/notmuch-search-tagger "Mark thread as important" '("+flagged")))
  (define-key notmuch-search-mode-map "v"
    (my/notmuch-search-tagger "Mark thread as read" '("-unread")))
  (define-key notmuch-search-mode-map "d"
    (my/notmuch-search-tagger "Mark thread for deletion" '("+deleted")))
  (define-key notmuch-message-mode-map
    (kbd "C-c i") 'gnus-alias-use-identity))

(use-package helm-notmuch
  :bind ("C-c s" . helm-notmuch))


(defun @getmail ()
  (interactive)
  (start-process "getmail" "*getmail*" "getmail"))

(defun @email ()
  (interactive)
  (require 'notmuch)                    ; not autoloaded
  (notmuch-search-by-tag "inbox"))

(global-set-key (kbd "C-x m m") '@email)
(global-set-key (kbd "C-x m g") '@getmail)

(setq notmuch-saved-searches
   '((:name "inbox" :query "tag:inbox and not tag:lists" :key "i" :sort-order newest-first)
     (:name "lists" :query "tag:inbox and tag:lists" :key "l" :sort-order newest-first)
     (:name "gnu" :query "tag:inbox and tag:gnu" :key "g" :sort-order newest-first)
     (:name "riseup" :query "tag:inbox and tag:riseup" :key "r" :sort-order newest-first)
     (:name "gmail" :query "tag:inbox and tag:gmail" :key "G" :sort-order newest-first)
     (:name "bronze" :query "tag:inbox and tag:bronze" :key "b" :sort-order newest-first)
     (:name "unread" :query "tag:unread" :key "u" :sort-order newest-first)
     (:name "flagged" :query "tag:flagged" :key "f" :sort-order newest-first)
     (:name "sent" :query "tag:sent" :key "t" :sort-order newest-first)
     (:name "drafts" :query "tag:draft" :key "d")
     ;; spam is in search.exclude_tags, so only queries that name it show it
     (:name "spam" :query "tag:spam date:30d.." :key "s" :sort-order newest-first)
     (:name "all mail" :query "*" :key "a" :sort-order newest-first)))

;;
;; Multiple identitites
;;

;; Each entry is:
;;
;;  - name
;;  - inherited name
;;  - Name <emi@a.il>
;;  - 'Organization' header
;;  - Extra headers
;;  - Body
;;  - Signature

(setq gnus-alias-identity-alist
      `(;; ("gmail" nil
        ;;  "Juan Pedro Bolívar Puente <magnicida@gmail.com>" nil
        ;;  (("Fcc" . "gmail/Sent"))
        ;;  nil nil)
        ("bronze" nil
         "Juan Pedro Bolívar Puente <juanpe@bronze.ai>"
         nil (("Fcc" . "bronze/Sent"))
         nil nil)
        ("gnu" nil
         "Juan Pedro Bolívar Puente <raskolnikov@gnu.org>" nil
         (("Fcc" . "gnu/Sent"))
         nil nil)
        ("riseup" nil
         "Juan Pedro Bolívar Puente <juanpe@riseup.net>"
         nil (("Fcc" . "riseup/Sent"))
         nil nil)
        ("sinusoides" nil
         "Juan Pedro Bolívar Puente <juanpe@sinusoid.es>"
         nil (("Fcc" . "runbox/Sent"))
         nil nil)
        ("sinusoidal" nil
         "Juan Pedro Bolívar Puente <juanpe@sinusoid.al>"
         nil (("Fcc" . "runbox/Sent"))
         nil nil)))

(setq notmuch-identities gnus-alias-identity-alist)

(setq gnus-alias-default-identity "bronze")

(setq gnus-alias-identity-rules
      '(;("gmail" ("any" "magnicida@gmail.com" both) "gmail")
        ("bronze"     ("any" "@bronze.ai" both) "bronze")
        ("riseup"     ("any" "@riseup.net" both) "riseup")
        ("sinusoides" ("any" "@sinusoid.es" both) "sinusoides")
        ("sinusoidal" ("any" "@sinusoid.al" both) "sinusoidal")
        ;;("gnu"        ("any" "@gnu.org" both) "gnu")
        ;;("es.gnu"     ("any" "@es.gnu.org" both) "gnu")
        ))

(use-package gnus-alias
  :commands (gnus-alias-determine-identity gnus-alias-use-identity))

(add-hook 'message-setup-hook 'gnus-alias-determine-identity)
(add-hook 'message-setup-hook 'mml-secure-sign-pgpmime)

(setq notmuch-crypto-process-mime t)
(setq notmuch-poll-script "~/usr/bin/getmail")
(setq notmuch-show-logo nil)
(setq notmuch-search-oldest-first nil)

(setq sendmail-program "/run/current-system/sw/bin/msmtp"
      mail-specify-envelope-from t
      mail-envelope-from 'header
      message-sendmail-envelope-from 'header)

(setq send-mail-function 'sendmail-send-it)

;;
;; News reading
;;

(setq gnus-select-method '(nntp "news.eternal-september.org"))
;;(setq gnus-select-method '(nntp "news.qwest.net"))
;;(setq gnus-select-method '(nntp "usenet.ptd.net"))
(setq gnus-secondary-select-methods
      '((nntp "news.gnus.org")
        (nntp "news.gmane.org")
        (nnfolder "archive"
                  (nnfolder-directory   "~/mail/archive")
                  (nnfolder-active-file "~/mail/archive/active")
                  (nnfolder-get-new-mail nil)
                  (nnfolder-inhibit-expiry t))))

(setq gnus-always-read-dribble-file t)

(setq message-directory "~/mail/")
(setq message-auto-save-directory "~/mail/drafts")
(setq gnus-directory "~/news/")
(setq mail-source-directory "~/mail/")
(setq nnfolder-directory "~/mail/archive")

(setq gnus-article-sort-functions
      '((not gnus-article-sort-by-date)
        (not gnus-article-sort-by-number)))

(provide 'init-mail)
