;;; cfg-op-json.el --- configfuration for json  -*- lexical-binding: t -*-
;;; Commentary:
;;
;; Everything related to handling the json format.
;;
;;; Code:

(use-package json-mode
  :ensure t
  :config
  (dolist (entry
           '(("\\.jsonc\\'" . jsonc-mode)
             ))
    (add-to-list 'auto-mode-alist entry))

  (add-hook 'jsonc-mode-hook
            (lambda () (flycheck-mode -1)))

  (add-hook 'json-ts-mode-hook
            (lambda () (flycheck-mode -1)))

  ;; load general.el and keybindings:
  (require 'cfg-gen-op-json-mode))

(use-package json-navigator
  :ensure t
  :after hierarchy
  :config
  ;; TODO: update config
  )

(provide 'cfg-op-json)
;;; cfg-op-json.el ends here
