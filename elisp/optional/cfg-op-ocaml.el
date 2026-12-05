;;; cfg-op-ocaml.el --- configfuration for ocaml -*- lexical-binding: t -*-
;;; Commentary:
;;
;;; Code:

;; https://github.com/ocaml/tuareg
(use-package tuareg
  :ensure t
  :config

  ;; load general.el and keybindings:
  (require 'cfg-gen-op-ocaml-mode))

(provide 'cfg-op-ocaml)
;;; cfg-op-ocaml.el ends here
