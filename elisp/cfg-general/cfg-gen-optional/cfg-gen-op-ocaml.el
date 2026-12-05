;;; cfg-gen-op-ocaml-mode.el --- general.el for ocaml-mode -*- lexical-binding: t -*-
;;; Commentary:
;;
;;; Code:

(use-package general
  :functions
  (general-define-key))

(general-define-key
  :states '(normal visual emacs)
  :keymaps '(tuareg-mode-map)
  :major-modes '(tuareg-mode)
  :prefix ","
  "="  '(:ignore t :which-key "format")
  "=n" '(ocaml-format-buffer :which-key "ocaml-format-buffer"))

(provide 'cfg-gen-op-ocaml-mode)
;;; cfg-gen-op-ocaml-mode.el ends here
