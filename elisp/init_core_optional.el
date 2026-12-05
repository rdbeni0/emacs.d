;;; init_core_optional.el --- Emacs configuration -*- lexical-binding: t -*-
(load (expand-file-name "elisp/init_core.el" user-emacs-directory))

;; Optional core packages:
(use-package cfg-op-core-eglot)
(use-package cfg-op-core-dark-theme)
(use-package cfg-op-core-mode-line)
(use-package cfg-op-core-completion-systems)
(use-package cfg-op-core-treemacs)
