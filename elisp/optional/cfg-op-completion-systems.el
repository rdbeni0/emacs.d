;;; cfg-op-completion-systems.el --- configfuration for completion styles and engines -*- lexical-binding: t -*-
;;; Commentary:
;;
;; https://www.chiply.dev/post-vompeccc
;;
;;; Code:

(declare-function which-key--hide-popup-ignore-command "which-key")
(declare-function which-key--show-keymap "which-key")

;; https://github.com/minad/vertico
(use-package vertico
  :ensure t
  :demand t
  :bind (("C-x M-r" . vertico-repeat)
         :map vertico-map
         ;; M- keys for changing view:
         ("M-v" . vertico-multiform-vertical)
         ("M-g" . vertico-multiform-grid)
         ("M-f" . vertico-multiform-flat)
         ("M-r" . vertico-multiform-reverse)
         ("M-u" . vertico-multiform-unobtrusive))
  :defines
  (vertico-map)
  :functions
  (vertico-repeat-save
   vertico-mode
   vertico-mouse-mode
   vertico-multiform-mode)
  :custom
  ;; number of candidates and also size of minibuffer
  (vertico-count 20)
  (vertico-multiform-categories
   '((consult-grep buffer)))
  (vertico-multiform-commands
   '((tmm-menubar flat)
     (tmm-shortcut flat)))
  :config
  (add-hook 'minibuffer-setup-hook #'vertico-repeat-save)
  (vertico-mode 1)
  (vertico-mouse-mode 1)
  (vertico-multiform-mode 1))

;; https://github.com/minad/vertico
(use-package vertico-directory
  :after vertico
  :ensure nil
  ;; More convenient directory navigation commands
  :bind (:map vertico-map
	          ;; left/right arrows for changing directory:
              ("<right>"   . vertico-directory-enter)
              ("<left>"    . vertico-directory-delete-word)
              ("M-<left>"  . vertico-directory-delete-char))
  ;; Tidy shadowed file names
  :hook (rfn-eshadow-update-overlay . vertico-directory-tidy))

;; https://github.com/oantolin/orderless
(use-package orderless
  :ensure t
  :after vertico
  :defines
  (orderless-style-dispatchers)
  :custom
  (orderless-matching-styles '(orderless-regexp
                               orderless-initialism
                               orderless-prefixes))
  ;; Use built-in "partial-completion" style for file inputs such as
  ;; "/e/ni/co.nix" -> "/etc/nixos/configuration.nix".
  ;; "basic" is needed for TRAMP hostname completion.
  (completion-category-defaults nil)
  (completion-category-overrides
   '((file (styles basic partial-completion))))
  (completion-styles '(orderless basic))
  (completion-pcm-leading-wildcard t)
  :config
  ;; Orderless >= 1.7 supports function-based component separators.
  ;; Older versions only support regexp strings.
  (setq orderless-component-separator
        (if (fboundp 'orderless-escapable-split)
            #'orderless-escapable-split
          " +")))

;; https://github.com/minad/marginalia
(use-package marginalia
  :ensure t
  :after vertico
  ;; :demand t
  :functions
  (marginalia-mode)
  :config (marginalia-mode 1))

;; https://github.com/minad/consult
(use-package consult
  :ensure t
  :bind (;; Remaps - emacs native:
         ([remap Info-search]                     . consult-info)
         ([remap bookmark-jump]                   . consult-bookmark)
         ([remap goto-line]                       . consult-goto-line)
         ([remap imenu]                           . consult-imenu)
         ([remap locate]                          . consult-locate)
         ([remap man]                             . consult-man)
         ([remap org-goto]                        . consult-org-heading)
         ([remap project-switch-to-buffer]        . consult-project-buffer)
         ([remap recentf-open-files]              . consult-recent-file)
         ;; ([remap cfg/recentf-jump-open]           . consult-recent-file) ;; good, but little too slow
         ([remap repeat-complex-command]          . consult-complex-command)
         ([remap switch-to-buffer-other-frame]    . consult-buffer-other-frame)
         ([remap switch-to-buffer-other-window]   . consult-buffer-other-window)
         ([remap switch-to-buffer]                . consult-buffer)
         ([remap rgrep]                           . cfg/consult-grep-with-dir)
         ([remap consult-grep]                    . cfg/consult-grep-with-dir)
         ([remap consult-ripgrep]                 . cfg/consult-ripgrep-with-dir)
         ([remap vc-git-grep]                     . consult-git-grep)
         ([remap find-dired]                      . consult-find)
         ([remap yank-pop]                        . consult-yank-pop)
         ([remap kmacro-view-macro-repeat]        . consult-kmacro)
         ;; ([remap xref-show-xrefs-function]        . consult-xref)
         ;; ([remap xref-show-definitions-function]  . consult-xref)
         ;; ([remap xref-find-references]            . consult-xref)
         ;; ([remap xref-find-definitions]           . consult-xref)
         ([remap flymake-show-diagnostic]         . consult-flymake)
         ([remap flymake-show-buffer-diagnostics] . consult-flymake)
         ([remap flymake-show-diagnostics-buffer] . consult-flymake)
         ([remap load-theme]                      . consult-theme)
         ([remap isearch-forward]                 . consult-line)
         ([remap project-switch-to-buffer]        . consult-project-buffer)
	     ;; Remaps - emacs plugins:
         ([remap evil-paste-pop]                  . consult-yank-pop)
	     )
  :functions
  (cfg/-adv-consult-grep-always-choose-dir
   cfg/orderless-fix-consult-tofu
   consult-customize
   consult-ripgrep
   consult-grep
   consult--grep-exclude-args)
  :defines
  (consult-buffer
   consult-buffer-sources
   consult-grep-args
   consult-ripgrep
   consult-grep
   consult-recent-file)
  :custom
  ;; Use Consult to select xref locations with preview
  (xref-show-xrefs-function #'consult-xref)
  (xref-show-definitions-function #'consult-xref)
  :config

  (defun cfg/consult-grep-with-dir ()
    "Call `consult-grep' always with directory selection (with C-u)."
    (interactive)
    (let ((current-prefix-arg '(4)))
      (call-interactively #'consult-grep)))

  (defun cfg/consult-ripgrep-with-dir ()
    "Call `consult-ripgrep' always with directory selection (with C-u)."
    (interactive)
    (let ((current-prefix-arg '(4)))
      (call-interactively #'consult-ripgrep)))

  ;; consult git-grep with
  ;; -F will remove regexp filtering for the grep
  ;; -R, --dereference-recursive :
  ;; ^ Read all files under each directory, recursively. Follow all symbolic links (and dirs),
  ;; unlike -r (-r will not follow dirs)
  (add-to-list 'consult-grep-args "-F -R" 'append)

  ;; alternative, but also working:
  ;; (setq consult-grep-args
  ;; 	  '("grep" (consult--grep-exclude-args)
  ;; 	    "--null --line-buffered --color=never --ignore-case --line-number -I -F -R ."))

  ;; remove automatic previev of selected entry:
  (consult-customize
   consult-ripgrep consult-grep
   consult-buffer consult-recent-file
   :preview-key "M-.")

  ;; fix hidden characters:
  (defun cfg/orderless-fix-consult-tofu (pattern _index _total)
    "Ignore the last character which is hidden and used only internally."
    (when (string-suffix-p "$" pattern)
      `(orderless-regexp . ,(concat (substring pattern 0 -1)
                                    "[\x200000-\x300000]*$"))))

  (dolist (command '(consult-buffer consult-line))
    (advice-add command :around
                (lambda (orig &rest args)
                  (let ((orderless-style-dispatchers (cons #'cfg/orderless-fix-consult-tofu
                                                           orderless-style-dispatchers)))
                    (apply orig args)))))

  ;; Disable consult-buffer project-related capabilities as they are very slow in TRAMP.
  (setq consult-buffer-sources
        (delq 'consult--source-project-buffer
              (delq 'consult--source-project-file consult-buffer-sources)))

  ;; ;; Hidden buffers – change the narrow key to ?h
  ;; (consult-customize consult-buffer
  ;;                    :narrow-key ?h    ; <- this changes the key for all sources at once (if you want globally)
  ;;                    ;; or more precisely – only for the hidden source:
  ;;                    ;; consult-source-hidden-buffer (narrow . ?h)
  ;;                    )

  (consult-customize consult-buffer
                     ;; ?h instead of the default space for hidden buffers
                     :narrow '(?b "Buffers"
                                  ?h "Hidden"
                                  ?* "Modified"
                                  ;; ... the rest is default
                                  )))

;; https://github.com/oantolin/embark
(use-package embark
  :ensure t
  :bind (("C-h B"     . embark-bindings)
	     ([remap ffap]                     . embark-act)
	     ("C-<next>"  . scroll-other-window)       ; Ctrl-page down key
	     ("C-<prior>" . scroll-other-window-down)  ; Ctrl-page up key
	     :map vertico-map
	     ("<tab>"     . embark-act)
	     ("C-<tab>"   . embark-export)
	     ;; keys for scrolling mixed indicator buffer:
	     ("C-d"       . scroll-other-window)       ; vim-style
	     ("C-u"       . scroll-other-window-down)  ; vim style
	     ("<next>"    . scroll-other-window)       ; page down key
	     ("<prior>"   . scroll-other-window-down)  ; page up key
	     ("C-<next>"  . scroll-other-window)       ; Ctrl-page down key
	     ("C-<prior>" . scroll-other-window-down)  ; Ctrl-page up key
	     ("M-<down>"  . scroll-other-window)       ; Alt-down arrow
	     ("M-<up>"    . scroll-other-window-down)  ; Alt-up arrow
	     ("C-<down>"  . scroll-other-window)       ; Ctrl-down arrow
	     ("C-<up>"    . scroll-other-window-down)  ; Ctrl-up arrow
	     )
  :functions
  (embark-prefix-help-command
   embark--truncate-target
   )
  :custom
  (resize-mini-windows t)
  ;; Configure indicator:
  ;; use as mixed-indicator as default:
  (embark-mixed-indicator-delay 2)
  (embark-indicators
   '(embark-mixed-indicator
     ;; embark-which-key-indicator ;; put it somewhere in the "embark-indicators" if you want use it
     embark--vertico-indicator
     embark-highlight-indicator
     embark-isearch-highlight-indicator))
  :init
  ;; Optionally replace the key help with a completing-read interface
  (setq prefix-help-command #'embark-prefix-help-command)
  :config
  ;; Hide the mode line of the Embark live/completions buffers
  (add-to-list 'display-buffer-alist
               '("\\`\\*Embark Collect \\(Live\\|Completions\\)\\*"
                 nil
                 (window-parameters (mode-line-format . none))))

  ;; (setq embark-prompter 'embark-completing-read-prompter)

  ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
  ;; Optionally - use which-key as indicator:

  (defun embark-which-key-indicator ()
    "An embark indicator that displays keymaps using which-key.
The which-key help message will show the type and value of the
current target followed by an ellipsis if there are further
targets."
    (lambda (&optional keymap targets prefix)
      (if (null keymap)
          (which-key--hide-popup-ignore-command)
	    (which-key--show-keymap
	     (if (eq (plist-get (car targets) :type) 'embark-become)
             "Become"
           (format "Act on %s '%s'%s"
                   (plist-get (car targets) :type)
                   (embark--truncate-target (plist-get (car targets) :target))
                   (if (cdr targets) "…" "")))
	     (if prefix
             (pcase (lookup-key keymap prefix 'accept-default)
               ((and (pred keymapp) km) km)
               (_ (key-binding prefix 'accept-default)))
           keymap)
	     nil nil t (lambda (binding)
                     (not (string-suffix-p "-argument" (cdr binding)))))))))

;; Consult users will also want the embark-consult package.
;; https://github.com/oantolin/embark
(use-package embark-consult
  :ensure t
  ;; :after embark
  :hook
  (embark-collect-mode . consult-preview-at-point-mode)
  :config
  ;; load general.el and keybindings:
  (require 'cfg-gen-op-embark))

(provide 'cfg-op-completion-systems)
;;; cfg-op-completion-systems.el ends here
