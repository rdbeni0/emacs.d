;;; init_core.el --- Emacs configuration -*- lexical-binding: t -*-
;;; Commentary:
;;
;;; Code:

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> NATIVE COMPILATION AND PERFORMANCE OPTIONS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Setup for native compilation (Emacs ver >= 28.5)
;; And also for performance tweaks and options.
;; https://www.gnu.org/software/emacs/manual/html_node/elisp/Native-Compilation.html
;; https://news.ycombinator.com/item?id=24117853
(use-package comp
  :init
  (defvar native-comp-speed)
  (defvar native-comp-jit-compilation)
  (defvar native-comp-async-query-on-exit)
  (defvar native-comp-async-report-warnings-errors)

  ;; https://www.gnu.org/software/emacs/manual/html_node/elisp/Native_002dCompilation-Variables.html
  (setq

   ;; Optimization level for native compilation, a number between -1 and 3.
   ;; -1 functions are kept in bytecode form and no native compilation is performed.
   ;;  0 native compilation is performed with no optimizations.
   ;;  1 light optimizations.
   ;;  2 max optimization level fully adherent to the language semantic.
   ;;  3 max optimization level, to be used only when necessary.
   ;;    Warning: with 3, the compiler is free to perform dangerous optimizations.
   native-comp-speed 2

   ;; If non-nil, compile loaded .elc files asynchronously.
   ;; After compilation, each function definition is updated to use the
   ;; natively-compiled one.
   native-comp-jit-compilation t ; should be t, default is t

   ;; Whether to query the user about killing async compilations when exiting.
   ;; If this is non-nil, Emacs will ask for confirmation to exit and kill the
   ;; asynchronous native compilations if any are running.  If nil, when you
   ;; exit Emacs, it will silently kill those asynchronous compilations even
   ;; if ‘confirm-kill-processes’ is non-nil.
   native-comp-async-query-on-exit t ; no risky, default is nil

   ;; aggressive performance experiment:
   ;; default is 0, but this value could be risky (the best option is default value)
   ;; (setq native-comp-async-jobs-number 4) ; very risky, but possibility of better performance during startup

   ;; no warnings when compilation is ongoing:
   native-comp-async-report-warnings-errors nil

   ;; kill unnecessary compilation buffer:
   ;; please check cfg- file with tempbuf configuration or try to experiment with (kill-buffer ) ...

   ;; Manipulations with smooth font rendering:
   ;; https://old.reddit.com/r/emacs/comments/14c4l8j/way_to_make_emacs_feel_smoother/
   jit-lock-stealth-time 1.25
   ;; Seconds between font locking:
   jit-lock-stealth-nice 0.5
   jit-lock-chunk-size 4096
   jit-lock-defer-time 0

   ;; Overall performance options.
   ;; see Doom Emacs for inspiration:
   ;; https://github.com/hlissner/doom-emacs/blob/develop/early-init.el
   ;; Other examples:
   ;; https://news.ycombinator.com/item?id=39190110
   ;; https://www.old.reddit.com/r/emacs/comments/r7qah6/emacs_is_bloat_and_memory_intensive/

   ;; Set garbage collection threshold to 8GB:
   gc-cons-threshold #x200000000
   ;;(setq gc-cons-threshold most-positive-fixnum)

   read-process-output-max (* 2048 2048))
  :config
  ;; https://www.gnu.org/software/emacs/manual/html_node/elisp/Native_002dCompilation-Functions.html
  ;; Additional defuns for compilation management.
  ;; All below defuns can be executed manually via M-x or via CLI scripts:

  (defun cfg/eln-compile-elisp ()
    "Compile ALL files inside \"~/.emacs.d/elisp\" (and subfolders) into eln.
WARNING! Sometimes could cause errors and hang emacs."
    (interactive)
    (native-compile-async
     (expand-file-name "elisp/" user-emacs-directory) 2 t))

  (defun cfg/eln-compile-site-elisp ()
    "Compile all files inside \"~/.emacs.d/site-elisp\" into eln."
    (interactive)
    (native-compile-async
     (expand-file-name "elisp/site-elisp/" user-emacs-directory) 2 t)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> CONFIGURATION FOR PACKAGES AND REPOSITORIES
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; Basic setup for use-package and additional repositories.
;; https://jwiegley.github.io/use-package/
;;

(add-to-list 'load-path (expand-file-name "elisp" user-emacs-directory))
;; files/packages from "optional" namespace should be loaded manually, via (require '):
(add-to-list 'load-path (expand-file-name "elisp/optional" user-emacs-directory))
(add-to-list 'load-path (expand-file-name "elisp/abbrevs-tempo" user-emacs-directory))
(add-to-list 'load-path (expand-file-name "elisp/site-elisp" user-emacs-directory))
(add-to-list 'load-path (expand-file-name "data/local" user-emacs-directory))

(add-to-list 'load-path (expand-file-name "elisp/cfg-general" user-emacs-directory))
(add-to-list 'load-path (expand-file-name "elisp/cfg-general/cfg-gen-optional" user-emacs-directory))

;; TODO: add also subdirs
;;
;; found here: https://stackoverflow.com/questions/56799992/how-can-i-register-a-recursive-load-path
;; This piece of code doesn't work:
;; (let ((default-directory (expand-file-name "site-elisp/" user-emacs-directory))) (normal-top-level-add-subdirs-to-load-path))

;; https://www.old.reddit.com/r/emacs/comments/1rdstn/set_packageenableatstartup_to_nil_for_slightly/
(require 'package)
(setq package-enable-at-startup nil)
(require 'use-package)

;; The following lines tell emacs where on the internet to look up for new packages (elisp repositories):
;; WARNING! The same settings could be used separately for epm (.epm.el) package - so please also look at .epm.el file
;; WARNING! Do not use marmalade - is an obsolete repository : https://marmalade-repo.org/#download

(setq package-archives
      '(("gnu"    . "https://elpa.gnu.org/packages/")
        ("nongnu" . "https://elpa.nongnu.org/nongnu/")
        ("melpa"  . "https://melpa.org/packages/")))

(defun cfg/load-all-el-in-directory (dir)
  "Load all elisp libraries in DIR that are not already loaded."
  (interactive "D")
  (let* ((loaded
          (seq-map #'file-name-sans-extension
                   (seq-filter #'car load-history)))
         (files
          (directory-files dir t ".+\\.elc?$")))
    (seq-do
     (lambda (file)
       (let ((lib (file-name-sans-extension file)))
         (unless (member lib loaded)
           (load lib nil t))))
     files)))

(defun cfg/load-all-el-in-directory-alt (dir)
  "`load' all elisp libraries in directory DIR - alternative version."
  (let ((load-it (lambda (f)
		           (load-file (concat (file-name-as-directory dir) f)))))
    (mapc load-it (directory-files dir nil "\\.el$"))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> DECLARATIVE LIST OF CORE PACKAGES
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Additional core packages: packages which are required for core config.
;; Just make sure that all pkgs in the list are installed and nothing more.
;; For additional config - `use-package' should be used.
(dolist (core-packages
	     '(
	       which-key
	       evil
	       annalist ;; required for "evil-collection"
	       evil-collection
	       evil-org
	       ;; general  – replaced by in-house implementation in site-elisp/general.el
	       wgrep
	       ))
  (unless (package-installed-p core-packages) (package-install core-packages)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> AUTO-MODE-ALIST
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; https://www.gnu.org/software/emacs/manual/html_node/elisp/Auto-Major-Mode.html
;; https://www.emacswiki.org/emacs/AutoModeAlist
(dolist (entry
         '(("\\.*_conf_file\\'" . conf-mode)
           ("\\.npmrc\\'" . conf-mode)
           ("\\.bash_aliases\\'" . conf-mode)
           ("\\.muttrc\\'" . conf-mode)
           ("fish_variables\\'" . conf-mode)
           ("\\pkgs_arch.txt\\'" . conf-mode)
           ("\\.tmux.conf_x11\\'" . conf-mode)
           ("\\.jsonc\\'" . jsonc-mode)
           ("\\.Xresources\\'" . conf-xdefaults-mode)
           ("Makefile.*\\'" . makefile-gmake-mode)
           ("\\abbrev_defs\\'" . emacs-lisp-mode)
           ("\\.gcs\\'" . text-mode)
           ("\\.zsh\\'" . sh-mode)
           ("\\.bashrc\\'" . sh-mode)
           ("\\.bash_profile\\'" . sh-mode)
           ("zlogin\\'" . sh-mode)
           ("zshenv\\'" . sh-mode)
           ("zshrc\\'" . sh-mode)))
  (add-to-list 'auto-mode-alist entry))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> LOCAL ENVIRONMENT VARIABLES
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(setenv "LSP_USE_PLISTS" "true")

;; if true and dedicated file exists, load additional, local env variables
(if (file-readable-p
     (expand-file-name "data/local/lo-env.el" user-emacs-directory))
    (require 'lo-env))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> EVIL-MODE
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; https://github.com/emacs-evil/evil
(use-package evil
  :init
  ;; variables that must be set before `evil' loads: only declaration, but no value
  ;; (defvar some-var-which-will-be-later-overwritten-by-package)
  :custom
  ;; This is related to a configuration for `evil-collection':
  ;; https://github.com/emacs-evil/evil-collection?tab=readme-ov-file#installation
  (evil-want-keybinding nil)
  ;; This is optional since it's already set to t by default
  (evil-want-integration t)
  ;; https://jeffkreeftmeijer.com/emacs-evil-org-tab/
  (evil-want-C-i-jump nil)
  ;; https://github.com/proofgeneral/pg/issues/174
  ;; https://github.com/syl20bnr/spacemacs/issues/8853
  (evil-want-abbrev-expand-on-insert-exit nil)
  (evil-auto-indent nil)
  ;; visual-line-mode
  ;; https://www.reddit.com/r/spacemacs/comments/f9w7r1/move_to_end_of_line_with_in_visuallinemode/
  (evil-respect-visual-line-mode t)
  :functions
  (cfg/minibuffer-keyboard-quit
   evil-set-initial-state
   evil-ex-define-cmd
   evil-set-undo-system
   evil-select-search-module
   evil-define-key
   evil-mode
   evil-exit-emacs-state)
  :config
  (evil-mode 1)

  ;; ex commands
  (evil-ex-define-cmd "e[dit]" #'find-file)
  (evil-ex-define-cmd "b[uffers]" #'ibuffer)
  (evil-ex-define-cmd "E[x]" #'dired-jump)

  ;; undo
  (evil-set-undo-system 'undo-redo)

  ;; search
  (evil-select-search-module 'evil-search-module 'evil-search)

  ;; Use `ESC' everywhere
  (evil-define-key '(normal visual) 'global
    (kbd "<escape>") #'keyboard-escape-quit)
  (global-set-key (kbd "<escape>") #'keyboard-escape-quit))

;; https://github.com/emacs-evil/evil-collection
(use-package evil-collection
  :after evil
  :init
  ;; variables that must be set before `evil-collection' loads: only declaration, but no value
  (defvar evil-collection-mode-list)
  :functions
  (evil-collection-init)
  :config

  ;; If it is necessary to disable evil-collection for some particular mode,
  ;; the variable `evil-collection-mode-list' should be investigated and changed.
  (setq evil-collection-mode-list
        (cl-remove-if
         (lambda (mode)
           (and (listp mode)
                (eq (car mode) 'term)))
         evil-collection-mode-list))

  (evil-collection-init))

;; https://github.com/Somelauw/evil-org-mode
(use-package evil-org
  :after org
  :functions
  (evil-org-agenda-set-keys
   evil-org-mode)
  :config
  (add-hook 'org-mode-hook
            (lambda ()
              (evil-org-mode)))

  (require 'evil-org-agenda)
  (evil-org-agenda-set-keys))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> GENERAL.EL AND KEYBINDINGS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; In-house minimal general.el (site-elisp/general.el) – drop-in replacement
;; for noctuid/general.el.  No external package is installed.
(use-package general
  :after evil
  :functions (general-override-mode general-auto-unbind-keys)
  :config

  ;; split whole general.el mapping into small pieces
  (require 'cfg-gen-for-all-modes)
  (require 'cfg-gen-for-all-modes-fkeys)
  (require 'cfg-gen-for-many-modes)
  (require 'cfg-gen-core)

  ;; `general-override-mode' -> override evil keybindings
  ;; :keymaps 'override
  (general-override-mode 1)

  ;; Automatic key unbinding: advise define-key so that binding a key
  ;; automatically unbinds any bound prefix of that key.
  (general-auto-unbind-keys))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> CODE FORMATTING
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; helper: return whole-buffer region without using mark-whole-buffer
(defun cfg/-whole-buffer-region ()
  "Return cons of (beg . end) for the whole buffer."
  (cons (point-min) (point-max)))

;; Built-in formatting via indentation: C-x h C-M-\
;; https://www.reddit.com/r/emacs/comments/q3rwes/anyone_using_code_formatter_for_elisp/

(defun cfg/built-in-format-via-indent ()
  "Format code using built-in indentation.
If region is active, format the region; otherwise format the whole buffer.
Equivalent to `C-M-\\` on region or `C-x h C-M-\\` on buffer."
  (interactive)
  (let* ((region (if (use-region-p)
                     (cons (region-beginning) (region-end))
                   (cfg/-whole-buffer-region)))
         (beg (car region))
         (end (cdr region)))
    (indent-region beg end)))

;; do NOT use tabs for indentation:
;; particularly recommended by https://web-mode.org/
(setq-default indent-tabs-mode nil)

;; show width of tabs as 4 spaces
(setq-default tab-width 4)

;; XML (nxml) FORMATTING:

(defvar nxml-xmllint-executable "xmllint"
  "Location of xmllint executable.")

(defun cfg/xmllint-format-buffer ()
  "Run `xmllint --nonet --format -' on the current buffer."
  (interactive)
  (let* ((region (cfg/-whole-buffer-region))
         (beg (car region))
         (end (cdr region)))
    (save-excursion
      (shell-command-on-region
       beg end
       (concat nxml-xmllint-executable " --nonet --format -")
       nil t))))

(defun cfg/built-in-format-nxml ()
  "Format xml code (`nxml-mode') using xmllint or built-in processing."
  (interactive)
  (if (executable-find nxml-xmllint-executable)
      (cfg/xmllint-format-buffer)
    (cfg/built-in-format-via-indent)))

;; PERL5 FORMATTING:

(defvar perl5-perltidy-executable "perltidy"
  "Location of perltidy executable.")

(defvar perl5-perltidy-options '("--quiet"
                                 "--standard-error-output"
                                 "--perl-best-practices"
                                 "-l=185")
  "Command line options to pass to perltidy.")

(defun cfg/perltidy-format ()
  "Format perl5 code with perltidy.
If region is active, operate on it, otherwise operate on the whole buffer."
  (interactive)
  (let* ((old-point (point))
         (region (if (use-region-p)
                     (cons (region-beginning)
                           (if (char-equal ?\n (char-before (region-end)))
                               (region-end)
                             (save-excursion ;; must including terminating newline
                               (goto-char (region-end))
                               (1+ (line-end-position)))))
                   (cfg/-whole-buffer-region)))
         (beg (car region))
         (end (cdr region)))
    (apply #'call-process-region
           beg end
           perl5-perltidy-executable
           t '(t nil)
           perl5-perltidy-options)
    (goto-char old-point)))

(defun cfg/perltidy-format-function ()
  "Format current function (sub) with perltidy."
  (interactive)
  (save-excursion
    (mark-defun)
    (cfg/perltidy-format)))

(defun cfg/built-in-format-perl ()
  "Format perl code using perltidy or built-in processing."
  (interactive)
  (if (executable-find perl5-perltidy-executable)
      (cfg/perltidy-format)
    (cfg/built-in-format-via-indent)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> COMMENTING
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package newcomment
  :config
  )

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> XREF AND FFAP
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package xref
  :config
  )

(defun cfg/ffap ()
  "Standard verion of `ffatp' command (without embark)."
  (interactive)
  (ffap))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> VARIOUS TEXT MANIPULATIONS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; https://github.com/bbatsov/crux/blob/master/crux.el
;;

(defun cfg/capitalize-region (beg end)
  "Call `capitalize-region' on the region between BEG and END when active."
  (interactive "*r")
  (when (use-region-p)
    (capitalize-region beg end)))

(defun cfg/downcase-region (beg end)
  "Downcase the region between BEG and END when the region is active.
Intended as a safer wrapper around `downcase-region'."
  (interactive "*r")
  (when (use-region-p)
    (downcase-region beg end)))

;; https://stackoverflow.com/questions/18257573/how-to-toggle-letter-cases-in-a-region-in-emacs
(defun cfg/toggle-case ()
  "Toggle the case of each character in the active region."
  (interactive)
  (when (use-region-p)
    (let* ((beg (region-beginning))
           (end (region-end))
           (text (buffer-substring-no-properties beg end))
           (toggled (mapconcat
                     (lambda (c)
                       (let ((s (char-to-string c)))
                         (if (string= s (downcase s))
                             (upcase s)
                           (downcase s))))
                     text "")))
      (delete-region beg end)
      (insert toggled))))

(defun cfg/toggle-case-active ()
  "Toggle the letter case of current word or active region.
Toggles between: `all lower', `Init Caps', and `ALL CAPS'."
  (interactive)
  (let (p1 p2 (deactivate-mark nil) (case-fold-search nil))
    (if (region-active-p)
        (setq p1 (region-beginning) p2 (region-end))
      (let ((bds (bounds-of-thing-at-point 'word) ) )
        (setq p1 (car bds) p2 (cdr bds)) ) )
    (when (not (eq last-command this-command))
      (save-excursion
        (goto-char p1)
        (cond
         ((looking-at "[[:lower:]][[:lower:]]") (put this-command 'state "all lower"))
         ((looking-at "[[:upper:]][[:upper:]]") (put this-command 'state "all caps") )
         ((looking-at "[[:upper:]][[:lower:]]") (put this-command 'state "init caps") )
         ((looking-at "[[:lower:]]") (put this-command 'state "all lower"))
         ((looking-at "[[:upper:]]") (put this-command 'state "all caps") )
         (t (put this-command 'state "all lower") ) ) ) )
    (cond
     ((string= "all lower" (get this-command 'state))
      (upcase-initials-region p1 p2) (put this-command 'state "init caps"))
     ((string= "init caps" (get this-command 'state))
      (upcase-region p1 p2) (put this-command 'state "all caps"))
     ((string= "all caps" (get this-command 'state))
      (downcase-region p1 p2) (put this-command 'state "all lower")))))

(defun cfg/join-lines-in-region (start end)
  "Join all lines in the region between START and END into one line.
Handles both Unix and Windows end-of-line conventions."
  (interactive "r")
  (save-excursion
    (goto-char start)
    (while (re-search-forward "\r?\n+" end t)
      (replace-match ""))))

(defun cfg/join-lines-in-region-add-spc (start end)
  "Join all lines between START and END into one line.
Handles both Unix and Windows EOLs and inserts a space instead of
the original newline(s)."
  (interactive "r")
  (save-excursion
    (goto-char start)
    (while (re-search-forward "\r?\n+" end t)
      (replace-match " "))))

;; https://www.emacswiki.org/emacs/DosToUnix
(defun cfg/dos2unix ()
  "Convert DOS CRLF line endings to Unix LF."
  (interactive)
  (save-excursion
    (goto-char (point-min))
    (while (search-forward "\r" nil t)
      (replace-match "\n" nil t))))

(defun cfg/unix2dos ()
  "Replace LF (\\n) with CRLF (\\r\\n) in the current buffer."
  (interactive "*")
  (save-excursion
    (goto-char (point-min))
    (while (search-forward (string ?\C-j) nil t)
      (replace-match (string ?\C-m ?\C-j) nil t))))

(defun cfg/eol-analyze ()
  "Analyze the end-of-line style in the current buffer or active region.
If a region is active, analyze only that region; otherwise analyze
the whole buffer.  Display one of: \"unix LF\", \"dos (windows)
CRLF\", \"mac CR\", or \"mixed\"."
  (interactive)
  (let* ((use-region (use-region-p))
         (start (if use-region (region-beginning) (point-min)))
         (end   (if use-region (region-end)       (point-max)))
         (crlf 0)
         (lf   0)
         (cr   0))
    (save-excursion
      (goto-char start)
      (while (re-search-forward "\\(\r\n\\|\n\\|\r\\)" end t)
        (let ((match (match-string 0)))
          (cond
           ((string= match "\r\n") (setq crlf (1+ crlf)))
           ((string= match "\n")   (setq lf   (1+ lf)))
           ((string= match "\r")   (setq cr   (1+ cr)))))))

    (let* ((type
            (cond
             ;; pure DOS/Windows
             ((and (> crlf 0) (= lf 0) (= cr 0)) "dos (winndows) EOL: CRLF")
             ;; pure Unix
             ((and (> lf 0) (= crlf 0) (= cr 0)) "unix EOL: LF")
             ;; pure old Mac
             ((and (> cr 0) (= lf 0) (= crlf 0)) "mac EOL: CR")
             ;; nothing found (empty buffer or region)
             ((and (= crlf 0) (= lf 0) (= cr 0)) "no EOL found")
             ;; mixed
             (t "mixed EOL types")))
           (scope (if use-region
                      "EOL for selected region -> "
                    "EOL for entire buffer -> ")))
      (message "%s%s" scope type))))

(defun cfg/-get-positions-of-line-or-region ()
  "Return positions (beg . end) of the current line or region."
  (let (beg end)
    (if (and mark-active (> (point) (mark)))
        (exchange-point-and-mark))
    (setq beg (line-beginning-position))
    (if mark-active
        (exchange-point-and-mark))
    (setq end (line-end-position))
    (cons beg end)))

(defun cfg/duplicate-current-line-or-region (arg)
  "Duplicates the current line or region ARG times.
If there's no region, the current line will be duplicated. However, if
there's a region, all lines that region covers will be duplicated."
  (interactive "p")
  (pcase-let* ((origin (point))
               (`(,beg . ,end) (cfg/-get-positions-of-line-or-region))
               (region (buffer-substring-no-properties beg end)))
    (dotimes (_i arg)
      (goto-char end)
      (newline)
      (insert region)
      (setq end (point)))
    (goto-char (+ origin (* (length region) arg) arg))))

(defun cfg/duplicate-and-comment-current-line-or-region (arg)
  "Duplicates and comments the current line or region ARG times.
If there's no region, the current line will be duplicated.  However, if
there's a region, all lines that region covers will be duplicated."
  (interactive "p")
  (pcase-let* ((origin (point))
               (`(,beg . ,end) (cfg/-get-positions-of-line-or-region))
               (region (buffer-substring-no-properties beg end)))
    (comment-or-uncomment-region beg end)
    (setq end (line-end-position))
    (dotimes (_ arg)
      (goto-char end)
      (newline)
      (insert region)
      (setq end (point)))
    (goto-char (+ origin (* (length region) arg) arg))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> WHICH-KEY
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package which-key
  :init
  (setq which-key-separator " ")
  (setq which-key-prefix-prefix "+")
  (setq which-key-idle-delay 0.0)
  :config
  (which-key-mode))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> SPEEDBAR
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; It seems that in newer versions of emacs (31.1+) the speedbar might be experiencing a renaissance.
;; So it’s worth keeping an eye on potential configuration options for this package:
(use-package speedbar
  :config
  (setq speedbar-prefer-window t))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> TAB-BAR-MODE
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package tab-bar
  :defer t
  :functions
  (cfg/tab-group-from-project
   cfg/tab-switch-to-group)
  :bind
  (("C-x t <left>" . tab-bar-history-back)
   ("C-x t <right>" . tab-bar-history-forward)
   ("C-x t P" . cfg/tab-group-from-project)
   ("C-x t g" . cfg/tab-switch-to-group))
  :custom
  (tab-bar-new-tab-choice "*scratch*")
  ;; (tab-bar-close-button-show nil)
  (tab-bar-close-button-show t)
  (tab-bar-new-button-show nil)
  (tab-bar-tab-hints t)
  (tab-bar-auto-width nil)
  (tab-bar-separator "  ")
  (tab-bar-format '(tab-bar-format-tabs-groups
                    tab-bar-separator))
  :init
  ;;; --- OPTIONAL INTERNAL FN OVERRIDES TO DECORATE NAMES
  ;;
  ;; Below config will produce numeric tabs like:
  ;; >1< , >2< , >3< ...
  ;;

  ;; (defun tab-bar-tab-name-format-hints (name _tab i)
  ;;   (if tab-bar-tab-hints (concat (format "»%d«" i) "") name))

  ;; (defun tab-bar-tab-group-format-default (tab _i &optional current-p)
  ;;   (propertize
  ;;    (concat (funcall tab-bar-tab-group-function tab))
  ;;    'face (if current-p 'tab-bar-tab-group-current 'tab-bar-tab-group-inactive)))

  ;;; --- UTILITIES FUNCTIONS
  (defun cfg/tab-group-from-project ()
    "Call `tab-group' with the current project name as the group."
    (interactive)
    (when-let* ((proj (project-current))
                (name (file-name-nondirectory
                       (directory-file-name (project-root proj)))))
      (tab-group (format "[%s]" name))))

  (defun cfg/tab-switch-to-group ()
    "Prompt for a tab group and switch to its first tab.
Uses position instead of index field."
    (interactive)
    (let* ((tabs (funcall tab-bar-tabs-function)))
      (let* ((groups (delete-dups (mapcar (lambda (tab)
                                            (funcall tab-bar-tab-group-function tab))
                                          tabs)))
             (group (completing-read "Switch to group: " groups nil t)))
        (let ((i 1) (found nil))
          (dolist (tab tabs)
            (let ((tab-group (funcall tab-bar-tab-group-function tab)))
              (when (and (not found)
                         (string= tab-group group))
                (setq found t)
                (tab-bar-select-tab i)))
            (setq i (1+ i)))))))

  ;;; --- TURNS ON BY DEFAULT
  (tab-bar-mode 1)
  (tab-bar-history-mode 1))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> EGLOT
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; https://www.gnu.org/software/emacs/manual/html_node/eglot/Customizing-Eglot.html
;; https://github.com/joaotavora/eglot
;; https://andreyor.st/posts/2023-09-09-migrating-from-lsp-mode-to-eglot/
(use-package eglot
  :config
  (setq eglot-report-progress nil)
  ;; disabling the event buffer (setting the size to 0):
  (setq eglot-events-buffer-config '(:size 0 :format full))
  (setq eglot-autoshutdown t)
  ;; Additional configuration:
  ;; (add-to-list 'eglot-server-programs '(python-mode . ("pyright-langserver" "--stdio")))
  ;; (add-hook 'python-mode-hook 'eglot-ensure)
  )

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> EDIFF, DIFF AND VDIFF
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; https://www.gnu.org/software/emacs/manual/html_mono/ediff.html
;; https://www.gnu.org/software/emacs/manual/html_mono/ediff.html#Customization
(use-package ediff
  :config
  ;; https://emacs.stackexchange.com/questions/7362/how-to-show-a-diff-between-two-buffers-with-character-level-diffs
  (setq-default ediff-forward-word-function 'forward-char)
  (setq ediff-split-window-function 'split-window-horizontally)
  (setq ediff-merge-split-window-function 'split-window-horizontally)
  (setq ediff-window-setup-function 'ediff-setup-windows-plain))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> RECENTF
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; https://www.emacswiki.org/emacs/RecentFiles
;; https://www.masteringemacs.org/article/find-files-faster-recent-files-package
(use-package recentf
  :functions
  (recentf-remove-if-non-kept)
  :config

  (defun cfg/recentf-jump-open ()
    "Use `completing-read' to \\[find-file] a recent file
   https://www.masteringemacs.org/article/find-files-faster-recent-files-package "
    (interactive)
    (if (find-file (completing-read "Find recent file: " recentf-list))
        (message "Opening file...")
      (message "Aborting")))

  (recentf-mode 1)
  ;; Save 10000 files for recentf mode:
  (setq recentf-max-saved-items 10000)
  (setq recentf-max-menu-items 10000)
  ;; "By default, Recentf saves the list of recent files on exiting Emacs (specifically, `recentf-save-list` is called on `kill-emacs-hook`).
  ;; If Emacs exits abruptly for some reason the recent file list will be lost - therefore you may wish to call `recentf-save-list` periodically, e.g. every 5 minutes:"
  ;; https://stackoverflow.com/questions/8023670/change-number-of-files-recentf-in-emacs-stores-using-ido-completion-method
  (run-at-time nil (* 10 60) 'recentf-save-list)
  ;; Currently working on "pure" recentf-mode ("recentf-open-files").
  )

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> IBUFFER AND BUFFERS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; https://olddeuteronomy.github.io/post/emacs-ibuffer-config/
(use-package ibuffer
  :functions
  (cfg/ibuffer-disable-mouse-tooltips
   cfg/alternate-buffer
   cfg/revert-buffer
   cfg/switch-to-buffer)
  :config
  ;; turn off prompts "yes" or "no":
  (setq ibuffer-expert t)

  ;; defuns

  (defun cfg/ibuffer-disable-mouse-tooltips ()
    "Disable mouse tooltips (help-echo) in `ibuffer-mode`."
    (setq-local help-at-pt-display-when-idle nil)
    (setq-local tooltip-mode nil)
    (with-silent-modifications
      (remove-text-properties (point-min) (point-max) '(help-echo nil))))

  (add-hook 'ibuffer-mode-hook #'cfg/ibuffer-disable-mouse-tooltips)

  (defun cfg/alternate-buffer (&optional window)
    "Switch back and forth between the current buffer and the last buffer in WINDOW."
    (interactive)
    (let ((current-buffer (window-buffer window)))
      ;; If no window is found in the window history, `switch-to-buffer'
      ;; will fall back to `other-buffer'.
      (switch-to-buffer
       (cl-find-if (lambda (buffer)
                     (not (eq buffer current-buffer)))
                   (mapcar #'car (window-prev-buffers window)))
       nil t)))

  (defun cfg/toggle-ibuffer ()
    "If the current buffer is *Ibuffer*, use `cfg/alternate-buffer'.
Otherwise, open `ibuffer'."
    (interactive)
    (if (eq major-mode 'ibuffer-mode)
	    (cfg/alternate-buffer)
      (ibuffer)
      ;; (when (minibufferp)
      ;; 	(abort-recursive-edit))
      (deactivate-mark)))

  (defun cfg/revert-buffer ()
    "Revert the current buffer from its file without any confirmation."
    (interactive)
    ;; ignore-auto, noconfirm, preserve-modes:
    (revert-buffer t t t))

  (define-key global-map [remap revert-buffer] #'cfg/revert-buffer)

  ;; Define `cfg/switch-to-buffer' differently depending on whether
  ;; the `consult' package is available at the time this configuration is loaded.
  (cond
   ((fboundp 'consult-buffer)
    ;; consult is installed and loaded (or will be loaded before this file finishes):
    (defun cfg/switch-to-buffer ()
      "Switch to another buffer using `consult-buffer'.
    If invoked from the minibuffer, abort the minibuffer instead."
      (interactive)
      (if (minibufferp)
          (abort-minibuffers)
        (call-interactively #'consult-buffer))))

   (t
    ;; consult is not available -> fall back to the built-in command:
    (defun cfg/switch-to-buffer ()
      "Switch to another buffer using the built-in `switch-to-buffer'.
    If invoked from the minibuffer, abort the minibuffer instead."
      (interactive)
      (if (minibufferp)
          (abort-minibuffers)
        (call-interactively #'switch-to-buffer)))))

  (define-key global-map [remap switch-to-buffer] #'cfg/switch-to-buffer)

  (defun cfg/kill-other-buffers (&optional arg)
    "Kill all other buffers.
If the universal prefix argument ARG is used, then kill the windows too."
    (interactive "P")
    (when (yes-or-no-p (format "Killing all buffers except \"%s\"? "
                               (buffer-name)))
      (mapc #'kill-buffer (delq (current-buffer) (buffer-list)))
      (when (equal '(4) arg)
        (delete-other-windows))
      (message "Buffers deleted!")))

  (defun cfg/delete-current-buffer-file ()
    "Remove file connected to current buffer and kill buffer."
    (interactive)
    (let ((filename (buffer-file-name))
          (buffer (current-buffer))
          (name (buffer-name)))
      (if (not (and filename (file-exists-p filename)))
          (ido-kill-buffer)
        (if (yes-or-no-p
             (format "Are you sure you want to delete this file: '%s'?" name))
            (progn
              (delete-file filename t)
              (kill-buffer buffer)
              (message "File deleted: '%s'" filename))
          (message "Canceled: File deletion")))))

  (defun cfg/rename-current-buffer-file (&optional arg)
    "Rename the current buffer and the file it is visiting.
If the buffer isn't visiting a file, ask whether it should be saved
to a file or just renamed.
If called without a prefix argument, the prompt is initialized with
the current directory instead of the filename.  When called with a
prefix argument ARG, the prompt is initialized with the full
filename."
    (interactive "P")
    (let* ((name (buffer-name))
           (filename (buffer-file-name)))
      (if (and filename (file-exists-p filename))
          ;; the buffer is visiting a file
          (let* ((dir (file-name-directory filename))
                 (new-name (read-file-name "New name: " (if arg dir filename))))
            (cond ((get-buffer new-name)
                   (error "A buffer named '%s' already exists!" new-name))
                  (t
                   (let ((dir (file-name-directory new-name)))
                     (when (and (not (file-exists-p dir))
                                (yes-or-no-p
                                 (format "Create directory '%s'?" dir)))
                       (make-directory dir t)))
                   (rename-file filename new-name 1)
                   (rename-buffer new-name)
                   (set-visited-file-name new-name)
                   (set-buffer-modified-p nil)
                   (when (fboundp 'recentf-add-file)
                     (recentf-add-file new-name)
                     (recentf-remove-if-non-kept filename))
                   (message "File '%s' successfully renamed to '%s'"
                            name (file-name-nondirectory new-name)))))
        ;; the buffer is not visiting a file
        (let ((key))
          (while (not (memq key '(?s ?r)))
            (setq key (read-key (propertize
                                 (format
                                  (concat "Buffer '%s' is not visiting a file: "
                                          "[s]ave to file or [r]ename buffer?")
                                  name)
                                 'face 'minibuffer-prompt)))
            (cond ((eq key ?s)            ; save to file
                   ;; this allows for saving a new empty (unmodified) buffer
                   (unless (buffer-modified-p) (set-buffer-modified-p t))
                   (save-buffer))
                  ((eq key ?r)            ; rename buffer
                   (let ((new-name (read-string "New buffer name: ")))
                     (while (get-buffer new-name)
                       ;; ask to rename again, if the new buffer name exists
                       (if (yes-or-no-p
                            (format (concat "A buffer named '%s' already exists: "
                                            "Rename again?")
                                    new-name))
                           (setq new-name (read-string "New buffer name: "))
                         (keyboard-quit)))
                     (rename-buffer new-name)
                     (message "Buffer '%s' successfully renamed to '%s'"
                              name new-name)))
                  ;; ?\a = C-g, ?\e = Esc and C-[
                  ((memq key '(?\a ?\e)) (keyboard-quit))))))))

  (defun cfg/new-empty-buffer ()
    "Create a new empty buffer.
New buffer will be named “untitled” or “untitled<2>”, “untitled<3>”, etc.
It returns the buffer (for elisp programing).
URL `http://ergoemacs.org/emacs/emacs_new_empty_buffer.html'"
    (interactive)
    (let (($buf (generate-new-buffer "untitled")))
      (switch-to-buffer $buf)
      (funcall initial-major-mode)
      (setq buffer-offer-save t)
      $buf))

  (defun cfg/toggle-maximize-buffer ()
    "Maximize buffer."
    (interactive)
    (save-excursion
      (if (and (= 1 (length (window-list)))
               (assoc ?_ register-alist))
          (jump-to-register ?_)
        (progn
          (window-configuration-to-register ?_)
          (delete-other-windows))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> TEMPBUF AND GC TIMER
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; Configuration for tempbuf (tempbuf will kill unused buffers after XX seconds) and buffer-menu (M-x Buffer-menu).
;; Additional defuns for manipulating with file path and buffers.
;;

;; tempbuf
;; (WARNING - this action could be aggressive!)
;; More examples of configuration:
;; https://www.emacswiki.org/emacs/TempbufMode
;; https://www.emacswiki.org/emacs/tempbuf.el < source
;; https://github.com/DarwinAwardWinner/dotemacs-old/blob/master/site-lisp/settings/tempbuf-settings.el
;; https://github.com/biern/.emacs.d/blob/master/conf/tempbuf.el
(use-package tempbuf
  :functions
  (turn-on-tempbuf-mode)
  :custom
  ;; after XX seconds of inactivity, buffer will be closed
  (tempbuf-minimum-timeout 30)
  :config

  ;; example:
  ;; (add-hook 'foo-mode-hook 'turn-on-tempbuf-mode)

  ;; another example of usage:
  (add-hook 'emacs-lisp-compilation-mode-hook
            (lambda ()
              (when (get-buffer "*Async-native-compile-log*")
                (with-current-buffer "*Async-native-compile-log*"
                  (setq-local tempbuf-minimum-timeout 20)
                  (turn-on-tempbuf-mode))))))

;; https://akrl.sdf.org/#orgc15a10d
;; When idle for 30sec run the GC no matter what:
;; This action ss to set a timer using run-with-idle-timer.
;; That means that every time Emacs will be idle for 30 secs we'll garbage collect once.
;; The assumption is that the probability that we are going to input a command exactly after 30 secs is rather low.
(defmacro k-time (&rest body)
  "Measure and return the time it takes evaluating BODY."
  `(let ((time (current-time)))
     ,@body
     (float-time (time-since time))))

(defvar k-gc-timer
  (run-with-idle-timer 30 t
                       (lambda ()
                         (message "Garbage Collector has run for %.06fsec"
                                  (k-time (garbage-collect))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> DIAGNOSTICS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; Various tools for diagnosing Emacs config.
;; Inspired by doom Emacs doctor.el
;; For example:
;; https://github.com/doomemacs/doomemacs/blob/master/modules/lang/sh/doctor.el
;; https://github.com/doomemacs/doomemacs/tree/master/modules/lang/erlang/doctor.el
;; https://github.com/doomemacs/doomemacs/blob/master/modules/lang/elixir/doctor.el
;; https://github.com/doomemacs/doomemacs/blob/master/modules/lang/javascript/doctor.el
;;

(defun cfg/diagnose-exec-find ()
  "Check that all CLI commands exist or not and make raport in dedicated buffer."
  (interactive)
  (let ((buffer (get-buffer-create "*exec-find*")))
    (setq buffer-read-only nil)
    (goto-char (point-max))
    (with-current-buffer "*exec-find*" (insert "executable-find raport:\n\n")
                         (if (executable-find "rg") (insert "rg : FOUND\n") (insert "rg (ripgrep) : NOT FOUND\n"))
                         (if (executable-find "git") (insert "git : FOUND\n") (insert "git : NOT FOUND\n"))
                         (if (executable-find "find") (insert "find : FOUND\n") (insert "find : NOT FOUND\n"))
                         (if (executable-find "fd") (insert "fd : FOUND\n") (insert "fd : NOT FOUND. Project filtering will be corrupted!\n"))
                         (if (executable-find "clang-format")
                             (insert "clang-format : FOUND\n")
                           (insert "clang-format : NOT FOUND : c/c++ formatting will not work!\n"))
                         (if (executable-find "make")
                             (insert "make : FOUND\n")
                           (insert "make : NOT FOUND : makefile will not be used!\n"))
                         (if (executable-find "xmllint")
                             (insert "xmllint : FOUND\n")
                           (insert "xmllint : NOT FOUND : formatting and nxml-mode will not work correctly!\n"))
                         (if (executable-find "perltidy")
                             (insert "perltidy : FOUND\n")
                           (insert "perltidy : NOT FOUND : formatting and cperl-mode will not work correctly!\n"))
                         (if (executable-find "gofmt")
                             (insert "gofmt : FOUND\n")
                           (insert "gofmt : NOT FOUND : formatting for go (golang) will not work!\n"))
                         (if (executable-find "sphinx-apidoc")
                             (insert "sphinx-apidoc : FOUND\n")
                           (insert "sphinx-apidoc : NOT FOUND : doc generation for python will not work!\n"))
                         (if (file-exists-p "~/.local/share/fonts/NFM.ttf")
                             (insert "file/font NFM.ttf : FOUND\n")
                           (insert "font NFM.ttf : NOT FOUND : doom-modeline will not work correctly: https://github.com/seagle0128/doom-modeline ! \n"))
                         ;; lsp:
                         (if (executable-find "gopls")
                             (insert "gopls : FOUND\n")
                           (insert "gopls : NOT FOUND : lsp for go (golang) will not work! https://go.dev/gopls/ \n"))

                         (if (executable-find "pyright")
                             (insert "pyright : FOUND\n")
                           (insert "pyright : NOT FOUND : lsp for python will not work!\n"))
                         (if (executable-find "basedpyright")
                             (insert "basedpyright : FOUND\n")
                           (insert "basedpyright : NOT FOUND : lsp for python will not work!\n"))
                         (if (executable-find "ccls") (insert "ccls : FOUND\n") (insert "ccls : NOT FOUND : lsp for c/c++ will not work!\n"))
                         (if (executable-find "clangd") (insert "clangd : FOUND\n") (insert "clangd : NOT FOUND : lsp for c/c++ will not work!\n"))
                         ;;
                         )
    (switch-to-buffer buffer)
    ))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> AUTOLOADS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun cfg/generate-elpa-autoloads ()
  "Generate autoloads for ELPA packages.

Generate autoloads for every package directory under
`user-emacs-directory/elpa`.  Skip the directory named \"archives\".
This command is intended for interactive use."
  (interactive)
  (let* ((elpa-dir (expand-file-name "elpa" user-emacs-directory))
         (dirs (directory-files elpa-dir t directory-files-no-dot-files-regexp))
         (ok 0)
         (fail 0))
    (unless (file-directory-p elpa-dir)
      (user-error "No ELPA directory found: %s" elpa-dir))
    (dolist (dir dirs)
      (when (and (file-directory-p dir)
                 (not (member (file-name-nondirectory dir)
                              '("archives"))))
        (let* ((base (file-name-nondirectory (directory-file-name dir)))
               ;; e.g. "evil-collection" from "evil-collection-20260714.4"
               (pkg (replace-regexp-in-string "[0-9].*$" "" base)))
          (condition-case err
              (progn
                (package-generate-autoloads pkg dir)
                (setq ok (1+ ok)))
            (error
             (setq fail (1+ fail))
             (message "Autoloads FAILED for %s (%s): %s"
                      pkg base err))))))
    (message "ELPA autoloads generation done! %d OK, %d failed" ok fail)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> COMMON OPTIONS FOR EMACS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; Example:
;; https://codeberg.org/ashton314/emacs-bedrock/src/branch/main/init.el
;;

(setq-default font-lock-mode t)

;; don't ask about .dir-locals.el variables:
(setq-default enable-local-variables :all)

;; https://www.old.reddit.com/r/emacs/comments/2mu7yi/disable_electric_indent_mode/
(electric-indent-mode -1)

;; STARTUP

;; print a default message in the empty scratch buffer opened at startup
;; (setq initial-scratch-message "Welcome message!")

(setq inhibit-startup-screen t)	; inhibit useless and old-school startup screen
(setq inhibit-startup-message t)
;; (setq initial-major-mode 'emacs-lisp-mode)
;;;; optional - use "M-x eshell" instead of *scratch*:
;; (add-hook 'emacs-startup-hook (eshell))

;; turn off scratch buffer and startup screen:
;; (kill-buffer "*scratch*")

;; Probably not required anymore - only used on xorg/xserver:
;; https://www.gnu.org/software/emacs/manual/html_node/emacs/Resources.html
;; https://emacs.stackexchange.com/questions/13291/emacs-cursor-color-is-different-in-daemon-and-non-daemon-modes
;; (setq inhibit-x-resources t)

;; Reduce rendering overhead
(setq fast-but-imprecise-scrolling t)
(setq redisplay-skip-fontification-on-input t)

;; Disable bidirectional text scanning for performance
(setq-default bidi-display-reordering nil)
(setq bidi-inhibit-bpa t)

;; MINIMAL UI AND BASIC APPEARANCE

(setq use-dialog-box nil)
(setq use-file-dialog nil)
;; (setq tooltip-use-echo-area t)

;; Better Window Management handling
(setq frame-resize-pixelwise t
      frame-inhibit-implied-resize t
      frame-title-format
      '(:eval
        (let ((project (project-current)))
          (if project
              (concat "Emacs - [p] " (project-name project))
            (concat "Emacs - " (buffer-name))))))

;; silent bell when you make a mistake:
(setq ring-bell-function 'ignore )

;; Fix archaic defaults:
;; sentence SHOULD end with only a point.
(setq sentence-end-double-space nil)

;; toggle wrapping text at the 80th character
(setq-default fill-column 80) ;; default is 70

(set-cursor-color "#ffffff")

;; (scroll-bar-mode)
(scroll-bar-mode -1)
;; (horizontal-scroll-bar-mode)
(tool-bar-mode   -1)
;; (tooltip-mode    -1)
(menu-bar-mode   -1)
(defalias 'yes-or-no-p 'y-or-n-p)

(custom-set-variables
 '(auth-source-save-behavior nil)
 '(warning-suppress-types '((frameset))))

;; Optional Misc. UI tweaks
;; (blink-cursor-mode -1)                                ; Steady cursor
;; (pixel-scroll-precision-mode)                         ; Smooth scrolling

;; https://www.gnu.org/software/emacs/manual/html_node/elisp/Switching-Buffers.html
;; OPTIONAL - Make switching buffers more consistent:
;; (setopt switch-to-buffer-obey-display-actions t)


;; MOUSE INTEGRATION

;; Make right-click do something sensible
(context-menu-mode)

;;OPTIONAL - Enable horizontal scrolling
;;To Be Checked:
;; (setopt mouse-wheel-tilt-scroll t)
;; (setopt mouse-wheel-flip-direction t)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> CODING SYSTEMS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; use UTF-8 by default:
(setq coding-system-for-read 'utf-8 )
(setq coding-system-for-write 'utf-8 )
(setq default-process-coding-system '(utf-8 . utf-8))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> BACKUPS AND SAVEHIST
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; Basic setup for backups, savehist, and lockfiles.
;;

;; https://stackoverflow.com/questions/25245134/stop-emacs-creating-autosave-files-in-the-same-directory
;; https://www.gnu.org/software/emacs/manual/html_node/emacs/Interlocking.html
;; and issues with .#recentf:
;; https://github.com/syl20bnr/spacemacs/issues/5554
;; https://github.com/syl20bnr/spacemacs/issues/5186
;; https://github.com/syl20bnr/spacemacs/issues/10347
;; So probably it's better to turn lockfiles off:
(setq create-lockfiles nil)
(setq auto-save-file-name-transforms '((".*" "~/.emacs.d/auto-save-list/" t)) ) ; transform backups file name

;; SAVEHIST
;; Save history of minibuffer

(savehist-mode)

;; BACKUPS
;; OPTIONAL - turn off backups:
;; (setq make-backup-files nil)

;; delete excess backup versions silently:
(setq delete-old-versions -1 )
;; which directory to put backups file:
(setq backup-directory-alist `(("." . "~/.emacs.d/backups")) )

;; Don't litter file system with *~ backup files; put them all inside "~/.emacs.d/backups"
(defun cfg/-backup-file-name (fpath)
  "Return a backup file path based on FPATH.
If the directory for the backup does not exist, create it."
  (let* ((backupRootDir (concat user-emacs-directory "backups/"))
         (filePath (replace-regexp-in-string "[A-Za-z]:" "" fpath))
         (backupFilePath (replace-regexp-in-string "//" "/" (concat backupRootDir filePath "~"))))
    (make-directory (file-name-directory backupFilePath) (file-name-directory backupFilePath))
    backupFilePath))


(setopt make-backup-file-name-function 'cfg/-backup-file-name)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> LINE NUMBERS AND HIGHLIGHTING, HIDESHOW
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defcustom display-line-numbers-exempt-modes
  '(eshell-mode shell-mode ansi-term-mode erc-mode)
  "Major modes on which to disable line numbers."
  :group 'display-line-numbers
  :type '(repeat symbol))

;; https://www.emacswiki.org/emacs/LineNumbers
(use-package display-line-numbers
  :functions
  (cfg/-display-line-numbers--turn-on
   display-line-numbers-mode)
  :init
  ;; Disable line numbers in some major modes -> via emacswiki:
  ;; "To disable this in certain major modes you can redefine `display-line-numbers--turn-on:'"
  (defun cfg/-display-line-numbers--turn-on ()
    "Turn on line numbers except for modes in `display-line-numbers-exempt-modes'."
    (unless (or (minibufferp)
                (apply #'derived-mode-p display-line-numbers-exempt-modes))
      (display-line-numbers-mode 1)))

  (advice-add 'display-line-numbers--turn-on
              :override #'cfg/-display-line-numbers--turn-on)
  :config
  (setq-default display-line-numbers t)
  (global-display-line-numbers-mode)
  ;; highlight current line:
  (global-hl-line-mode 1))

;; https://www.emacswiki.org/emacs/HideShow
;; https://www.gnu.org/software/emacs/manual/html_node/emacs/Hideshow.html
;; Please note that this package is useful and required for `evil-mode'.
;; `hideshow' can be enabled/disabled for particular mode - for example:
;; (add-hook 'perl-mode-hook 'hs-minor-mode)
(use-package hideshow
  :defer t
  :init
  (add-hook 'prog-mode-hook #'hs-minor-mode))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> EMACS-LISP MODE
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package elisp-mode
  :config
  )

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> PYTHON
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; Everything what is connected with built-in python programming.
;;

(use-package python
  :config
  )

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> PERL
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; perl-quote
;; https://user42.tuxfamily.org/perl-quote/index.html
;; ^ latest, updated and patched version will be located in the "elisp/site-elisp":
(use-package perl-quote )

(use-package cperl-mode
  ;;     :demand t
  :init
  (defalias 'perl-mode 'cperl-mode) ;; change this alias if you want back to the native perl-mode
  (eval-after-load "ffap" '(require 'ffap-perl-module))
  :config
  (setq cperl-electric-keywords nil)
  (clear-abbrev-table cperl-mode-abbrev-table)
  (setq cperl-indent-level 4))

;; perl find modules
;; https://www.emacswiki.org/emacs/CPerlMode#h5o-9

(defun cfg/-perl-module-path (module-name)
  "Return the filesystem path of the Perl module MODULE-NAME.
Transforms MODULE-NAME from Perl's \\='Foo::Bar\\=' notation into a
relative file path, invokes Perl to query \\=`%INC\\=', and returns the
resolved path as a string.  Returns nil if the module cannot be
located."
  (let* ((file-name
          (concat (replace-regexp-in-string "::" "/" module-name)
                  ".pm"))
         (command-line
          (concat "perl -M'"
                  module-name
                  "' -e'print $INC{q{"
                  file-name
                  "}}'"))
         (path (shell-command-to-string command-line))
         (cant-locate (string-match "^Can't locate " path)))
    (if cant-locate
        nil
      path)))

(defun cfg/find-perl-module (module-name)
  "Find and open the Perl module named MODULE-NAME.
Prompts for a module name, resolves its file path using
`cfg/-perl-module-path', and opens the file if found.  Signals an
error if the module cannot be located."
  (interactive "sPerl module name: ")
  (let ((path (cfg/-perl-module-path module-name)))
    (if path
        (find-file path)
      (error "Module '%s' not found" module-name))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> CC-MODE
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;


;; "CC Mode is a GNU Emacs mode for editing files containing C, C++, Objective-C, Java, CORBA IDL (and the variants PSDL and CIDL), Pike and AWK code."
;; https://www.gnu.org/software/emacs/manual/html_mono/ccmode.html
;; https://wikemacs.org/wiki/CC-mode
;; https://cc-mode.sourceforge.net/html-manual/index.html
(use-package cc-mode
  :config
  )

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> COMPILATION-MODE
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Configuration for "compilation-mode" and various building's under emacs.
;; https://www.gnu.org/software/emacs/manual/html_node/emacs/Building.html
(use-package compile
  :config
  )

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> SGML/HTML/MHTML/XML
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; XML files (nxml)
(use-package nxml-mode
  :config

  (defun cfg/xml-xsd-validate (xsd-schema)
    "Validate the current XML buffer using XSD-SCHEMA and xmllint."
    (interactive (list (read-file-name "Select XSD Schema: ")))
    (let* ((validate-file (buffer-file-name))
           (xml-valid-cmd (format "xmllint --schema %s --noout %s"
                                  xsd-schema validate-file)))
      (save-window-excursion
        (let ((buffer (get-buffer-create "*XSD Validator*")))
          (with-current-buffer buffer
            (nxml-mode)
            (setq-local rng-validate-mode nil)
            (setq buffer-read-only nil)
            (erase-buffer)
            (insert (format "Running: %s\n\n" xml-valid-cmd))
            (shell-command xml-valid-cmd buffer)
            (setq buffer-read-only t))
          (pop-to-buffer buffer)
          (bury-buffer)))
      (message "XSD validation finished. Please check result buffer."))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> JS AND JSON
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; js-mode is for js and json
;;

(use-package js
  :config
  )

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> ESQL
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package esql-mode)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> SH-MODE
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; shell-script-mode (shell, bash - for editing files):
;; "shell-script-mode is an alias for `sh-mode' in `sh-script.el'."
;;

(use-package sh-script
  :config
  )

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> SHELL-MODE
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; `shell-mode' is major mode for interacting with an inferior shell.
;;

;; M-x shell default shell:
(use-package shell
  :functions
  (shell-dirtrack-mode)
  :config
  ;; https://stackoverflow.com/questions/9514495/how-to-define-a-function-to-run-multiple-shells-on-emacs
  (defun cfg/C-u-M-x-shell ()
    "Equivalent to C-u M-x shell RET"
    (interactive)
    (let ((current-prefix-arg '(4)))
      (call-interactively 'shell)))
  ;; dirtrack-mode:
  (shell-dirtrack-mode t)
  (setq explicit-shell-file-name "bash"))

;; comint
(setq comint-prompt-read-only t)
(setq comint-process-echoes t)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> TERM-MODE
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; https://www.gnu.org/software/emacs/manual/html_node/emacs/Term-Mode.html
(use-package term
  :config
  ;; The maximum size in lines for term buffers.
  ;; Term buffers are truncated from the top to be no greater than this number.
  ;; Notice that a setting of "0" means "don’t truncate anything".
  (setq term-buffer-maximum-size 0))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> GREP
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package grep
  :config
  (defun cfg/grep-recentf (pattern)
    "Search for PATTERN in recently opened files using grep."
    (interactive "sSearch regexp: ")

    (let* ((files (seq-take recentf-list 50))
           (selected
            (completing-read-multiple
             "Select files: "
             files nil t)))

      (unless selected
        (user-error "No files selected"))

      (let* ((expanded (mapcar #'expand-file-name selected))
             (cmd (concat
                   "grep -nH -i -e "
                   (shell-quote-argument pattern)
                   " "
                   (mapconcat #'shell-quote-argument expanded " "))))
        (grep cmd))))

  ;; Handle symlinks via grep and find:
  ;; grep command -> add "-R" to follow symlinks:
  (setq grep-command "grep --color=auto -nH --null -R -e ")

  ;; https://stackoverflow.com/questions/28915372/change-the-default-find-grep-command-in-emacs
  ;; Change find command to check also for symlinks - it will be used via 'M-x rgrep':
  (setq grep-find-template
        "find <D> <X> \\( -type f -o -type l \\) <F> -exec grep <C> -r -nH -e <R> \\{\\} +"))

(use-package wgrep
  :config
  )

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> PRE CONFIGFURATION FOR CUSTOM.EL FILE
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(setq custom-file (expand-file-name "data/custom.el" user-emacs-directory))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> PROJECT.EL WITH FD BACKEND
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; Fast and idiomatic fd backend for project.el.
;;

(require 'project)
(require 'vc)
(require 'cl-lib)
(require 'seq)

;; User options

(defgroup project-fd nil
  "Improved project.el backend powered by fd."
  :group 'project)

(defcustom project-root-markers
  '(".gitignore" ".dir-locals.el" ".project")
  "Markers that indicate the root of a non-VC project."
  :type '(repeat string)
  :group 'project-fd)

(defcustom project-vc-extra-root-markers
  '(".gitignore" ".dir-locals.el" ".project")
  "Markers that reinforce identifying the VC project root."
  :type '(repeat string)
  :group 'project-fd)

(defcustom project-vc-ignores
  '(".ccls-cache/" ".git/")
  "Patterns excluded from fd results for VC projects."
  :type '(repeat string)
  :group 'project-fd)

(defcustom project-ignores
  '(".ccls-cache/" ".git/")
  "Patterns excluded from fd results in non-VC projects."
  :type '(repeat string)
  :group 'project-fd)

(defcustom project-build-dirs
  '("build/" "out/" "dist/" "target/")
  "Common build directories automatically excluded."
  :type '(repeat string)
  :group 'project-fd)

(defcustom project-fd-ignore-file ".gitignore"
  "File name used by fd backend to specify ignore rules.
If non-nil and exists in project root, fd will be called with
`--ignore-file` pointing to this file. Default is \".gitignore\"."
  :type '(choice (const :tag "Disabled" nil)
                 (string :tag "File name"))
  :group 'project-fd)

(defvar project-fd-debug nil
  "If non-nil, output project/fd debug logs.")

(defun project-fd--debug (fmt &rest args)
  "Log a debug message using FMT and ARGS when `project-fd-debug' is non-nil.
Prepends \"[project-fd] \" to the formatted message and sends it to
`message'.  Intended for internal debugging output."
  (when project-fd-debug
    (apply #'message (concat "[project-fd] " fmt) args)))

;; Helpers

(defun project-fd--marker-exists-p (dir marker)
  "Return t if MARKER exists inside DIR (follow symlinks)."
  (file-exists-p (expand-file-name marker (file-truename dir))))

(defun project-fd--dir-has-markers (dir markers)
  "Return non-nil if DIR contain one of MARKERS."
  (seq-some (lambda (m) (project-fd--marker-exists-p dir m))
            markers))

;; Project root finder

(defun project-fd--find-root (path)
  "Find project root starting from PATH. Return (TYPE . ROOT)."
  (let* ((path (file-name-as-directory (expand-file-name path)))
         ;; NOTE: vc-root-dir is slow — call *once*
         (vc-root (let ((default-directory path)) (vc-root-dir))))
    (project-fd--debug "Searching root from %s (vc=%s)" path vc-root)

    (catch 'found
      (while (not (equal path "/"))
        (project-fd--debug "Checking dir: %s" path)

        (let ((tru (file-truename path)))

          ;; --- VC project root ---
          (when (and vc-root
                     (equal tru (file-truename vc-root))
                     (project-fd--dir-has-markers path project-vc-extra-root-markers))
            (project-fd--debug "VC project root found: %s" path)
            (throw 'found (cons 'vc path)))

          ;; --- Local project markers ---
          (when (project-fd--dir-has-markers path project-root-markers)
            (project-fd--debug "Local project root found: %s" path)
            (throw 'found (cons 'local path)))

          ;; --- Transient markers (optional implementation) ---
          ;; (when (project-fd--dir-has-markers path project-transient-root-markers)
          ;;   (project-fd--debug "Transient project root found: %s" path)
          ;;   (throw 'found (cons 'transient path))))

          )
        ;; Go up
        (setq path (file-name-directory (directory-file-name path)))))))

(add-hook 'project-find-functions #'project-fd--find-root)

;; project-root methods

(cl-defmethod project-root ((project (head vc)))
  "Return root directory of VC PROJECT."
  (cdr project))

(cl-defmethod project-root ((project (head local)))
  "Return root directory of local PROJECT."
  (cdr project))

(cl-defmethod project-root ((project (head transient)))
  "Return root directory of transient PROJECT."
  (cdr project))

;; fd command builder — simplified and unified

(defun project-fd--make-fd-command (project root)
  "Return list of arguments for fd search in ROOT for PROJECT.
PROJECT is a project instance as returned by `project-current'.
ROOT is the directory in which the fd search should be performed."
  (let* ((is-vc (eq (car project) 'vc))
         (ignores (if is-vc project-vc-ignores project-ignores))
         (cmd '("fd" "--type" "f" "--hidden" "--strip-cwd-prefix" ".")))

    ;; Respect ignore file if enabled
    (when (and project-fd-ignore-file
               (project-fd--marker-exists-p root project-fd-ignore-file))
      (setq cmd (append cmd (list "--ignore-file" project-fd-ignore-file))))

    ;; Excludes from VC or non-VC sets
    (setq cmd
          (append cmd
                  (mapcan (lambda (p) (list "--exclude" p)) ignores)))

    ;; Exclude build directories
    (setq cmd
          (append cmd
                  (mapcan (lambda (p) (list "--exclude" p))
                          project-build-dirs)))

    (project-fd--debug "FD(%s) → %S" (car project) cmd)
    cmd))

;; fd-based project-files implementation

(defun project-fd-files (project &optional _dirs)
  "Return list of files in PROJECT using fd."
  (let ((root (project-root project)))
    (unless (executable-find "fd")
      (user-error "Program 'fd' not found"))

    (let* ((default-directory root)
           (cmd (project-fd--make-fd-command project root)))
      (project-fd--debug "Running fd in %s" root)
      (apply #'process-lines cmd))))

(cl-defmethod project-files ((project (head vc)) &optional dirs)
  "Return list of files in VC PROJECT using fd.
DIRS is ignored."
  (project-fd-files project dirs))

(cl-defmethod project-files ((project (head transient)) &optional dirs)
  "Return list of files in transient PROJECT using fd.
DIRS is ignored."
  (project-fd-files project dirs))

(cl-defmethod project-files ((project (head local)) &optional dirs)
  "Return list of files in local PROJECT using fd.
DIRS is ignored."
  (project-fd-files project dirs))

;; `project-find-dir' improved command

;;;###autoload
(defun cfg/project-find-dir ()
  "Start Dired in a directory inside the current project.
The current buffer's `default-directory' is available as part of
\"future history\"."
  (interactive)
  (let* ((project (project-current t))
         (root    (project-root project))
         (all-files (project-files project))
         (all-dirs (delete-dups
                    (delq nil
                          (mapcar (lambda (f)
                                    (let ((d (file-name-directory f)))
                                      (when (and d (file-directory-p d))
                                        (expand-file-name d root))))
                                  all-files))))
         (default (or (and default-directory
                           (project--find-default-from default-directory project))
                      root))
         (completion-ignore-case read-file-name-completion-ignore-case)
         (dir (if all-dirs
                  (project--read-file-name
                   project "Dired" all-dirs nil 'file-name-history default)
                root)))
    (dired dir)))

(defalias 'project-find-dir #'cfg/project-find-dir)

(setq project-switch-commands
      '((project-dired "dired" ?d)
        (project-find-dir "find-dir" ?D)
        (project-find-file "find-file" ?f)
        (project-find-regexp "find-regexp" ?r)
        (project-shell "shell" ?s)
        (project-eshell "eshell" ?e)))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> VCS/GIT
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;
;; Everything what is connected with Version Control Systems (core version).
;;

(setq version-control t)		; use version control
;; TODO : update path with <emacs-user-directory>
(setq vc-make-backup-files nil) 	; make backups file even when in version controlled dir
(setq vc-follow-symlinks t )		; don't ask for confirmation when opening symlinked file

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> DIRED
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; https://www.gnu.org/software/emacs/manual/html_node/emacs/Dired.html
;; https://www.gnu.org/software/emacs/manual/html_node/dired-x/index.html
;; http://xahlee.info/emacs/emacs/emacs_dired_tips.html
(use-package dired
  :functions
  (dired-sort-other
   dired-get-marked-files
   dired-get-filename
   dired-get-file-for-visit
   cfg/-file-path
   cfg/-directory-path
   cfg/-file-path-with-line
   cfg/-file-path-with-line-column)
  :config
  ;; "Make dired use the same buffer for viewing directory":
  (setq dired-kill-when-opening-new-dired-buffer t)
  (define-key dired-mode-map [remap dired-mouse-find-file-other-window] 'dired-find-file)

  ;; When you do copy files, emacs prompts for a target dir.
  ;; You can make emacs automatically suggest the target dir on the split pane.
  (setq dired-dwim-target t)

  (defvar list-of-dired-switches nil
    "List of ls switches for Dired to cycle among.")

  (defcustom list-of-dired-switches
    '("-l" "-la" "-lA" "-lA --group-directories-first")
    "List of ls switches for Dired to cycle among."
    :type '(repeat string))

  (defun cfg/cycle-dired-switches ()
    "Cycle through the list `list-of-dired-switches' of switches for ls."
    (interactive)
    (setq list-of-dired-switches
          (append (cdr list-of-dired-switches)
                  (list (car list-of-dired-switches))))
    (dired-sort-other (car list-of-dired-switches)))

  (defun cfg/chmod+x ()
    "Add executable permission (+x) to file(s) depending on context.
Cases:
1. Normal buffer visiting a file -> chmod +x that file.
2. Dired with marked files -> chmod +x all marked files.
3. Dired with no marked files -> chmod +x file at point."
    (interactive)
    (cond
     ;; Case 1: Normal buffer visiting a file
     ((and buffer-file-name (not (derived-mode-p 'dired-mode)))
      ;; Ensure file exists
      (if (file-exists-p buffer-file-name)
          (progn
            ;; Add executable bit
            (call-process "chmod" nil nil nil "+x" buffer-file-name)
            (message "Made file executable: %s" buffer-file-name))
        (message "File does not exist: %s" buffer-file-name)))

     ;; Case 2 & 3: Dired mode
     ((derived-mode-p 'dired-mode)
      ;; Get marked files, or fallback to file at point
      (let* ((files (dired-get-marked-files))
             (count (length files)))
        ;; If nothing marked, use file at point
        (when (= count 1)
          (let ((file-at-point (dired-get-filename nil t)))
            (when file-at-point
              (setq files (list file-at-point)))))

        ;; Apply chmod +x to all collected files
        (dolist (f files)
          (when (file-exists-p f)
            (call-process "chmod" nil nil nil "+x" f)))

        ;; Refresh dired buffer to show updated permissions
        (revert-buffer)

        (message "Made executable: %s"
                 (mapconcat #'identity files ", "))))

     ;; Fallback
     (t
      (message "No file to chmod +x."))))

  (defun cfg/show-file-name ()
    "Show the full path file name in the minibuffer."
    (interactive)
    (kill-new (buffer-file-name))
    (message (buffer-file-name)))

  (defun cfg/-directory-path ()
    "Retrieve the directory path of the current buffer.
If the buffer is not visiting a file, use the `list-buffers-directory' variable
as a fallback to display the directory, useful in buffers like the ones created
by `magit' and `dired'.
Returns:
- A string containing the directory path in case of success.
- nil in case the current buffer does not have a directory."
    (when-let (directory-name (if-let (file-name (buffer-file-name))
                                  (file-name-directory file-name)
                                list-buffers-directory))
      (file-truename directory-name)))

  (defun cfg/-file-path ()
    "Retrieve the file path of the current buffer.
Returns:
- A string containing the file path in case of success.
- nil in case the current buffer does not have a directory."
    (when-let (file-path (buffer-file-name))
      (file-truename file-path)))

  (defun cfg/-file-path-with-line ()
    "Retrieve the file path of the current buffer, including line number.
Returns:
- A string containing the file path in case of success.
- nil in case the current buffer does not have a directory."
    (when-let (file-path (cfg/-file-path))
      (concat file-path ":" (number-to-string (line-number-at-pos)))))

  (defun cfg/-file-path-with-line-column ()
    "Retrieve the file path of the current buffer, including line and column number.
Returns:
- A string containing the file path in case of success.
- nil in case the current buffer does not have a directory."
    (when-let (file-path (cfg/-file-path-with-line))
      (concat
       file-path
       ":"
       (number-to-string
        (if (and (boundp 'mode-line-position-column-format)
                 (string-match-p "%C"
                                 (format-mode-line
                                  mode-line-position-column-format)))
            ;; one-based
            (1+ (current-column))
          ;; zero-based (default)
          (current-column))))))

  (defun cfg/copy-directory-path ()
    "Copy and show the directory path of the current buffer.
If the buffer is not visiting a file, use the `list-buffers-directory'
variable as a fallback to display the directory, useful in buffers like the
ones created by `magit' and `dired'."
    (interactive)
    (if-let (directory-path (cfg/-directory-path))
        (progn
          (kill-new directory-path)
          (message "%s" directory-path))
      (message "WARNING: Current buffer does not have a directory!")))

  (defun cfg/copy-file-path ()
    "Copy and show the file path of the current buffer."
    (interactive)
    (if-let (file-path (cfg/-file-path))
        (progn
          (kill-new file-path)
          (message "%s" file-path))
      (message "WARNING: Current buffer is not attached to a file!")))

  (defun cfg/copy-file-name ()
    "Copy and show the file name of the current buffer."
    (interactive)
    (if-let (file-name (file-name-nondirectory (cfg/-file-path)))
        (progn
          (kill-new file-name)
          (message "%s" file-name))
      (message "WARNING: Current buffer is not attached to a file!")))

  (defun cfg/copy-buffer-name ()
    "Copy and show the name of the current buffer."
    (interactive)
    (kill-new (buffer-name))
    (message "%s" (buffer-name)))

  (defun cfg/copy-file-name-base ()
    "Copy and show the file name without its final extension of the current buffer."
    (interactive)
    (if-let (file-name (file-name-base (cfg/-file-path)))
        (progn
          (kill-new file-name)
          (message "%s" file-name))
      (message "WARNING: Current buffer is not attached to a file!")))

  (defun cfg/copy-file-path-with-line ()
    "Copy and show the file path of the current buffer, including line number."
    (interactive)
    (if-let (file-path (cfg/-file-path-with-line))
        (progn
          (kill-new file-path)
          (message "%s" file-path))
      (message "WARNING: Current buffer is not attached to a file!")))

  (defun cfg/copy-file-path-with-line-column ()
    "Copy and display the file path of the current buffer with line and column.
This respects the variable `column-number-indicator-zero-based'."
    (interactive)
    (if-let (file-path (cfg/-file-path-with-line-column))
        (progn
          (kill-new file-path)
          (message "%s" file-path))
      (message "WARNING: Current buffer is not attached to a file!")))

  (defun cfg/open-with (arg)
    "Open visited file in default external program.
When in Dired mode, open file under the cursor.
With a prefix ARG always prompt for command to use."
    (interactive "P")
    (let* ((current-file-name
            (if (derived-mode-p 'dired-mode)
                (dired-get-file-for-visit)
              buffer-file-name))
           (open (pcase system-type
                   (`darwin "open")
                   ((or `gnu `gnu/linux `gnu/kfreebsd) "xdg-open")))
           (program (if (or arg (not open))
                        (read-shell-command "Open current file with: ")
                      open)))
      (call-process program nil 0 nil current-file-name))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> TRAMP AND SUDO
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; https://www.gnu.org/software/tramp/tramp-emacs.html
(use-package tramp
  :init
  ;; more examples for tramp-parse : https://github.com/abo-abo/swiper/issues/59
  (defvar my-tramp-ssh-completions
    '((tramp-parse-sconfig "~/.ssh/ssh_config")
      (tramp-parse-shosts "~/.ssh/known_hosts"))
    "Completion sources for TRAMP SSH methods.")
  :config

  (dolist (method '("ssh" "sshx" "scp" "scpx" "scpc" "rsync" "sftp"))
    (tramp-set-completion-function method my-tramp-ssh-completions))

  ;; sudo via tramp:

  (defun cfg/sudo-edit (&optional arg)
    "Edit buffer or file as sudo user.
With prefix ARG, prompt for file to visit."
    (interactive "P")
    (let ((fname (if (or arg (not buffer-file-name))
                     (read-file-name "File: ")
                   buffer-file-name)))
      (find-file
       (if (tramp-tramp-file-p fname)
           ;; remote:
           (concat fname "|sudo:root@"
                   (tramp-file-name-host
                    (tramp-dissect-file-name fname))
                   ":")
         ;; local:
         (concat "/sudo:root@localhost:" fname)))))

  (defun cfg/sudired ()
    "Open current directory via sudo and dired."
    (interactive)
    (require 'tramp)
    (let ((dir (expand-file-name default-directory)))
      (if (string-match "^/sudo:" dir)
          (user-error "Already in sudo")
        (dired (concat "/sudo::" dir))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> ORG-MODE
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;;
;; old ISSUE - force install GNU ELPA version (and ignore built-in pkg):
;; https://github.com/jwiegley/use-package/issues/955
;; ^^ Remember to put it high in your config file so Emacs doesn't load the built-in org-mode first, otherwise you might get weird stuff like (void-function org-assert-version).

;; New options since Emacs 29+++
(use-package org
  :pin gnu ;; gnu must be there, other versions are buggy!
  :custom
  (org-latex-compiler "xelatex")
  (org-latex-pdf-process
   '("latexmk -xelatex -interaction=nonstopmode -output-directory=%o %f"))
  :config

  (add-hook 'org-mode-hook
            (lambda ()
              (visual-line-mode)))

  ;; Please create correct "lo-org.el" file inside ~/.emacs.d/data/local/lo-org.el (or other emacs dir)
  ;; And add below variables inside this file:
  ;; (setq org-agenda-files ...

  ;; if true, load additional variables for org-mode
  ;; if false, then message with "WARNING" will appear during initialization of org-mode:
  (if (file-readable-p (expand-file-name "data/local/lo-org.el" user-emacs-directory))
      (require 'lo-org)
    (message "WARNING! File data/local/lo-org.el inside your emacs.d is not readable (or not exist)! Please create it and add correct org-mode options!"))

  (setq org-babel-default-header-args
        (assq-delete-all :tangle org-babel-default-header-args)))

(use-package org-compat
  :after org
  :ensure nil)

(use-package ox-latex
  :after org
  :ensure nil)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> IRC and rcirc
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; EmacsWiki: https://www.emacswiki.org/emacs/rcirc
;; https://www.gnu.org/software/emacs/manual/html_mono/rcirc.html
(use-package rcirc
  :functions
  (rcirc-buffer-process
   rcirc-channel-p)
  :defer t
  :config

  (defun cfg/rcirc-rename-buffer-as-chan ()
    "Rename the current rcirc buffer to the channel name when connected.
If the buffer is associated with an active rcirc process and the
current target is a channel, rename the buffer to match that channel."
    (when (and (rcirc-buffer-process)
               (eq (process-status (rcirc-buffer-process)) 'open))
      (when (rcirc-channel-p rcirc-target)
        (rename-buffer rcirc-target))))

  ;; Dynamically set fill-column at redisplay time:
  ;; Source: https://www.emacswiki.org/emacs/rcircAutoFillColumn
  (defvar rcirc-dynamic-fill-column-margin 3
    "Safety margin used to calculate fill-column depending on window-width")

  (defun cfg/rcirc-dynamic-fill-column-window (window &optional margin)
    "Dynamically get window's width and adjust fill-column accordingly"
    (with-current-buffer (window-buffer window)
      (when (eq major-mode 'rcirc-mode)
        (setq fill-column
	          (- (window-width window)
	             (or margin rcirc-dynamic-fill-column-margin))))))

  (defun cfg/rcirc-dynamic-fill-column (frame)
    "Dynamically tune fill-column for a frame's windows at redisplay time"
    (walk-windows 'cfg/rcirc-dynamic-fill-column-window 'no-minibuf frame))

  ;; Please create correct "lo-irc.el" file inside ~/.emacs.d/data/local/lo-irc.el
  ;; And add below variables inside this file:
  ;; (setq rcirc-server-alist ...
  ;; (setq rcirc-authinfo ...

  ;; if true, load additional variables for rcirc
  ;; if false, then message with "WARNING" will appear during initialization of rcirc:
  (if (file-readable-p (expand-file-name "data/local/lo-irc.el" user-emacs-directory))
      (require 'lo-irc)
    (message "WARNING! File data/local/lo-irc.el inside your emacs.d is not readable (or not exist)! Please create it and add correct rcirc options!"))

  (add-to-list 'window-size-change-functions 'cfg/rcirc-dynamic-fill-column)
  (setq rcirc-prompt "»» ")
  (setq rcirc-time-format "%H:%M ")
  (setq rcirc-fill-flag nil)
  (add-hook 'rcirc-mode-hook 'turn-on-visual-line-mode)
  (add-hook 'rcirc-mode-hook 'cfg/rcirc-rename-buffer-as-chan)
  (add-hook 'rcirc-mode-hook 'rcirc-omit-mode)
  (evil-set-initial-state 'rcirc-mode 'insert)
  (setq rcirc-omit-responses '("JOIN" "PART" "QUIT" "NICK" "MODE"))) ;; you can add "AWAY"

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> MAN AND HELP-MODE
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun cfg/show-major-mode ()
  "Display the current major mode in the minibuffer."
  (interactive)
  (message "Current major mode: %s" major-mode))

(use-package help-mode
  :config
  )

(use-package man
  :config
  )

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> FLYSPELL
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Dependencies for flyspell: *aspell* dictionaries
;; For example - Arch Linux packages: aspell-en aspell-pl
(use-package flyspell
  :init
  :config
  (setq flyspell-default-dictionary "english"))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> DOC-VIEW AND IMAGE MODE
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package doc-view
  :config
  (setq doc-view-resolution 150)
  (setq doc-view-scale-internally nil))

(use-package image-mode
  :config
  )

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> HYPERLINKS AND WEB BROWSERS
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(setq browse-url-browser-function 'browse-url-generic)
(setq browse-url-generic-program "brave") ;; default browser: firefox or brave

;; https://www.gnu.org/software/emacs/manual/html_node/emacs/Goto-Address-mode.html
(global-goto-address-mode)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> ABBREVS AND TEMPO
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Abbrevs should be loaded AFTER any prog- mode (bcz will overwrite existing abbrev table)
;; http://xahlee.info/emacs/emacs/elisp_abbrev_hook.html
;; https://www.gnu.org/software/emacs/manual/html_node/emacs/Abbrevs.html
(use-package abbrev
  :config

  ;; This file should be used for private abbrevs:
  (setq abbrev-file-name (expand-file-name "data/abbrev_defs" user-emacs-directory))
  (setq save-abbrevs t)
  (setq-default abbrev-mode t)
  (setq save-abbrevs 'silently)

  ;; If the user has a file of abbrevs, read it (unless -batch):
  (when (and (not noninteractive)
	         (file-exists-p abbrev-file-name)
	         (file-readable-p abbrev-file-name))
    (progn
      (require 'at-abbrev_defs) ;; main file with abbrev defs
      (require 'at-long-lines) ;; defs with long lines
      ;; This file should be used for private abbrevs:
      (quietly-read-abbrev-file abbrev-file-name)))

  (defun cfg/expand-abbrev ()
    "Try to expand abbrev at point.
If no expansion, prompt to select from the current mode's abbrev table."
    (interactive)
    (if (expand-abbrev)
        (message "Abbrev expanded.")
      (let* ((abbrev-table-symbol (intern (concat (symbol-name major-mode) "-abbrev-table")))
	         (abbrev-table (and (boundp abbrev-table-symbol) (symbol-value abbrev-table-symbol))))
        (if abbrev-table
	        (let* ((abbrev (completing-read "Select abbrev: " abbrev-table))
		           (expansion (abbrev-expansion abbrev abbrev-table)))
	          (when expansion
	            ;; Slightly dangerous, but should work - delete from beginning of line to point and insert abbrev:
	            (delete-region (line-beginning-position) (point))
	            (insert expansion)))
	      (message "No abbrev found."))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;;; -> ADDITIONAL LOCAL INIT ELISP
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; if true and dedicated file exists, load additional init.el
(if (file-readable-p
     (expand-file-name "data/local/lo-init.el" user-emacs-directory))
    (require 'lo-init))

(provide 'init_core)
;;; init_core.el ends here
