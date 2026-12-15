;;; initfile --- Summary -*- mode: emacs-lisp; lexical-binding: t; -*-

;;; Commentary:

;; Works on Emacs 28.1 and newer (tested up to 31.1).
;; Uses builtin package.el and use-package.
;;
;; To install, simply symlink or add the following to ~/.emacs:
;;
;; ;;; Load generic version
;; (load "~/dotfiles/.emacs")

;;; Code:

;; set garbage collector threshold to 20MB during startup, considerably speeding up emacs
(setq gc-cons-threshold (* 20 1024 1024))
(add-hook 'after-init-hook (lambda () (setq gc-cons-threshold (* 2 1024 1024))))

;; skip file name handlers when loading .el files during the startup, speeding it up
;; note: assumes startup loads no compressed .el.gz files.
(defvar my/file-name-handler-alist file-name-handler-alist)
(setq file-name-handler-alist nil)
(add-hook 'after-init-hook
          ;; merge and restore just before files named on the command line are visited
          (lambda ()
            (setq file-name-handler-alist
                  (delete-dups (append file-name-handler-alist my/file-name-handler-alist))))
          100)


;; setup a cozy welcome screen
(setq inhibit-startup-message t)        ; No startup message in minibuffer
(setq initial-major-mode 'fundamental-mode)
(setq initial-scratch-message
      (format "%s\nconfig: %s"
              (replace-regexp-in-string "\n" "" (emacs-version))
              (abbreviate-file-name (or load-file-name buffer-file-name))))

;; for python-ts-mode
(defface font-lock-my-argument-use-face
  '((default :inherit italic))
  "Face for use of keyword arguments."
  :group 'font-lock-faces)

(when (> (display-color-cells) 16)
  (cond
   ((>= emacs-major-version 30)         ; modus-themes 4.4.0
    (require-theme 'modus-themes)

    (setq modus-vivendi-palette-overrides
          '(;; less contrast fg/bg
            (bg-main "#050505")
            (fg-main "#f0f0f0")
            ;; subtler hl-line
            (bg-hl-line "#0f1829"))
          modus-operandi-palette-overrides
          '(;; less contrast fg/bg
            (bg-main "#fafafa")
            (fg-main "#0f0f0f")
            ;; subtler hl-line
            (bg-hl-line "#eaf5fc")))

    (setq modus-themes-common-palette-overrides
          '(;; darker fringe
            (fringe bg-inactive)
            ;; borderless mode-line
            (border-mode-line-active unspecified)
            (border-mode-line-inactive unspecified)
            ;; accented mode-line
            (bg-mode-line-active bg-blue-subtle)
            ;; comments and strings
            (comment yellow-cooler)
            (string green-cooler)
            (docstring green-faint)
            ;; region
            (bg-region bg-lavender)
            (fg-region unspecified)
            ;; easy to spot cursor
            (cursor magenta-intense)
	    ;; minibuffer prompts
	    (fg-prompt cyan-intense)
	    ;(bg-prompt bg-cyan-subtle)
	    ;; org-mode headers
	    (fg-heading-1 rainbow-1)
	    (fg-heading-2 rainbow-2)
	    (fg-heading-3 rainbow-3)
	    (fg-heading-4 rainbow-4)
	    (fg-heading-5 rainbow-5)
	    (fg-heading-6 rainbow-6)
	    (fg-heading-7 rainbow-7)
	    (fg-heading-8 rainbow-8)
	    ))

    ;; https://protesilaos.com/emacs/modus-themes-changelog (see 4.0.0)
    (setq modus-themes-bold-constructs nil
          modus-themes-italic-constructs t
          modus-themes-completions '((matches . (extrabold))
                                     (selection . (semibold italic)))
          ;; org-mode headers heights (color comes from fg-heading-N overrides above)
          modus-themes-headings '((1 . (1.6))
                                  (2 . (1.4))
                                  (3 . (1.2))
                                  (4 . (1.1))
                                  (t . t))
    )

    (defun my/modus-themes-custom-faces (&rest _)
      ;; Override and define some faces
      (modus-themes-with-colors
         (face-spec-set 'font-lock-my-argument-use-face `((,c :foreground ,cyan-faint)))
         (face-spec-set 'font-lock-function-call-face `((,c :foreground ,magenta-faint)))
         (face-spec-set 'font-lock-variable-use-face `((,c :foreground ,fg-main)))
         (face-spec-set 'font-lock-property-use-face `((,c :foreground ,cyan-warmer)))
         (face-spec-set 'font-lock-bracket-face `((,c :foreground ,fg-mode-line-active)))
         (face-spec-set 'font-lock-number-face `((,c :foreground ,yellow-warmer)))))

    (add-hook 'modus-themes-after-load-theme-hook #'my/modus-themes-custom-faces)
    (modus-themes-load-theme 'modus-vivendi))
   (t                                   ; Emacs 28-29: older modus-themes API (3.0.0)
    (require-theme 'modus-themes)

    ;; tone down the contrast between fg and bg
    (setq modus-themes-vivendi-color-overrides
          '((bg-main . "#050505") (fg-main . "#f0f0f0") (fg-max . "#ffffff"))
          modus-themes-operandi-color-overrides
          '((bg-main . "#fafafa") (fg-main . "#0f0f0f") (fg-max . "#000000")))

    (setq modus-themes-tabs-accented t
          modus-themes-fringes 'subtle
          modus-themes-mode-line '(borderless accented)
          modus-themes-hl-line '()
          modus-themes-prompts '(intense)
          modus-themes-bold-constructs nil
          modus-themes-italic-constructs t
          modus-themes-syntax '(yellow-comments green-strings)
          modus-themes-paren-match '(bold intense)
          modus-themes-region '(bg-only)
          modus-themes-completions '(opinionated)
          modus-themes-box-buttons '(0.9)
          ;; org-mode
          modus-themes-headings '((t . (rainbow)))
          modus-themes-scale-headings t
          modus-themes-org-blocks 'gray-background)

    (defun my/modus-themes-custom-faces ()
      ;; Override and define faces
      (modus-themes-with-colors
        (custom-set-faces
         `(font-lock-my-argument-use-face ((,class :foreground ,green-alt-other-faint)))
         `(font-lock-function-call-face ((,class :foreground ,magenta-faint)))
         `(font-lock-variable-use-face ((,class :foreground ,fg-main)))
         `(font-lock-property-use-face ((,class :foreground ,cyan-alt-faint)))
         `(font-lock-bracket-face ((,class :foreground ,(modus-themes-color 'fg-max))))
         `(font-lock-number-face ((,class :foreground ,yellow-alt))) ; yellow-faint?
         )))
    (add-hook 'modus-themes-after-load-theme-hook #'my/modus-themes-custom-faces)

    (modus-themes-load-vivendi))))

;; setup package repos for M-x package-*
(require 'package)
(add-to-list 'package-archives '("melpa" . "https://melpa.org/packages/") t)
(setq package-archive-priorities '(("gnu" . 5) ; default gnu elpa
                                   ("melpa" . 0)))
;; ivy 0.15.1 (latest release) breaks on Emacs 31: it passes a nil predicate to `cl-remove-if-not'
;; (e.g. eglot's code-action menu fails with "void-function nil").  Fixed upstream in swiper commit
;; 631df3f6; use MELPA's snapshot builds until a release after 0.15.1, then remove this.
(when (>= emacs-major-version 31)
  (dolist (pkg '(ivy counsel swiper))
    (add-to-list 'package-pinned-packages (cons pkg "melpa"))))
;;(package-install-selected-packages)

;;; Bootstrap use-package
(when (< emacs-major-version 29)
  (unless (package-installed-p 'use-package)
    (package-refresh-contents)
    (package-install 'use-package)))
(setq use-package-verbose t)            ; log package loading times

(eval-when-compile
  (require 'use-package))
(unless (package-installed-p 'diminish)
  (package-install 'diminish))

(setq use-package-compute-statistics t) ; view the statistical report using `use-package-report'

;;; fix exec-path when windowed
(when (memq window-system '(mac ns x))
  (use-package exec-path-from-shell :ensure t
    :config
    (setq exec-path-from-shell-arguments (delete "-i" exec-path-from-shell-arguments))
    (exec-path-from-shell-initialize)))

;;; usual tweaks
(setq ring-bell-function 'ignore)                    ; NO stupid bell sound
(if (functionp 'scroll-bar-mode)(scroll-bar-mode -1)); No scrollbar
(if (functionp 'tool-bar-mode)(tool-bar-mode -1))    ; No toolbar
(unless (and (display-graphic-p) (eq system-type 'darwin)); No menubar except for graphical on
  (menu-bar-mode -1))                                     ; mac where it doesn't waste space
(fset 'yes-or-no-p 'y-or-n-p)                        ; 'y/n' instead of 'yes/no'
(setq line-number-mode t)                            ; Line number in modeline
(setq column-number-mode t)                          ; Column number in modeline
(unless (display-graphic-p) (size-indication-mode t)); Show size of file in modeline
(setq font-lock-maximum-decoration t)                ; Unleash a rainbow of colors
(setq diff-font-lock-prettify t)                     ; Prettier diff-mode
(global-font-lock-mode t)                            ; Enable colors
(show-paren-mode t)                                  ; Highlight matching paren
(auto-image-file-mode t)                             ; Open images NOT in raw data
(setq scroll-step 1)                                 ; Scroll smoothly when moving the cursor
(setq next-screen-context-lines 3)                   ; Page up/down keep 3 lines
(setq mouse-yank-at-point t)                         ; Mouse paste on text pointer
(setq scroll-preserve-screen-position t)             ; Page up/down preserve point on screen
(setq fast-but-imprecise-scrolling t)                ; Accelerate scrolling over unfontified regions
(setq kill-whole-line t)                             ; Cut whole line when point is at col0
(delete-selection-mode t)                            ; Overwrite region selected
(setq uniquify-buffer-name-style 'forward)           ; Add parent dirs to buffer names when ambiguous
(set-default 'indicate-empty-lines t)                ; Mark end of file lines in fringe
(set-default 'indicate-buffer-boundaries 'left)      ; Mark buffer boundaries in fringe
(setq create-lockfiles nil)                          ; Do not create .#lock files
(setq make-backup-files nil)                         ; Do not create backup~ files
(setq delete-old-versions t)                         ; Silently delete old backup~ files
(setq delete-auto-save-files t)                      ; Delete #autosave# files on save
;;(global-auto-revert-mode t)                        ; Auto reload files when modified
;;(dynamic-completion-mode t)
(setq compilation-scroll-output 'first-error)        ; Compile output auto-scroll up to an error
(setq-default enable-remote-dir-locals t)            ; Tramp handles dir-local files
(setq-default tab-width 4)                           ; Tabs are 4 chars wide
(setq-default indent-tabs-mode nil)                  ; Use spaces for indentation
(setq x-stretch-cursor t)                            ; Draw cursor as wide as the glyph under point
(setq auto-window-vscroll nil)                       ; Workaround performance issues with next-line
(global-so-long-mode 1)                              ; Mitigate slowness due to very long lines
(when (display-graphic-p) (setq confirm-kill-emacs 'y-or-n-p)); Prevent quitting by accident

; do not activate the mark when using C-x C-x
(when (>= emacs-major-version 31)
  (setopt exchange-point-and-mark-highlight-region nil))

;; forbid moving point into read-only part of the prompt
(setq minibuffer-prompt-properties '(read-only t cursor-intangible t face minibuffer-prompt))
(add-hook 'minibuffer-setup-hook #'cursor-intangible-mode)

;; clickable URLs
(add-hook 'text-mode-hook 'goto-address-mode)
(add-hook 'prog-mode-hook 'goto-address-prog-mode)
(add-hook 'conf-mode-hook 'goto-address-prog-mode)

;; show line numbers
(add-hook 'text-mode-hook 'display-line-numbers-mode)
(add-hook 'prog-mode-hook 'display-line-numbers-mode)
(add-hook 'conf-mode-hook 'display-line-numbers-mode)

;; show trailing whitespaces (source code only)
(add-hook 'prog-mode-hook (lambda () (interactive) (setq show-trailing-whitespace 1)))

;; delete trailing whitespaces on save (source code only)
(add-hook 'before-save-hook (lambda() (when (derived-mode-p 'prog-mode)
                                        (delete-trailing-whitespace))))

;; M-w and C-w with no active region copy and kill the current line
(defadvice kill-ring-save (before slick-copy activate compile)
  "When called interactively with no active region, copy a single line instead."
  (interactive
   (if mark-active (list (region-beginning) (region-end))
     (list (line-beginning-position)
           (line-beginning-position 2)))))

(defadvice kill-region (before slick-cut activate compile)
  "When called interactively with no active region, kill a single line instead."
  (interactive
   (if mark-active (list (region-beginning) (region-end))
     (list (line-beginning-position)
           (line-beginning-position 2)))))

;; frame title
(setq frame-title-format '("%b" (buffer-file-name ": %f") " [" (:eval mode-name) "]"))

;; nerd-icons -- icons for doom-modeline, magit and others
;; Once per machine: M-x nerd-icons-install-fonts (installs Symbols Nerd Font Mono)
(when (display-graphic-p)
  (use-package nerd-icons :ensure t :defer t))

;; doom-modeline -- Neat modeline
(when (display-graphic-p)
  (use-package doom-modeline :ensure t :defer t
    :hook (after-init . doom-modeline-mode)
    :custom
    (doom-modeline-buffer-encoding :nondefault)
    (doom-modeline-vcs-max-length 18)
    ;(doom-modeline-buffer-file-name-style 'truncate-upto-project)
    (doom-modeline-hud t)                 ; show buffer position/size as a scrollbar/minimap in the left-most part of the modeline
    (doom-modeline-bar-width 8)           ; make the bar same size as the fringe
    (doom-modeline-percent-position nil)  ; redundant with the hud
    (doom-modeline-irc nil)))

;; pixel-scroll-precision -- Smooth scrolling
(when (and (>= emacs-major-version 29) (display-graphic-p))
  (use-package pixel-scroll :ensure nil
    :init (pixel-scroll-precision-mode 1)
    ;; unbind page up/down - otherwise they do not work in ivy
    :bind (:map pixel-scroll-precision-mode-map (("<prior>" . nil)
                                                 ("<next>" . nil)))))

;; ultra-scroll -- Butter smooth scrolling
(when (and (>= emacs-major-version 29) (display-graphic-p) (memq window-system '(mac ns x)))
  (use-package ultra-scroll :ensure t
    :init
    (setq scroll-conservatively 101 ; important !
          scroll-margin 3
          ultra-scroll-throttle-mode-line t) ; cache the (doom-)modeline while scrolling, refresh every 0.25s
    :config
    (ultra-scroll-mode 1)))

;;; hl-line -- Highlight current line everywhere
(use-package hl-line :ensure nil
  :if (> (display-color-cells) 16)
  :init (global-hl-line-mode))

;;; windmove -- [M-arrows]/[M-S-arrows] to move/swap buffer in direction
(use-package windmove :ensure nil
  :bind (("M-<up>" . windmove-up)
         ("M-<down>" . windmove-down)
         ("M-<left>" . windmove-left)
         ("M-<right>" . windmove-right)
         ("M-S-<up>" . windmove-swap-states-up)
         ("M-S-<down>" . windmove-swap-states-down)
         ("M-S-<left>" . windmove-swap-states-left)
         ("M-S-<right>" . windmove-swap-states-right)))

;;; ivy -- interactive completion for most things
(use-package ivy :ensure t
  :diminish ivy-mode
  :commands ivy-completing-read
  :init ; this was extracted from ivy-mode function to allow lazy-loading
  (setq completing-read-function 'ivy-completing-read)
  :config
  (use-package flx :ensure t)        ; automatically used for ivy--regex-fuzzy
  (ivy-mode 1)                       ; properly enable ivy everywhere
  (setq ivy-use-virtual-buffers t)   ; add recent buffers when switching buffers
  (setq ivy-count-format "(%d/%d) ") ; display number of matches in prompt
  (setq ivy-initial-inputs-alist nil)
  ;; somewhat hide rarely used buffers
  (add-to-list 'ivy-ignore-buffers "^\\*")
  (add-to-list 'ivy-ignore-buffers "^[tT][aA][gG][sS]$")
  :bind (([remap switch-to-buffer] . ivy-switch-buffer)
         ([remap switch-to-buffer-other-window] . ivy-switch-buffer-other-window)))

;; display additional information for completion items (ie: switch-buffer shows major-modes)
(use-package ivy-rich :ensure t :defer t
  :after ivy
  :custom
  (ivy-virtual-abbreviate 'full)
  (ivy-rich-switch-buffer-align-virtual-buffer t)
  (ivy-rich-path-style 'abbrev)
  :config
  (ivy-rich-mode 1))

;; even better completion for some functions powered by ivy
(use-package counsel :ensure t
  :config
  (use-package smex :ensure t)       ; automatically used for counsel-M-x
  (ivy-rich-reload)                  ; ensure ivy-rich also applies to counsel functions
  ;; use fuzzy flx matching by default for M-x
  (add-to-list 'ivy-re-builders-alist '(counsel-M-x . ivy--regex-fuzzy))
  (add-to-list 'ivy-re-builders-alist '(counsel-git . ivy--regex-fuzzy))
  :bind (("M-x" . counsel-M-x)
         ("C-x C-f" . counsel-find-file)
         ("C-h f" . counsel-describe-function)
         ("C-h v" . counsel-describe-variable)
         ("C-h S" . counsel-info-lookup-symbol)
         ("C-c g" . counsel-git)
         ("C-c j" . counsel-git-grep)
         ("C-c J" . counsel-rg)
         ("C-c i" . counsel-imenu)
         ("M-y" . counsel-yank-pop)))

;; incremental search powered by ivy
(use-package swiper :ensure t
  :bind (("C-s" . swiper)
         ("C-r" . swiper)))

;;; tooltips for currently entered command (prefix)
(use-package which-key :ensure t
  :diminish ""
  :config (which-key-mode)
  :custom
  (which-key-add-column-padding 1)
  (which-key-idle-secondary-delay 0))

;;; expand region semantically around cursor
(use-package expand-region :ensure t
  :bind ("C-=" . er/expand-region))

;;; projectile
(use-package projectile :ensure t :defer t
  :config
  ;; delay loaded until we visit a non virtual buffer
  ;; we manually call projectile's find-file hook otherwise the first real file visited would have incorrect modeline
  ;; TODO more correct way to do this?
  (defun my-projectile-find-file-hook-first-time ()
    (projectile-mode +1)
    (projectile-find-file-hook-function)
    (remove-hook 'find-file-hook 'my-projectile-find-file-hook-first-time)
    (remove-hook 'dired-mode-hook 'my-projectile-find-file-hook-first-time))
  :custom
  (projectile-completion-system 'ivy)
  (projectile-mode-line-prefix " P")
  :hook ((find-file . my-projectile-find-file-hook-first-time)
         (dired-mode . my-projectile-find-file-hook-first-time))
  :bind (:map projectile-mode-map ("C-c p" . projectile-command-map)))

;;; dired -- file manager
(use-package dired :ensure nil :defer t
  :custom
  (dired-dwim-target t)                          ; copy/rename into the other dired window by default
  (dired-kill-when-opening-new-dired-buffer t)   ; reuse one dired buffer while navigating
  :hook (dired-mode . dired-hide-details-mode))  ; ( toggles the details
(when (display-graphic-p)
  (use-package nerd-icons-dired :ensure t :defer t
    :hook (dired-mode . nerd-icons-dired-mode)))

;;; magit -- Git interface
(use-package magit :ensure t :defer t
  :config
  (setq magit-completing-read-function 'ivy-completing-read)
  :custom
  ;; file icons in status/diff buffers in graphical frames (nerd-icons is declared above)
  (magit-format-file-function (if (display-graphic-p)
                                  #'magit-format-file-nerd-icons
                                #'magit-format-file-default))
  :bind ("C-x g" . magit-status))

;;; treemacs -- sidebar tree layout file explorer
(use-package treemacs :defer t
  :config
  ;; The default width and height of the icons is 22 pixels. If you are
  ;; using a Hi-DPI display, uncomment this to double the icon size.
  ;(treemacs-resize-icons 44)
  (treemacs-git-commit-diff-mode t)
  (when treemacs-python-executable
    (treemacs-git-commit-diff-mode t))

  (pcase (cons (not (null (executable-find "git")))
               (not (null treemacs-python-executable)))
    (`(t . t) (treemacs-git-mode 'deferred))
    (`(t . _) (treemacs-git-mode 'simple)))
  :custom (treemacs-fringe-indicator-mode 'only-when-focused))
(use-package treemacs-projectile :after (treemacs projectile))
(use-package treemacs-magit :after (treemacs magit))

;;; .editorconfig support
(use-package editorconfig :ensure t :defer t
  :diminish ""
  :init
  ;; delay loaded until we visit a non virtual buffer
  (add-hook 'prog-mode-hook (lambda () (when buffer-file-name (editorconfig-mode 1))))
  (add-hook 'text-mode-hook (lambda () (when buffer-file-name (editorconfig-mode 1)))))

;;; Browse on web UI
(use-package browse-at-remote :ensure t :defer t
  :custom (browse-at-remote-add-line-number-if-no-region-selected nil)
  :bind (("M-g r" . browse-at-remote)
         ("M-g R" . browse-at-remote-kill)))

;;; Make the file executable using sh-set-shell or executable-set-magic
(use-package executable :ensure nil :defer t
  :custom (executable-prefix-env t))

;;; Jenkinsfile files support
(use-package groovy-mode :ensure t :defer t)

;;; Dockerfile files support
(use-package dockerfile-mode :ensure t :defer t)

;;; .git{ignore,config,attributes} files support
(use-package git-modes :ensure t :defer t
  :mode ("/CODEOWNERS\\'" . gitignore-mode))

;;; CMakeLists.txt files support
(use-package cmake-mode :defer t)

;;; Markdown files support
(use-package markdown-mode :ensure t :defer t
  :custom
  (markdown-enable-wiki-links t)
  (markdown-italic-underscore t)
  (markdown-asymmetric-header t)
  (markdown-fontify-code-blocks-natively t))

;;; Flycheck everything
(use-package flycheck :ensure t
  :init
  (global-flycheck-mode))

;;; show ansi colors in compile buffers
(use-package ansi-color :ensure nil
  :hook (compilation-filter . ansi-color-compilation-filter))

;;; Company completion menu for everything
(use-package company :ensure t
  :diminish ""
  :init
  (global-company-mode t)
  :config
  (when (display-graphic-p) (company-quickhelp-mode 1))
  :bind ("M-p" . company-complete-common)
  :custom
  (company-tooltip-align-annotations t)
  (company-minimum-prefix-length 2)
  (company-idle-delay 0.2))
(when (display-graphic-p)
  (use-package company-quickhelp :ensure t :defer t))

;; Treesitter
(when (>= emacs-major-version 31) (customize-set-variable 'treesit-enabled-modes t))

;;; eglot - M-x eglot to start
(when (>= emacs-major-version 29)
  (use-package eglot :ensure nil
    :config
    ;; Don't watch dependencies outside the project
    ;; Suggested by eglot's maintainer for large Python projects (joaotavora/eglot#1568).
    (setq eglot-watch-files-outside-project-root nil)
    ;; kqueue (macos) refuses watches beyond a few hundred fds
    (when (eq system-type 'darwin) (setq eglot-max-file-watches 900))
    :custom
    (eglot-autoshutdown t)                  ; stop the server when its last buffer closes
    (eglot-events-buffer-config '(:size 0 :format full)) ; no JSON-RPC log (faster); set :size back to 2000000 to debug
    :bind (:map eglot-mode-map
                ("C-c l a" . eglot-code-actions)
                ("C-c l o" . eglot-code-action-organize-imports)
                ("C-c l r" . eglot-rename)
                ("C-c l f" . eglot-format)
                ("C-c l d" . eglot-find-declaration)
                ("C-c l i" . eglot-find-implementation)
                ("C-c l t" . eglot-find-typeDefinition)
                ("C-c l c" . eglot-show-call-hierarchy)
                ("C-c l h" . eglot-show-type-hierarchy)
                ("<f7>" . eglot-momentary-inlay-hints)
                ("C-c l H" . eglot-inlay-hints-mode)))   ; toggle inline hints

  (global-flycheck-eglot-mode 1)

  ;; Run these command checkers after eglot's diagnostics, where their mode applies.
  ;; `flycheck-eglot-exclusive' cannot be used reliably to control chains per mode
  ;; flycheck skips chained checkers that don't support the buffer's mode.
  (defun my/flycheck-eglot-chain ()
    (dolist (checker '(python-ruff yaml-actionlint))
      (unless (memq checker (flycheck-checker-get 'eglot-check 'next-checkers))
        (flycheck-add-next-checker 'eglot-check checker 'append))))
  (add-hook 'eglot-managed-mode-hook #'my/flycheck-eglot-chain 90)) ; after the bridge's hook

;;; breadcrumb -- project path and symbol path (e.g. "class > method") in the header line
;; Only turns on in file buffers that belong to a project; uses project.el and imenu (eglot-enriched).
(use-package breadcrumb :ensure t
  :init (breadcrumb-mode 1)            ; :init, since :bind defers loading (the mode is autoloaded)
  :bind ("M-g b" . breadcrumb-jump)    ; imenu-like jump showing breadcrumb paths
  :custom
  (breadcrumb-imenu-crumb-separator " › ")
  (breadcrumb-project-max-length 0.5)  ; fractions of the window width (default 0.3), as in Prot's config
  (breadcrumb-imenu-max-length 1.0)
  :config
  ;; Leading space, and an icon for each symbol's kind (class, method, variable...).
  ;; Eglot marks imenu names with an `imenu-kind' text property (the LSP symbol kind name),
  ;; and breadcrumb keeps text properties when building the header, so the kinds can be
  ;; read back from the final string.  Buffers without eglot just get the plain crumbs.
  ;; `breadcrumb--header-line' is internal (named `bc--header-line' in the source).
  (defun my/breadcrumb--kind-icon (kind)
    "Return a nerd-icons codicon for the LSP symbol KIND name, or nil."
    (pcase kind
      ((or "Class" "Struct" "Interface" "Enum") (nerd-icons-codicon "nf-cod-symbol_class"))
      ((or "Method" "Function" "Constructor") (nerd-icons-codicon "nf-cod-symbol_method"))
      ((or "Variable" "Constant" "Field" "Property") (nerd-icons-codicon "nf-cod-symbol_variable"))
      ((or "Module" "Namespace" "Package") (nerd-icons-codicon "nf-cod-symbol_namespace"))))

  (defun my/breadcrumb--add-kind-icons (s)
    "Insert a kind icon before each crumb in S that carries an `imenu-kind' property."
    (let ((pos 0) (out ""))
      (while pos
        (let* ((next (next-single-property-change pos 'imenu-kind s))
               (icon (and (display-graphic-p) (fboundp 'nerd-icons-codicon)
                          (my/breadcrumb--kind-icon (get-text-property pos 'imenu-kind s)))))
          (setq out (concat out (if icon (concat icon " ") "") (substring s pos next))
                pos next)))
      out))

  (defun my/breadcrumb-header-line-decorate (crumbs)
    "Filter-return advice for `breadcrumb--header-line': leading space and symbol-kind icons."
    (concat " " (my/breadcrumb--add-kind-icons crumbs)))
  (advice-add 'breadcrumb--header-line :filter-return #'my/breadcrumb-header-line-decorate)
  ;; Cache the header line per window: it's rebuilt on every redisplay, a big source of garbage while scrolling.
  ;; Header-line :eval runs with the displayed window selected, so `nil' is that window.
  ;; Chars tick, since `buffer-modified-tick' also moves when jit-lock fontifies scrolled-in text.
  ;; The 1s expiry picks up the imenu index, which breadcrumb refreshes from an idle timer after the edit.
  (defun my/breadcrumb-header-line-cached (orig)
    "Around advice for `breadcrumb--header-line': reuse the last string while nothing changed."
    (let ((key (list (current-buffer) (point) (buffer-chars-modified-tick) (window-width)))
          (c (window-parameter nil 'my/breadcrumb-cache)))
      (if (and c (equal (car c) key) (< (- (float-time) (cadr c)) 1.0))
          (cddr c)
        (let ((s (funcall orig)))
          (set-window-parameter nil 'my/breadcrumb-cache (cons key (cons (float-time) s)))
          s))))
  (advice-add 'breadcrumb--header-line :around #'my/breadcrumb-header-line-cached
              '((depth . -100)))               ; outermost, so the icon decoration is cached too
  ;; A little vertical padding around every header line (flat-button: box drawn in the background color).
  ;; Emacs 31 draws non-selected windows with `header-line-inactive', which modus defines
  ;; without inheriting from `header-line', so it needs the padding too.
  (dolist (face '(header-line header-line-inactive))
    (when (facep face)
      (face-spec-set face '((t :box (:line-width (1 . 3) :style flat-button)))))))

;;; LSP - M-x lsp to start (optional: eglot is the default)
(use-package lsp-mode :defer t
  :commands (lsp lsp-deferred)
  :init
  (setq lsp-keymap-prefix "C-c l")
  :config
  (lsp-enable-which-key-integration t)
  ;; lsp-mode shows its own header-line breadcrumb (`lsp-headerline-breadcrumb-enable' is t by
  ;; default); hide breadcrumb.el in those buffers, and bring it back if lsp's one is turned off.
  (defun my/breadcrumb-yield-to-lsp ()
    "Turn `breadcrumb-local-mode' off while `lsp-headerline-breadcrumb-mode' is on."
    (when (fboundp 'breadcrumb-local-mode)
      (if lsp-headerline-breadcrumb-mode
          (breadcrumb-local-mode -1)
        (when (and (bound-and-true-p breadcrumb-mode)
                   (fboundp 'breadcrumb--turn-on-local-mode-on-behalf-of-global-mode))
          (breadcrumb--turn-on-local-mode-on-behalf-of-global-mode)))))
  (add-hook 'lsp-headerline-breadcrumb-mode-hook #'my/breadcrumb-yield-to-lsp))

(use-package lsp-ui :defer t
  :hook (lsp-mode . lsp-ui-mode))

(use-package lsp-ivy :defer t
  :commands lsp-ivy-workspace-symbol)

;;; C/C++
(use-package cc-mode :ensure nil
  :config
  (defvaralias 'c-basic-offset 'tab-width)
  (add-to-list 'c-default-style '(c-mode . "bsd")) ; better default style
  (add-to-list 'c-default-style '(c++-mode . "bsd")) ; better default style
  (c-set-offset 'innamespace [0])    ; do not indent namespace content
  (c-set-offset 'inextern-lang [0])  ; do not indent extern "C" content
  ;; (use-package smart-tabs-mode :ensure t) ; better tab indentation using ...
  ;; (smart-tabs-insinuate 'c++)             ; ... spaces for alignement
  (use-package modern-cpp-font-lock :ensure t
    :diminish modern-c++-font-lock-mode
    :hook (c++-mode-hook . modern-c++-font-lock-mode))
  (use-package clang-format :ensure t :defer t)
  :bind (:map c-mode-map
              ("C-c o" . ff-find-other-file)
         :map c++-mode-map
              ("C-c o" . ff-find-other-file)
              ("C-c f" . clang-format)
              ("C-c F" . clang-format-buffer)))

;;; Python IDE
;;(use-package elpy :ensure t :defer t
;;  :commands elpy-enable
;;  :init
;;  (if (< emacs-major-version 29)
;;      (advice-add 'python-mode :before 'elpy-enable)
;;    ;; TODO possibly simpler in emacs 30
;;    (advice-add 'python-base-mode :before 'elpy-enable)
;;    ;; Fix until elpy-mode properly supports python-ts-mode
;;    (add-hook 'python-ts-mode-hook 'elpy-mode))
;;  :config
;;  ;; use flycheck rather than flymake
;;  (remove-hook 'elpy-modules 'elpy-module-flymake)
;;  :custom
;;  (elpy-rpc-python-command "python3")
;;  (elpy-rpc-ignored-buffer-size 409600) ; default is 102400
;;  (elpy-rpc-timeout 2)                  ; default is 1
;;  :bind (:map elpy-mode-map
;;              ("C-c f" . elpy-format-code)
;;              ;; restore windmove keybinds
;;              ("M-<up>" . nil)
;;              ("M-<down>" . nil)
;;              ("M-<left>" . nil)
;;              ("M-<right>" . nil)))

;;; pet -- use each project's virtualenv tools (flycheck, eglot, run-python, pytest, ruff-format...)
(use-package pet :ensure t :defer t
  :init (add-hook 'python-base-mode-hook #'pet-mode -10)   ; before other Python hooks
  :custom
  ; for performance, look for config files only at the project root and in parent directories
  (pet-find-file-functions '(pet-find-file-from-project-root pet-locate-dominating-file)))


(use-package python-ts-mode :ensure nil :defer t
  :init
  (defun my/python-ts-mode-hook ()
    ;; lambda/def keyword parameters
    (add-to-list 'treesit-font-lock-settings
                 (car (treesit-font-lock-rules
                       :language 'python
                       :feature 'variable
                       :override 't
                       '((keyword_argument name: (identifier) @font-lock-my-argument-use-face)))) ; non standard face
                 t)

    ;; lambda/def splat parameters
    (add-to-list 'treesit-font-lock-settings
                 (car (treesit-font-lock-rules
                       :language 'python
                       :feature 'variable
                       :override 't
                       '((parameters (list_splat_pattern (identifier) @font-lock-variable-name-face))
                         (parameters (dictionary_splat_pattern (identifier) @font-lock-variable-name-face))
                         (lambda_parameters (list_splat_pattern (identifier) @font-lock-variable-name-face))
                         (lambda_parameters (dictionary_splat_pattern (identifier) @font-lock-variable-name-face)))))
                 t)

    ;; lambda/def parameters
    (add-to-list 'treesit-font-lock-settings
                 (car (treesit-font-lock-rules
                       :language 'python
                       :feature 'definition
                       :override 't
                       '((lambda_parameters (identifier) @font-lock-variable-name-face)
                         (lambda_parameters (default_parameter name: (identifier) @font-lock-variable-name-face))
                         (typed_parameter (identifier) @font-lock-variable-name-face)
                         ;; experimental:
                         (typed_parameter (list_splat_pattern (identifier) @font-lock-variable-name-face))
                         (typed_parameter (dictionary_splat_pattern (identifier) @font-lock-variable-name-face))
                         (typed_default_parameter name: (identifier) @font-lock-variable-name-face))))
                 t))

  :hook (python-ts-mode . my/python-ts-mode-hook))

;;; TypeScript/JavaScript IDE
(use-package typescript-ts-mode :ensure nil :defer t
  :init
  ;; Needs typescript-language-server on PATH
  (defun my/eglot-ensure-if-ts-server ()
    (when (executable-find "typescript-language-server")
      (eglot-ensure)))
  :hook ((typescript-ts-mode tsx-ts-mode js-ts-mode) . my/eglot-ensure-if-ts-server))

;;; Go IDE
(use-package go-ts-mode :ensure nil :defer t
  :init
  ;; Needs gopls on PATH
  (defun my/eglot-ensure-if-gopls ()
    (when (executable-find "gopls")
      (eglot-ensure)))
  :hook ((go-ts-mode go-mod-ts-mode) . my/eglot-ensure-if-gopls))

;;; .tf files support
(use-package terraform-mode :defer t
  :config
  (company-terraform-init))
(use-package company-terraform :defer t)

;;; .json files support
(use-package json-mode :ensure t :defer t)

;;; .graphql/.gql files support
(use-package graphql-mode :defer t)

;;; .proto files support
(use-package protobuf-mode :ensure t :defer t)

;;; .feature files support
(use-package feature-mode :defer t)

;;; .scala files support
(use-package scala-mode :defer t
  :interpreter
  ("scala" . scala-mode))

;;; .lua files support
(use-package lua-mode :ensure t :defer t)   ; built in since Emacs 31; :ensure t only installs it on older versions

;;; .yml files support
(use-package yaml-mode :ensure t :defer t)

;;; tweaks when console
(unless (display-graphic-p)
  (xterm-mouse-mode)                                 ; enable xterm mouse support
  (global-set-key [mouse-4] 'scroll-down-line)       ; mouse wheel scrolls
  (global-set-key [mouse-5] 'scroll-up-line)         ; mouse wheel scrolls
  (normal-erase-is-backspace-mode -1)                ; Fix delete key
  ;; fix keymaps
  (define-key function-key-map "\e[1;5H" [C-home])
  (define-key function-key-map "\e[1;5F" [C-end])
  (define-key function-key-map "\e[1;5A" [C-up])
  (define-key function-key-map "\e[1;5B" [C-down])
  (define-key function-key-map "\e[1;5D" [C-left])
  (define-key function-key-map "\e[1;5C" [C-right])
  (define-key function-key-map "\e[1;3D" [M-left])
  (define-key function-key-map "\e[1;3C" [M-right])
  (define-key function-key-map "\e[1;3A" [M-up])
  (define-key function-key-map "\e[1;3B" [M-down])
  (define-key function-key-map "\e[1;10D" [S-M-left])
  (define-key function-key-map "\e[1;10C" [S-M-right])
  (define-key function-key-map "\e[1;10A" [S-M-up])
  (define-key function-key-map "\e[1;10B" [S-M-down]))

;;; tweaks when graphical
(when (display-graphic-p)
  (blink-cursor-mode 0)                                ; static cursor
  (add-to-list 'initial-frame-alist '(height . 48))    ; Slightly bigger initial frame
  (add-to-list 'initial-frame-alist '(width . 120))    ; Slightly bigger initial frame
  (global-unset-key "\C-z"))                           ; only keep C-x z to suspend-frame

;;; custom keyboard binds
(global-set-key [mouse-3] 'imenu)                        ; Right-click list of functions
(global-set-key [C-M-up] 'scroll-down-line)              ; Scroll line by line...
(global-set-key [C-M-down] 'scroll-up-line)              ; ...leaving point in place
(global-set-key (kbd "M-SPC") 'cycle-spacing)            ; a more versatile just-one-space (now default in >=29)
(global-set-key (kbd "M-u") 'upcase-dwim)                ; region-aware upcase-word
(global-set-key (kbd "M-l") 'downcase-dwim)              ; region-aware downcase-word
(global-set-key (kbd "M-c") 'capitalize-dwim)            ; region-aware capitalize-word

;; [C-$] Toggle hiding indented lines based on point position
(defun selective-display-on-column-at-point ()
  "Activate selective display based on the column at point."
  (interactive)
  (set-selective-display (if selective-display nil (+ 1 (current-column)))))
(global-set-key [(control $)] 'selective-display-on-column-at-point)

;;; Replace GNU advertising
(defun display-startup-echo-area-message ()
  "Display time since startup."
  (message "All done in %s with %s gcs, %s. \\o/" (emacs-init-time) gcs-done (user-login-name)))

(provide '.emacs)
;;; .emacs ends here
