;; -*- lexical-binding: t; -*-

(defvar elpaca-installer-version 0.12)
(defvar elpaca-directory (expand-file-name "elpaca/" ls/cache-directory))
(defvar elpaca-builds-directory (expand-file-name "builds/" elpaca-directory))
(defvar elpaca-sources-directory (expand-file-name "sources/" elpaca-directory))
(defvar elpaca-order '(elpaca :repo "https://github.com/progfolio/elpaca.git"
                              :ref nil :depth 1 :inherit ignore
                              :files (:defaults "elpaca-test.el" (:exclude "extensions"))
                              :build (:not elpaca-activate)))
(let* ((repo  (expand-file-name "elpaca/" elpaca-sources-directory))
       (build (expand-file-name "elpaca/" elpaca-builds-directory))
       (order (cdr elpaca-order))
       (default-directory repo))
  (add-to-list 'load-path (if (file-exists-p build) build repo))
  (unless (file-exists-p repo)
    (make-directory repo t)
    (when (<= emacs-major-version 28) (require 'subr-x))
    (condition-case-unless-debug err
        (if-let* ((buffer (pop-to-buffer-same-window "*elpaca-bootstrap*"))
                  ((zerop (apply #'call-process `("git" nil ,buffer t "clone"
                                                  ,@(when-let* ((depth (plist-get order :depth)))
                                                      (list (format "--depth=%d" depth) "--no-single-branch"))
                                                  ,(plist-get order :repo) ,repo))))
                  ((zerop (call-process "git" nil buffer t "checkout"
                                        (or (plist-get order :ref) "--"))))
                  (emacs (concat invocation-directory invocation-name))
                  ((zerop (call-process emacs nil buffer nil "-Q" "-L" "." "--batch"
                                        "--eval" "(byte-recompile-directory \".\" 0 'force)")))
                  ((require 'elpaca))
                  ((elpaca-generate-autoloads "elpaca" repo)))
            (progn (message "%s" (buffer-string)) (kill-buffer buffer))
          (error "%s" (with-current-buffer buffer (buffer-string))))
      ((error) (warn "%s" err) (delete-directory repo 'recursive))))
  (unless (require 'elpaca-autoloads nil t)
    (require 'elpaca)
    (elpaca-generate-autoloads "elpaca" repo)
    (let ((load-source-file-function nil)) (load "./elpaca-autoloads"))))
(add-hook 'after-init-hook #'elpaca-process-queues)
(elpaca `(,@elpaca-order))

;; Activate GCMH as soon as possible to reap its benefits as soon as possible
(elpaca gcmh
  (gcmh-mode +1))

;; Install use-package and configure it
(elpaca elpaca-use-package
  (elpaca-use-package-mode)
  (setq use-package-always-ensure t
        use-package-always-defer t
        use-package-expand-minimally t
        use-package-compute-statistics nil))

;; Use general for registering key bindings
(use-package general
  :ensure (:wait t)
  :demand t
  :config
  (general-evil-setup)
  (general-create-definer leader-keys
    :states '(normal insert visual emacs)
    :keymaps 'override
    :prefix "SPC"
    :global-prefix "C-SPC"))

;; GENERAL SETTINGS ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; performance tweaks
(setopt auto-mode-case-fold nil
        bidi-inhibit-bpa t
        highlight-nonselected-windows nil
        fast-but-imprecise-scrolling t
        idle-update-delay 1.0
        inhibit-compacting-font-caches t
        redisplay-skip-fontification-on-input t
        load-prefer-newer nil
        read-process-output-max (* 256 1024))

;; behavioral tweaks
(setopt use-file-dialog nil
        garbage-collection-messages t
        enable-recursive-minibuffers t
        ring-bell-function #'ignore
        delete-by-moving-to-trash t
        use-short-answers t
        default-input-method nil
        auto-window-vscroll nil
        inhibit-startup-echo-area-message user-login-name
        inhibit-splash-screen t
        create-lockfiles nil
        initial-major-mode 'fundamental-mode
        initial-scratch-message nil)

;; enable functionality otherwise disabled
(put 'narrow-to-region 'disabled nil)

(advice-add #'display-startup-echo-area-message :override #'ignore)

(setq-default fill-column 100
              sentence-end-double-space nil
              indent-tabs-mode nil
		          tab-width 2)

;; UTF-8 everywhere please
(set-language-environment "UTF-8")

(global-set-key (kbd "<escape>") 'keyboard-escape-quit)
(leader-keys
  "<escape>" '(keyboard-quit :wk t)
  "o"        '(:ignore t :wk "open"))

;; TERMINAL EMACS ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Mouse support in the terminal
(use-package xt-mouse
  :ensure nil
  :hook (tty-setup . xterm-mouse-mode))

;; Make emacs support the kitty keyboard protocol when running in the terminal. This makes emacs
;; support more key combos in that environment
(use-package kkp
  :hook (tty-setup . global-kkp-mode))

;; FILES AND PROJECTS ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package files
  :ensure nil
  :general
  (leader-keys
    "f"   '(:ignore t :wk "find")
    "f f" '(find-file :wk "find file")
    "f F" '(find-file-other-window :wk "find file other window")
    "f d" '(dired :wk "find dir")
    "f D" '(dired-other-window :wk "find dir other window")
    "f e" '(ls/edit-emacs-init :wk "emacs config"))
  :init
  (defun ls/edit-emacs-init ()
    "Edit emacs configuration"
    (interactive)
    (find-file (concat user-emacs-directory "init.el")))
  :config
  (setq make-backup-files nil
        auto-save-default nil
        auto-save-list-file-prefix nil))

(use-package recentf
  :ensure nil
  :custom
  (recentf-save-file (expand-file-name "recentf" ls/cache-directory)))

;; I never use custom, but in the off chance that I do need it, don't clutter my init.el
(use-package cus-edit
  :ensure nil
  :init
  (setq custom-file (concat user-emacs-directory "custom.el"))
  (when (file-exists-p custom-file)
    (load custom-file)))

;; Dired. Who needs a graphical file explorer?
(use-package dired
  :ensure nil
  :general
  (leader-keys
    "d"   '(:ignore t :wk "dired")
    "d d" '(dired-jump :wk "open current dir")
    "d D" '(dired-jump-other-window :wk "open current dir other window"))
  (ls/general-define-i3-keys :keymaps 'dired-mode-map)
  :config (setq dired-auto-revert-buffer t
                dired-dwim-target t
                dired-clean-up-buffers-too t
                dired-clean-confirm-killing-deleted-buffers nil
                dired-listing-switches "-lah --group-directories-first"))

;; Spice up dired just a little bit
(use-package diredfl
  :hook (dired-mode . diredfl-mode))

;; Find files within projects, switch between projects, etc.
(use-package project
  :ensure nil
  :init
  (setq project-list-file (concat ls/cache-directory "projects")
        project-switch-commands #'project-dired)
  :general
  (leader-keys :states 'normal
    "p"          '(:ignore t :wk "projects")
    "p <escape>" '(keyboard-quit :wk t)
    "p p"        '(project-switch-project :wk "switch project")
    "p b"        '(project-switch-to-buffer :wk "switch buffer")
    "p f"        '(project-find-file :wk "find file")
    "p d"        '(project-find-dir :wk "find dir")
    "p k"        '(project-kill-buffers :wk "kill all project buffers")))

(use-package saveplace
  :ensure nil
  :hook (after-init . save-place-mode)
  :config
  (setq save-place-file (expand-file-name "places" ls/cache-directory)))

;; FRAMES AND WINDOWS ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; non-package-related settings
(setopt scroll-conservatively 101
        scroll-margin 0
        scroll-preserve-screen-position t)

(use-package frame
  :ensure nil
  :init
  (setq window-divider-default-places 'right-only
        window-divider-default-right-width 1)
  (blink-cursor-mode -1) ;; blinking cursors only distract
  (setq frame-inhibit-implied-resize t)) ;; performance improvement

(use-package window
  :ensure nil
  :init
  (setq window-combination-resize t
        split-width-threshold 120
        split-height-threshold 40))

(use-package fringe
  :ensure nil
  :init
  (fringe-mode '(24 . 0))
  (add-hook 'minibuffer-setup-hook
            #'(lambda () (progn (set-window-fringes nil 0)
                                (set-window-margins nil 2 2)))))

(defmacro ls/general-define-i3-keys (&rest args)
  "Setup i3-like key bindings. I prefer a master-stack layout like in DWM,
    but the only package I know of that achieves this, edwina, does not
    integrate well with other packages that open and close windows. So,
    i3 it is."
  (let ((keymaps (if (plist-member args :keymaps) (plist-get args :keymaps) ''global))
        (states  (if (plist-member args :states)  (plist-get args :states) ''(normal emacs))))
    `(general-def :keymaps ,keymaps :states ,states
       "M-RET"        #'ls/split-window-right-and-move
       "M-<return>"   #'ls/split-window-right-and-move
       "M-S-<RET>"    #'ls/split-window-below-and-move
       "M-S-<return>" #'ls/split-window-below-and-move
       "M-h"          #'windmove-left
       "M-j"          #'windmove-down
       "M-k"          #'windmove-up
       "M-l"          #'windmove-right
       "M-H"          #'windmove-swap-states-left
       "M-J"          #'windmove-swap-states-down
       "M-K"          #'windmove-swap-states-up
       "M-L"          #'windmove-swap-states-right
       "M-Q"          #'delete-window)))

(defun ls/split-window-right-and-move ()
  (interactive)
  (split-window-right)
  (windmove-right)
  (recenter))

(defun ls/split-window-below-and-move ()
  (interactive)
  (split-window-below)
  (windmove-down)
  (recenter))

(ls/general-define-i3-keys)

(use-package ultra-scroll
  :ensure '(:host github :repo "jdtsmith/ultra-scroll")
  :init (ultra-scroll-mode +1))

;; Don't make window contents jump up when opening the minibuffer
(use-package stillness-mode
  :ensure '(:host github :repo "neeasade/stillness-mode.el")
  :init (stillness-mode))

;; EDITOR BEHAVIOR ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun ls/trim-trailing-newlines ()
  "Remove empty lines at the end of the buffer.

Function lifted from Doom Emacs."
  (interactive)
  (save-excursion
    (goto-char (point-max))
    (delete-blank-lines)))
(add-hook 'before-save-hook 'ls/trim-trailing-newlines)

;; Vim emulation
(use-package evil
  :general
  (general-mmap
    "H" #'ls/beginning-of-line-dwim
    "L" #'evil-end-of-visual-line)
  :init
  (defun ls/beginning-of-line-dwim ()
    "Move to the first text character of the line, or the start of the visual line if already there"
    (interactive)
    (let ((starting-point (point)))
      (evil-first-non-blank-of-visual-line)
      (when (<= starting-point (point))
        (evil-beginning-of-visual-line))))

  (setq evil-echo-state nil
        evil-want-keybinding nil
        evil-backspace-join-lines t
        evil-respect-visual-line-mode t)
  (if (fboundp 'undo-redo)
      (setq evil-undo-system 'undo-redo)
    (setq evil-undo-system 'undo-fu))
  (evil-mode +1))

(use-package undo-fu
  :unless (fboundp 'undo-redo))

;; Evil bindings in modes not provided by standard evil
(use-package evil-collection
  :after evil
  :demand t
  :hook (evil-collection-setup . (lambda (mode keymaps)
                                   (when (eq mode 'dired)
                                     (ls/general-define-i3-keys :keymaps keymaps :states '(normal emacs)))))
  :config
  (evil-collection-init))

;; Show the number of search candidates in the mini buffer
(use-package evil-anzu
  :after evil
  :demand
  :init (global-anzu-mode))

(use-package newcomment
  :ensure nil
  :general
  (general-nmap
    "C-/" 'ls/comment-line)
  (general-vmap
    "C-/" 'comment-or-uncomment-region)
  :config
  (defun ls/comment-line ()
    (interactive)
    (save-excursion (comment-line 1)))
  (setq comment-empty-lines t))

;; Move lines and regions up or down
(use-package drag-stuff
  :general
  (general-def :states '(normal)
    "C-k" #'drag-stuff-up
    "C-j" #'drag-stuff-down))

;; Finding stuff through TAGS is often good enough
(use-package etags
  :ensure nil
  :hook
  (find-file . ls/set-tags-table-maybe)
  :config
  (setq tags-add-tables nil)
  (defun ls/set-tags-table-maybe ()
    (when-let* ((_ (not (buffer-local-value 'tags-file-name (current-buffer))))
                (project (project-current))
                (tags-file-path (expand-file-name "TAGS" (project-root project)))
                (_ (file-exists-p tags-file-path)))
      (visit-tags-table tags-file-path t))))

;; xref for jumping around references
(use-package xref
  :ensure nil
  :general
  (general-nmap
    "g r" #'xref-find-references
    "M-." #'xref-go-forward))

;; Snippets
(use-package yasnippet
  :hook (prog-mode . yas-minor-mode)
  :init
  (setopt yas-snippet-dirs `(,(expand-file-name "snippets" ls/templates-directory))))

(use-package yasnippet-snippets
  :after yasnippet)

(use-package autoinsert
  :ensure nil
  :init
  (let ((insert-dir (expand-file-name "auto-insert" ls/templates-directory)))
    (setq auto-insert-query nil
          auto-insert-directory insert-dir
          auto-insert-alist ())
    (dolist (fname (directory-files insert-dir nil directory-files-no-dot-files-regexp))
      (let* ((base-mode-string       (concat fname "-mode"))
             (treesitter-mode-string (concat fname "-ts-mode"))
             (base-mode              (intern base-mode-string))
             (treesitter-mode        (intern treesitter-mode-string)))
        (push `(,base-mode . ,fname) auto-insert-alist)
        (push `(,treesitter-mode . ,fname) auto-insert-alist))))
  (auto-insert-mode +1))

;; Highlight the current line
(use-package hl-line
  :ensure nil
  :hook (prog-mode . hl-line-mode)
  :config
  (setq hl-line-sticky-flag nil))

;; Highlight TODO, HACK, FIXME, etc.
(use-package hl-todo
  :init (global-hl-todo-mode))

;; Cleanup trailing whitespace
(use-package ws-butler
  :init
  (defun ls/ws-butler-clean-buffer ()
    "Cleanup all trailing whitespace in a buffer"
    (interactive)
    (ws-butler-clean-region (point-min) (point-max)))
  (setq ws-butler-keep-whitespace-before-point nil)
  (ws-butler-global-mode +1))

;; Highlight characters past the fill-column mark
(use-package column-enforce-mode
  :hook (prog-mode . column-enforce-mode)
  :config (setq column-enforce-column nil))

;; Auto update buffers when other programs modify them. Setup stolen from DOOM emacs.
(use-package autorevert
  :ensure nil
  :hook ((focus-in after-save) . ls/auto-revert-buffers-h)
  :config
  (setq auto-revert-verbose t
        auto-revert-use-notify nil
        revert-without-query (list "."))
  (defun ls/auto-revert-buffer-h ()
    "Auto revert current buffer, if necessary."
    (unless (or auto-revert-mode (active-minibuffer-window))
      (let ((auto-revert-mode t))
        (auto-revert-handler))))

  (defun ls/visible-buffers ()
    "Determine all visible buffers"
    (delete-dups (mapcar #'window-buffer (window-list))))

  (defun ls/auto-revert-buffers-h ()
    "Auto revert all visible buffers"
    (dolist (buffer (ls/visible-buffers))
      (with-current-buffer buffer
        (ls/auto-revert-buffer-h)))))

;; Don't slow to a crawl when loading files with very long lines, e.g. minified javascript
(use-package so-long
  :ensure nil
  :hook (after-init . global-so-long-mode))

;; Configure a built-in package to something more sensible, yet again
(use-package imenu
  :ensure nil
  :config
  (setq imenu-max-item-length 500))

;; Eldoc is a built-in tool that shows documentation. Typically it does this by putting a lot of
;; text in the echo area. I find this too distracting, so I disable it. Instead, I use eldoc box,
;; which renders the documentation in a little box at point, but only on demand
(use-package eldoc
  :ensure nil
  :config
  (setq eldoc-idle-delay 0.2
        eldoc-display-functions '(eldoc-display-in-buffer)))

(use-package eldoc-box
  :general
  (leader-keys
    "l l" '(eldoc-box-help-at-point :wk "describe")))

;; COMPLETIONS ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; A better IComplete vertical
(use-package vertico
  :ensure (:files ("*.el" "extensions/*.el"))
  :bind (:map vertico-map
              (("C-j" . vertico-next)
               ("C-k" . vertico-previous)
               ("C-o" . vertico-next-group)
               ("C-d" . vertico-directory-enter)
               ("C-l" . vertico-directory-up)))
  :init
  (setq vertico-count 25
        vertico-resize 'grow-only)
  (vertico-multiform-mode +1)
  (vertico-mode +1)
  :hook
  (rfn-eshadow-update-overlay . vertico-directory-tidy))

;; Fuzzy matching
(use-package vertico-prescient
  :after vertico
  :demand
  :init (vertico-prescient-mode))

;; A bunch of handy commands that integrate well with vertico
(use-package consult
  :after (vertico evil)
  :general
  (general-nmap
    "C-c i" #'consult-imenu
    "C-f"   #'consult-line
    "C-s"   #'consult-ripgrep
    "C-x b" #'consult-buffer)
  (leader-keys
    :states 'normal
    "o b" '(consult-buffer :wk "open buffer")
    "o B" '(consult-buffer-other-window :wk "open buffer other window"))
  :init
  (setq vertico-multiform-commands '((consult-ripgrep buffer)))
  (setq consult-preview-partial-size 0
        consult-line-start-from-top t)
  :config
  (setq xref-show-xrefs-function 'consult-xref
        xref-show-definitions-function 'consult-xref))

;; Quickly switch between all files and open buffers within a project
(use-package consult-project-extra
  :general
  (leader-keys
    :states '(normal emacs)
    "SPC"   '(consult-project-extra-find :wk "quick switch")
    "C-SPC" '(consult-project-extra-find :wk "quick switch")
    "p h"   '(consult-project-extra-find :wk "quick switch")))

;; Add meta information to mini buffer completion candidates
(use-package marginalia
  :after vertico
  :demand
  :init (marginalia-mode))

;; In-buffer completions
(use-package company
  :init (setq company-idle-delay 0.05
              company-minimum-prefix-length 3)
  :hook ((prog-mode org-mode) . company-mode))

;; TOOLS ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(use-package vterm
  :unless (executable-find "zig")
  :config
  (setq vterm-timer-delay 0.0
        vterm-max-scrollback 50000
        vterm-always-compile-module t
        vterm-exit-functions `(,(lambda (buffer _event) (quit-windows-on buffer)))
        confirm-kill-processes nil)
  (evil-set-initial-state 'vterm-mode 'emacs)
  :general
  (leader-keys
    :states 'normal
    "o t" '(vterm-other-window :wk "terminal"))
  (ls/general-define-i3-keys :keymaps 'vterm-mode-map :states '(normal insert emacs))
  :hook (vterm-mode . goto-address-mode))

(use-package ghostel
  :if (executable-find "zig")
  :general
  (leader-keys :states 'normal
    "o t" '(ls/ghostel-other-window :wk terminal))
  :config
  (push (lambda (buffer _event) (quit-windows-on buffer)) ghostel-exit-functions)
  (evil-set-initial-state 'ghostel-mode 'emacs)
  (defun ls/ghostel-other-window ()
    "Create a new ghostel terminal an another window"
    (interactive)
    (ghostel-create nil '(display-buffer-pop-up-window))))

;; Magit is the best git client. Full stop.
(use-package magit
  :ensure (:host github :repo "magit/magit" :tag "v4.7.1")
  :config (add-hook 'after-save-hook 'magit-after-save-refresh-status)
  :general
  (leader-keys
    "g"          '(:ignore t :wk "git/vcs")
    "g <escape>" '(keyboard-quit :wk t)
    "g g"        '(magit-status :wk "status")
    "g l"        '(magit-log :wk "log")))

(use-package transient
  :ensure (:host github :repo "magit/transient" :tag "v0.13.8")
  :general
  (:keymaps 'transient-map "<escape>" #'transient-quit-one)
  :config
  (setq transient-history-file (expand-file-name "transient/history.el" ls/cache-directory)
        transient-history-limit 100))

(use-package which-key
  :init
  (setq which-key-idle-delay 1)
  (which-key-mode))

(use-package helpful
  :general
  (leader-keys
    "h"   '(:ignore t :wk "help")
    "h f" '(helpful-callable :wk "callable")
    "h v" '(helpful-variable :wk "variable")
    "h k" '(helpful-key :wk "key")
    "h x" '(helpful-command :wk "command")
    "h d" '(helpful-at-point :wk "at point")
    "h ." '(helpful-at-point :wk "at point")))

;; Replace doc view with pdf tools
(use-package pdf-tools
  :mode ("\\.pdf\\'" . pdf-view-mode)
  :magic ("%PDF" . pdf-view-mode)
  :config
  (setq-default pdf-view-display-size 'fit-page)
  (setq pdf-view-use-scaling t
        pdf-view-use-imagemagick nil)
  (pdf-loader-install :noquery))

(use-package editorconfig
  :init
  (setq editorconfig-trim-whitespaces-mode 'ws-butler-mode)
  (editorconfig-mode +1))

;; Notemaking with denote
(use-package denote
  :demand t
  :general
  (leader-keys
    "n"   '(:ignore t :wk "notes")
    "n n" '(denote :wk "new note")))

;; Search through notes using xapian
(use-package xeft
  :general
  (leader-keys
    "n s" '(xeft :wk "search notes"))
  (general-nmap xeft-mode-map
    "C-j"      'xeft-next
    "C-n"      'xeft-next
    "j"        'xeft-next
    "n"        'xeft-next
    "C-k"      'xeft-previous
    "k"        'xeft-previous
    "C-p"      'xeft-previous
    "p"        'xeft-previous
    "<escape>" 'ls/xeft-kill-buffer
    "q"        'ls/xeft-kill-buffer)
  (general-imap xeft-mode-map
    "C-j"   'ls/xeft-normal-state-and-next
    "C-n"   'ls/xeft-normal-state-and-next
    "C-k"   'ls/xeft-normal-state-and-previous
    "C-p"   'ls/xeft-normal-state-and-previous)
  :config
  (defun ls/xeft-normal-state-and-next ()
    "Enter evil's normal state and move to the next xeft entry"
    (interactive)
    (evil-normal-state)
    (xeft-next))
  (defun ls/xeft-normal-state-and-previous ()
    "Enter evil's normal state and move to the previous xeft entry"
    (interactive)
    (evil-normal-state)
    (xeft-previous))
  (defun ls/xeft-kill-buffer ()
    "Kill the xeft buffer"
    (interactive)
    (kill-buffer (xeft--buffer)))
  ;; Enter insert state when entering the first line
  (advice-add 'xeft-previous :after
              (lambda (&rest _)
                (when (eq (line-number-at-pos) 1)
                  (evil-append-line 1))))
  (setq xeft-directory denote-directory
        xeft-database (file-name-concat xeft-directory "xeft.db"))
  (evil-set-initial-state 'xeft-mode 'insert))

;; UI ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; These UI elements were already disabled in early-init.el, effectively preventing them from ever
;; showing up. However, Emacs' internal state still says these UI elements are active. By disabling
;; these modes now we rectify this state.
(tool-bar-mode -1)
(menu-bar-mode -1)
(scroll-bar-mode -1)

(use-package mouse
  :ensure nil
  :init (when (and (>= emacs-major-version 29) (display-graphic-p))
          (context-menu-mode)))

(defun ls/indicate-trailing-whitespace ()
  "Indicate trailing whitespace"
  (interactive)
  (setq-local show-trailing-whitespace t))
(add-hook 'prog-mode-hook 'ls/indicate-trailing-whitespace)

(defun ls/indicate-empty-lines ()
  "Place a symbol in the fringe to indicate empty lines at the bottom of the buffer"
  (interactive)
  (setq-local indicate-empty-lines t))
(add-hook 'prog-mode-hook 'ls/indicate-empty-lines)

(use-package dashboard
  :demand t
  :config
  (when (length= command-line-args 1)
    (setopt initial-buffer-choice 'dashboard-open
            dashboard-center-content t
            dashboard-vertically-center-content t
            dashboard-display-icons-p nil
            dashboard-path-style 'truncate-beginning
            dashboard-path-max-length 45
            dashboard-projects-switch-function 'dired
            dashboard-items '((projects . 5) (recents . 5))
            dashboard-startupify-list '(dashboard-insert-banner-title
                                        dashboard-insert-newline
                                        dashboard-insert-init-info
                                        dashboard-insert-items))
    (dashboard-setup-startup-hook)))

;; Settings for fonts/faces
(use-package faces
  :ensure nil
  :general
  (leader-keys
    "u"   '(:ignore t :wk "ui")
    "u l" '(hl-line-mode :wk "toggle line highlight")
    "u b" '(ls/toggle-bold-face :wk "toggle face boldness")
    "u t" '(consult-theme :wk "pick a theme")
    "u f" '(ls/pick-font :wk "switch font"))
  (general-nmap
    "C-+" 'ls/increase-font-size
    "C-=" 'ls/increase-font-size
    "C--" 'ls/decrease-font-size
    "C-_" 'ls/decrease-font-size)
  :init
  (defvar ls/base-font-size 10.5 "Font size of default font")
  (set-face-attribute 'default nil
                      :font (font-spec :family "iosevka nf" :size ls/base-font-size :weight 'normal))
  (set-face-attribute 'fixed-pitch nil
                      :family 'unspecified :inherit 'default)
  (set-face-attribute 'fixed-pitch-serif nil
                      :family 'unspecified :inherit 'fixed-pitch)
  (set-face-attribute 'variable-pitch nil
                      :font (font-spec :family "Liberation Sans" :size ls/base-font-size))
  (defun ls/toggle-bold-face ()
    "Toggle the boldness of the default face"
    (interactive)
    (if (face-bold-p 'default nil t)
        (make-face-unbold 'default)
      (make-face-bold 'default)))
  (defun ls/pick-font (font-name)
    "Set the default font"
    (interactive (list (completing-read "Select font: " (font-family-list) nil t)))
    (set-face-attribute 'default nil :family font-name))
  (defun ls/increase-font-size ()
    (interactive)
    (setq ls/base-font-size (+ ls/base-font-size 0.5))
    (set-face-attribute 'default nil :font (font-spec :size ls/base-font-size)))
  (defun ls/decrease-font-size ()
    (interactive)
    (setq ls/base-font-size (- ls/base-font-size 0.5))
    (set-face-attribute 'default nil :font (font-spec :size ls/base-font-size))))

;; Line numbers in programming environments please
(use-package display-line-numbers
  :ensure nil
  :hook ((prog-mode yaml-mode) . display-line-numbers-mode)
  :config
  (setq display-line-numbers-grow-only t
        display-line-numbers-width-start t))

;; Some nice themes
(use-package doom-themes
  :init (load-theme 'doom-one t))

;; Custom mode line format
(setq-default mode-line-format
              '("%e"
                mode-line-front-space
                (:eval (format "[%s]" (ls/evil-state-acronymn)))
                "  "
                mode-line-mule-info
                mode-line-client
                mode-line-modified
                mode-line-remote
                "   "
                "%12b (%l, %c)"
                "   "
                (vc-mode vc-mode)
                "   "
                minions-mode-line-modes))

(defun ls/evil-state-acronymn ()
  "Describe the current evil state in a single letter. This function makes no distinction between
the different kinds of visual states"
  (capitalize (substring (symbol-name evil-state) 0 1)))

;; Hide all of the various minor modes behind a simple menu in the mode line
(use-package minions
  :demand
  :config
  (setq minions-mode-line-delimiters nil))

;; Give "lesser" buffers like *scratch*, terms, and dired a different background to differentiate
;; them from "normal" buffers.
(use-package solaire-mode
  :init
  (solaire-global-mode +1))

;; LANG ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Eglot is the built-in LSP-client. It's basic, but I don't need more.
(defvar ls/eglot-enabled-modes '(c)
  "List of modes for which to enable eglot")

(use-package eglot
  :ensure nil
  :commands eglot
  :general
  (leader-keys
    "l r" '(eglot-rename :wk "rename"))
  :init
  (dolist (mode ls/eglot-enabled-modes)
    (let ((hook (intern (concat (symbol-name mode) "-mode-hook"))))
      (add-hook hook #'eglot-ensure)))
  :config
  (setq eglot-autoshutdown t
        eglot-report-progress t)
  :hook
  (eglot-managed-mode . (lambda () (eglot-inlay-hints-mode -1))))

(use-package treesit
  :ensure nil
  :if (and (fboundp 'treesit-available-p) (treesit-available-p))
  :config
  (unless (version< "31.1" emacs-version)
    (setq treesit-auto-install-grammar 'always))
  (let ((treesitter-grammar-directory (expand-file-name "treesitter" ls/cache-directory)))
    (unless (file-directory-p treesitter-grammar-directory)
      (make-directory treesitter-grammar-directory))
    (setq treesit-extra-load-path (list treesitter-grammar-directory)))
  (when (< emacs-major-version 31)
    (advice-add 'treesit--install-language-grammar-1
                :filter-args
                (lambda (args)
                  (let ((out-dir (car args)))
                    (if (and (null out-dir) treesit-extra-load-path)
                        (cons (expand-file-name (car treesit-extra-load-path)) (cdr args))
                      args))))))

(use-package sh-script
  :ensure nil
  :config (setq sh-basic-offset 2))

(use-package ruby-mode
  :ensure nil
  :config (setq ruby-insert-encoding-magic-comment nil))

(use-package yard-mode
  :hook ((ruby-mode ruby-ts-mode) . yard-mode))

(use-package haml-mode)

(use-package yaml-mode)

(use-package dockerfile-mode
  :mode "Dockerfile\\'")

(use-package terraform-mode)

;; PROSE ;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(when (and (display-graphic-p)
           (>= 31 emacs-major-version)
           (>= 1 emacs-minor-version))
      (add-hook 'text-mode-hook (lambda () (setq-local line-spacing '(0.1 . 0.1)))))

(use-package markdown-mode)

;; Org
(use-package org
  :ensure nil
  :hook (org-mode . org-indent-mode)
  :general
  (ls/general-define-i3-keys :keymaps 'org-mode-map)
  :config
  (dolist (module '(org-tempo))
    (add-to-list 'org-modules module))
  (dolist (backend '(md))
    (add-to-list 'org-export-backends backend))
  (setq org-latex-pdf-process (list "latexmk -pdf -shell-escape %f")
        org-latex-listings 'minted
        org-latex-minted-options '(("linenos" "true")))
  (add-to-list 'org-latex-packages-alist '("" "minted" t ("pdflatex")) t))
