;;; init.el --- Personal Emacs configuration -*- lexical-binding: t; -*-

;; See README.md for setup, the quick start guide and usage notes.

(require 'package)
(setq package-archives '(("melpa" . "https://melpa.org/packages/")
                         ("org" . "https://orgmode.org/elpa/")
                         ("elpa" . "https://elpa.gnu.org/packages/")))
;; On Windows with MSYS2/Git Bash GPG, convert the gnupg homedir to a
;; MSYS-compatible path (e.g. /c/Users/...) so GPG doesn't treat it as
;; relative and prepend the current working directory.
(when (eq system-type 'windows-nt)
  (let ((gnupg-dir (expand-file-name "elpa/gnupg"
                     (file-name-directory
                       (or load-file-name
                           (buffer-file-name))))))
    (setq package-gnupghome-dir
          (concat "/" (replace-regexp-in-string ":" "" gnupg-dir)))))
(package-initialize)
(unless package-archive-contents
  (package-refresh-contents))

(unless (package-installed-p 'use-package)
  (package-install 'use-package))

(require 'use-package)
(setq use-package-always-ensure t)

(use-package warnings
  :ensure nil
  :config
  (add-to-list 'warning-suppress-types '(undo discard-info))
  ;; Keep third-party native-compilation warnings in
  ;; *Async-native-compile-log* instead of popping up *Warnings*.
  (setq native-comp-async-report-warnings-errors 'silent)
  )

(use-package emacs
  :ensure nil ;; buildin package
  :bind (
	 ("C-a" . smarter-begining-of-line)
	 ("C-+" . text-scale-increase)
	 ("C--" . text-scale-decrease)
	 ("M-p" . backward-paragraph)
	 ("M-n" . forward-paragraph)
	 ("C-S-<up>" . move-line-up)
	 ("C-S-<down>" . move-line-down)
	 ("M-C-SPC" . mark-sexp-at-point)
	 ("C-c f" . recentf)
	 ("C-c g" . revert-buffer)
	 ("C-c C-l u" . my-convert-to-unix-line-endings)
	 ("C-c C-l d" . my-convert-to-dos-line-endings)
	 ("C-c C-l s" . my-show-line-ending-type)
	 ("C-c c" . my-copy-reference-to-here)
	 ("C-c M-c" . p4-cl-from-buffer)
	 )
  :custom

  (enable-recursive-minibuffers t)
  ;; Hide commands in M-x whihc do not work in current mode. Vertico
  ;; commands are hidden in normal buffers. This setting is usful beyond Vertico.
  (read-extended-command-predicate #'command-completion-default-include-p)
  (large-file-warning-threshold (* 100 1024 1024))
  ;; Do now allow the cursor in the minibuffer promp
  (minibuffer-promt-properties
   '(read-only t cursor-intagible t face minibuffer-prompt))

  :config
  (column-number-mode 1)
  (menu-bar-mode -1)
  (tool-bar-mode -1)
  (scroll-bar-mode -1)
  (setq inhibit-startup-screen t)
  (setq ring-bell-function 'ignore)
  (setq make-backup-files nil) ;; Disable backup files (file~)
  (setq auto-save-default nil) ;; Disable auto-save files (#file#)
  (setq create-lockfiles nil) ;; Disable lockfiles (.#file)
  (setq backup-inhibited t)
  (setq-default indent-tabs-mode t)
  (setq-default tab-width 4)
  (setq blink-cursor-mode nil)

  ;; Platform-aware UTF-8 with automatic line ending detection
  ;; - New files: utf-8-dos on Windows, utf-8-unix on Linux/Mac
  ;; - Existing files: auto-detect line endings and preserve them
  (let ((default-coding (if (eq system-type 'windows-nt)
                            'utf-8-dos
                          'utf-8-unix)))
    (prefer-coding-system default-coding)
    (setq-default buffer-file-coding-system default-coding))

  ;; Auto-detect line endings when reading files
  (setq coding-system-for-read nil)  ; nil allows auto-detection

  ;; Other UTF-8 settings
  (set-terminal-coding-system 'utf-8)
  (set-keyboard-coding-system 'utf-8)
  ;; NOTE: only outside Windows. On w32 the selection coding system must stay at
  ;; its default (utf-16le-dos) so Emacs writes CF_UNICODETEXT; forcing utf-8 makes
  ;; it write raw UTF-8 bytes as CF_TEXT and åäö come back mangled.
  (unless (eq system-type 'windows-nt)
    (set-selection-coding-system 'utf-8))
  (setq locale-coding-system 'utf-8)

  ;; Line ending conversion commands
  ;; Use C-c C-l prefix for line ending operations
  (defun my-convert-to-unix-line-endings ()
    "Convert current buffer to Unix (LF) line endings.
Warns if buffer has unsaved changes."
    (interactive)
    (when (and (buffer-modified-p)
               (not (y-or-n-p "Buffer has unsaved changes. Convert anyway? ")))
      (user-error "Aborted"))
    (set-buffer-file-coding-system 'utf-8-unix t)
    (message "Converted to Unix (LF) line endings. Save to apply."))

  (defun my-convert-to-dos-line-endings ()
    "Convert current buffer to DOS (CRLF) line endings.
Warns if buffer has unsaved changes. Also removes stray ^M characters."
    (interactive)
    (when (and (buffer-modified-p)
               (not (y-or-n-p "Buffer has unsaved changes. Convert anyway? ")))
      (user-error "Aborted"))
    ;; Remove stray ^M (carriage return) characters before converting
    (save-excursion
      (goto-char (point-min))
      (while (search-forward "\r" nil t)
        (replace-match "" nil t)))
    (set-buffer-file-coding-system 'utf-8-dos t)
    (message "Converted to DOS (CRLF) line endings. Save to apply."))

  (defun my-show-line-ending-type ()
    "Display the current line ending type in the minibuffer."
    (interactive)
    (let* ((coding (symbol-name buffer-file-coding-system))
           (eol-type (cond
                      ((string-match "dos" coding) "DOS (CRLF)")
                      ((string-match "unix" coding) "Unix (LF)")
                      ((string-match "mac" coding) "Mac (CR)")
                      (t "Unknown"))))
      (message "Line endings: %s | Coding system: %s" eol-type buffer-file-coding-system)))

  ;; UTF-8 RE-ENCODE GUIDE:
  ;; 1. If the file is already open, close it.
  ;; 2. With `C-x RET c`, universal-coding-system-argument,
  ;;    make sure to open the file with the original encoding, ex latin-1.
  ;; 3. Open the file as normal.
  ;; 4. Now encode the file as utf-8 with `C-x RET f`, set-buffer-file-coding-system.
  ;; 5. Save the file.

  ;; Font
  (cond
   ((string-equal system-type "gnu/linux")
	(progn
      (set-face-attribute 'default nil :height 100))))

  (cond
   ((string-equal system-type "windows-nt")
	(progn
      (add-to-list 'default-frame-alist '(font . "Cascadia Mono PL-9"))
      (set-face-attribute 'default t
						  :font "Cascadia Mono PL-9"
						  ))))
  
  (cond
   ((string-equal system-type "windows-nt")
	(progn
	  (set-face-attribute 'fixed-pitch nil :font "Cascadia Mono PL-9")))
   )

  ;; Experimental for linux, is this right?
  (cond
   ((string-equal system-type "gnu/linux")
	(progn
      (set-face-attribute 'fixed-pitch nil :height 100))))

  ;; custom stuff in custom.el
  (setq custom-file (expand-file-name "custom.el" user-emacs-directory))
  (when (file-exists-p custom-file)
	(load custom-file)
	)

  (setq scroll-conservatively 101) ;; Only scroll one step once cursor leaves window.
  (setq frame-title-format
		'("Emacs @ " (:eval (if (buffer-file-name)
							 (abbreviate-file-name (buffer-file-name))
							 (buffer-name)))))

  ;; Line ending handling is now automatic:
  ;; - Auto-detects line endings in existing files
  ;; - New files use platform defaults (DOS on Windows, Unix on Linux/Mac)
  ;; - Use C-c C-l u/d/s to convert or show line ending type

  ;; AI tools frequently update files outside Emacs, so automatically reload
  ;; visiting buffers instead of prompting about the on-disk change.
  (setq auto-revert-verbose nil)
  ;; w32notify keeps a handle on each visited file's directory, which blocks
  ;; renaming or deleting its parent folders, so poll on Windows instead.
  (when (eq system-type 'windows-nt)
    (setq auto-revert-use-notify nil))
  (global-auto-revert-mode 1)
  (defun ask-user-about-supersession-threat (_fn)
    "Always reread a visited file from disk without prompting."
    t)

  (global-hl-line-mode)
  (fset 'yes-or-no-p 'y-or-n-p)
  (delete-selection-mode 1) ;; Deletion commands work on regions.
  )

(use-package super-save
  :ensure t
  :diminish
  :config
  (super-save-mode +1)
  ;; Save when switching buffers/windows
  (setq super-save-auto-save-when-idle t)
  (setq super-save-idle-duration 30)  ;; Save after 30 seconds of idle time
  )

(use-package recentf
  :ensure nil ; built in
  :hook (after-init . recentf-mode)
  :config
  (run-at-time nil (* 10 60) 'recentf-save-list) ;; save even if emacs crashes
  (setq recentf-max-saved-items 5000) ;; keep many things in recentf
  (setq recentf-save-file "~/.emacs.d/recentf")

  ;; Convert slashes to OS-native format before saving the recentf list.
  (defun my-recentf-convert-slashes-for-saving ()
    "Convert file paths in `recentf-list` to native format for Windows."
    (when (string-equal system-type "windows-nt")
      (setq recentf-list
            (mapcar (lambda (file) (replace-regexp-in-string "/" "\\\\" file t t))
                    recentf-list))))

  (add-hook 'recentf-pre-save-hook #'my-recentf-convert-slashes-for-saving)
  )

(use-package cc-mode
  ;; Don't indent after namespace.
  :mode (("\\.ixx\\'" . c++-mode)
         ("\\.h\\'" . c++-mode))
;;  :bind(:map c-mode-base-map
;;			 ("C-c n" . my-projectile-build-project)
;;			 ("C-c l" . my-projectile-configure-project))
  :hook (c++-mode . (lambda ()
					  (c-set-offset 'innamespace 0)
					  (c-set-offset 'namespace-open 0)
					  (c-set-offset 'substatement-open 0)))
  )

(use-package server
  :ensure nil
  :config
  (defun my-server-remove-stale-file ()
    "Delete the TCP server file if no other Emacs owns it.
A forcibly killed Emacs leaves the file behind, which makes
`server-running-p' report a running server and blocks `server-start'."
    (when server-use-tcp
      (let ((file (expand-file-name server-name server-auth-dir)))
        (when (file-exists-p file)
          (condition-case err
              (let* ((pid (with-temp-buffer
                            (insert-file-contents-literally file)
                            (when (looking-at "127\\.0\\.0\\.1:[0-9]+ \\([0-9]+\\)")
                              (string-to-number (match-string 1)))))
                     (comm (and pid
                                (/= pid (emacs-pid))
                                (alist-get 'comm (process-attributes pid)))))
                (unless (and comm (string-match-p "\\`emacs" comm))
                  (let (delete-by-moving-to-trash)
                    (delete-file file))
                  (message "Removed stale server file %s" file)))
            (file-error
             (message "Could not check server file %s: %S" file err)))))))
  (my-server-remove-stale-file)
  (unless (server-running-p)
	(server-start))
  )

(use-package which-key
  :ensure t
  :init (which-key-mode)
  :diminish which-key-mode)

(use-package windmove
  :ensure nil ;; because its builtin to emacs
  :config
  (windmove-default-keybindings))

(use-package solarized-theme
  :ensure t
  :config
  (load-theme 'solarized-light t))

(use-package multiple-cursors
  :ensure t
  :bind (("C-<" . 'mc/mark-next-like-this)
	 ("C->" . 'mc/mark-previous-like-this)
	 ("C-c C-<" . 'mc/mark-all-like-this))
  )

;; minibuffer
(use-package vertico
  :init
  (vertico-mode)
  )

;; Persist history over Emacs restarts. Vertico sorts by history position.
(use-package savehist
  :ensure nil
  :init
  (require 'savehist)
  (add-to-list 'savehist-additional-variables 'my-projectile-tests-batch-settings)
  (savehist-mode)
  )

;; improve minibuffer with completion style.
(use-package orderless
  :custom
  ;; Configure a custom style dispatcher (see the Consult wiki)
  ;; (orderless-style-dispatchers '(+orderless-consult-dispatch orderless-affix-dispatch))
  ;; (orderless-component-separator #'orderless-escapable-split-on-space)
  (completion-styles '(orderless basic))
  (completion-category-defaults nil)
  (completion-category-overrides '((file (style partial-completion))))
  )

(use-package consult
  :bind(
		("C-s" . consult-line)
		("C-c h" . consult-history)
        ("C-c k" . consult-kmacro)
        ("C-c m" . consult-man)
        ("C-c i" . consult-info)
		([remap Info-search] . consult-info)
		;; C-x bindings in `ctl-x-map'
        ("C-x M-:" . consult-complex-command)     ;; orig. repeat-complex-command
        ("C-x b" . consult-buffer)                ;; orig. switch-to-buffer
        ("C-x 4 b" . consult-buffer-other-window) ;; orig. switch-to-buffer-other-window
        ("C-x 5 b" . consult-buffer-other-frame)  ;; orig. switch-to-buffer-other-frame
        ("C-x t b" . consult-buffer-other-tab)    ;; orig. switch-to-buffer-other-tab
        ("C-x r b" . consult-bookmark)            ;; orig. bookmark-jump
        ("C-x p b" . consult-project-buffer)      ;; orig. project-switch-to-buffer
		;; Custom M-# bindings for fast register access
        ("M-#" . consult-register-load)
        ("M-'" . consult-register-store)          ;; orig. abbrev-prefix-mark (unrelated)
        ("C-M-#" . consult-register)
		;; Other custom bindings
        ("M-y" . consult-yank-pop)                ;; orig. yank-pop
		;; M-g bindings in `goto-map'
        ("M-g e" . consult-compile-error)
        ("M-g f" . consult-flymake)               ;; Alternative: consult-flycheck
        ("M-g g" . consult-goto-line)             ;; orig. goto-line
        ("M-g M-g" . consult-goto-line)           ;; orig. goto-line
        ("M-g o" . consult-outline)               ;; Alternative: consult-org-heading
        ("M-g m" . consult-mark)
        ("M-g k" . consult-global-mark)
        ("M-g i" . consult-imenu)
        ("M-g I" . consult-imenu-multi)
		;; M-s bindings in `search-map'
		("M-s d" . consult-find)                  ;; Alternative: consult-fd
        ("M-s c" . consult-locate)
        ("M-s g" . consult-grep)
        ("M-s G" . consult-git-grep)
        ("M-s r" . consult-ripgrep)
        ("M-s l" . consult-line)
        ("M-s L" . consult-line-multi)
        ("M-s k" . consult-keep-lines)
        ("M-s u" . consult-focus-lines)
		;; Isearch integration
        ("M-s e" . consult-isearch-history)
        :map isearch-mode-map
        ("M-e" . consult-isearch-history)         ;; orig. isearch-edit-string
        ("M-s e" . consult-isearch-history)       ;; orig. isearch-edit-string
        ("M-s l" . consult-line)                  ;; needed by consult-line to detect isearch
        ("M-s L" . consult-line-multi)            ;; needed by consult-line to detect isearch
        ;; Minibuffer history
        :map minibuffer-local-map
        ("M-s" . consult-history)                 ;; orig. next-matching-history-element
        ("M-r" . consult-history)                 ;; orig. previous-matching-history-element
		)
  :hook
  (completion-list-mode . consult-preview-at-point-mode)
  :init
  ;; Tweak the register preview for `consult-register-load',
  ;; `consult-register-store' and the built-in commands.  This improves the
  ;; register formatting, adds thin separator lines, register sorting and hides
  ;; the window mode line.
  (advice-add #'register-preview :override #'consult-register-window)
  (setq register-preview-delay 0.5)

  ;; Use Consult to select xref locations with preview
  (setq xref-show-xrefs-function #'consult-xref
        xref-show-definitions-function #'consult-xref)

  :config
  ;; Optionally configure preview. The default value
  ;; is 'any, such that any key triggers the preview.
  ;; (setq consult-preview-key 'any)
  ;; (setq consult-preview-key "M-.")
  ;; (setq consult-preview-key '("S-<down>" "S-<up>"))
  ;; For some commands and buffer sources it is useful to configure the
  ;; :preview-key on a per-command basis using the `consult-customize' macro.
  (consult-customize
   consult-theme :preview-key '(:debounce 0.2 any)
   consult-ripgrep consult-git-grep consult-grep consult-man
   consult-bookmark consult-recent-file consult-xref
   consult-source-bookmark consult-source-file-register
   consult-source-recent-file consult-source-project-recent-file
   ;; :preview-key "M-."
   :preview-key '(:debounce 0.4 any))

  ;; Optionally configure the narrowing key.
  ;; Both < and C-+ work reasonably well.
  (setq consult-narrow-key "<") ;; "C-+"

  ;; Optionally make narrowing help available in the minibuffer.
  ;; You may want to use `embark-prefix-help-command' or which-key instead.
  ;; (keymap-set consult-narrow-map (concat consult-narrow-key " ?") #'consult-narrow-help)

  (autoload 'projectile-project-root "projectile")
  (setq consult-project-function (lambda (_) (projectile-project-root)))
  )

(use-package flyspell
  :ensure nil
  :hook ((text-mode . flyspell-mode)
		 (prog-mode . flyspell-prog-mode))
  :config
  ;; Do we want aspell on linux?
  (setq ispell-program-name "hunspell") ;; Make sure to have it installed.
  (setq ispell-really-hunspell t) ;; Needed for hunspell.
  (setq ispell-dictionary "en_US")
  ;; Add hunspell search paths
  (setq ispell-hunspell-dictionary-alist
        '(("en_US" "[[:alpha:]]" "[^[:alpha:]]" "[']" nil ("-d" "en_US") nil utf-8)))
  (setq flyspell-issue-message-flag nil) ;; Dont send a message for every issue.
  ;; Not sure what this part does:
  ;;(with-eval-after-load 'consult
	;;(define-key consult-mode-map [remap ispell-word] #'consult-flyspell))
  )

(use-package consult-flyspell
  :ensure t
  :after (consult flyspell)
  ;;:bind (:map flyspell-mode-map
			  ;;("C-." . consult-flyspell))
  ;;To correct word directly with `flyspell-correct-word'.
  ;;(setq consult-flyspell-select-function 'flyspell-correct-at-point)

  ;;To correct word directly with `flyspell-correct-word' and jump back to `consult-flyspell'.
  ;;(setq consult-flyspell-select-function (lambda () (flyspell-correct-at-point) (consult-flyspell)))
  )

(use-package projectile
  :ensure t
  :demand t
  :config
  (setq projectile-enable-caching 'persistent)
  (setq projectile-indexing-method 'alien)
  ;;(setq projectile-sort-order 'recently-active)
  ;;(setq projectile-generic-command "fd -e cpp -e h -e ddf -tf --color=never")
  (projectile-mode +1)

  :bind-keymap
  ("C-c p" . projectile-command-map)
  :bind (("C-c r" . my-projectile-related-file))
  )

(use-package my-projectile-tests
  :ensure nil
  :load-path "local-packages"
  :after projectile
  :demand t
  :bind (:map projectile-command-map
              ("c u" . my-projectile-test-project-unit)
              ("c n" . my-projectile-test-project-integration)
              ("c b" . my-projectile-test-project-batch)))

(defun my-configure-markdown-buffer ()
  "Disable expensive features that make Markdown editing sluggish."
  (lsp-bridge-mode -1)
  (setq-local markdown-mode-font-lock-keywords
              (cl-remove-if
               (lambda (keyword)
                 (memq (car-safe keyword)
                       '(markdown-match-bold markdown-match-italic)))
               markdown-mode-font-lock-keywords))
  (font-lock-flush))

(use-package markdown-mode
  :ensure t
  :mode ("README\\.md\\'" . gfm-mode)
  :hook ((markdown-mode . my-configure-markdown-buffer)
         (gfm-mode . my-configure-markdown-buffer))
  :init (setq markdown-command "multimarkdown")
  :bind (:map markdown-mode-map
	      ("C-c C-e" . markdown-do))
  )

(use-package md-preview
  :ensure nil
  :load-path "local-packages"
  :after markdown-mode
  :bind (:map markdown-mode-map
              ("C-c C-v" . md-preview)))

(use-package yasnippet
  :ensure t
  :diminish yas-minor-mode
  :init
  (setq yas-snippet-dirs '("~/.emacs.d/snippets"))
  :config
  (yas-global-mode 1)
  :bind
  (:map yas-minor-mode-map
	("C-c y i" . yas-insert-snippet)        ;; Insert a snippet
        ("C-c y n" . yas-new-snippet)           ;; Create a new snippet
        ("C-c y v" . yas-visit-snippet-file)    ;; Edit a snippet
        ("C-c y l" . yas-describe-tables))      ;; List available snippets
  )

(use-package rg
  :ensure t
  :bind (("M-s s" . my-rg-dwim))
  :config
  (rg-enable-default-bindings)
  (setq compilation-always-kill t)
  )

(defun my-rg-dwim ()
  "Wrapper for rg-dwim that searches in projectile-root/code/DICE/extensions if in TnT project."
  (interactive)
  (let* ((project-root (projectile-project-root))
         (target-dir 
          (if (and project-root (string-match-p "TnT" project-root))
              (expand-file-name "code/DICE/extensions" project-root)
            project-root)))
    ;; Temporarily override rg-project-root to return our target directory
    (cl-letf (((symbol-function 'rg-project-root) 
               (lambda (&rest _) target-dir)))
      (call-interactively 'rg-dwim))))

(use-package p4
  :ensure nil
  :demand t
  :init
  (add-to-list 'load-path (expand-file-name "local-packages" user-emacs-directory)))

(use-package git-gutter
  :ensure t
  :config
  (global-git-gutter-mode +1)
  :custom
  ;; Update git-gutter markers on save
  (git-gutter:update-interval 2)
  ;; Show diff stat in mode-line
  (git-gutter:hide-gutter nil)
  )

;; Async Perforce gutter for files in the TnT Projectile project.
(use-package p4-gutter
  :ensure nil
  :load-path "local-packages"
  :after projectile
  :config
  (global-p4-gutter-mode +1)
  )

;; Dependency for magit, fails to install it on its own.
(use-package with-editor
  :ensure t
  )

(use-package magit
  :ensure t
  :bind (("C-x g" . magit-status)
         ("C-x M-g" . magit-dispatch))
  )

(use-package editorconfig
  :ensure nil ;; because its builtin to emacs since 30.1
  :config
  ;; `editorconfig-mode' puts `editorconfig--get-coding-system' on
  ;; `auto-coding-functions', so every visited file is decoded with the coding
  ;; system EditorConfig declares for it. When `end_of_line = lf' meets a file
  ;; checked out with CRLF (the normal state of a working tree with git
  ;; `core.autocrlf=true' on Windows), the forced -unix decoding leaves a stray
  ;; CR at the end of every line: `^M' litters the buffer, and in the
  ;; `.editorconfig' file itself it also breaks the parser, whose section and
  ;; property regexps are anchored with `$' -- each section header collapses
  ;; into the previous key and every setting is silently dropped, so
  ;; `indent-tabs-mode' keeps its default `t' and Emacs indents with tabs in
  ;; projects that asked for spaces.
  ;;
  ;; Only the EOL half of that coding system is wrong, the charset is still
  ;; worth honouring: drop the EOL part and let Emacs detect it from the
  ;; content as usual. Buffers then show what is really on disk, and saving
  ;; writes back the endings it read instead of rewriting the whole file.
  (define-advice editorconfig--get-coding-system
      (:filter-return (cs) my-editorconfig-autodetect-eol)
    "Ignore `end_of_line' when decoding, auto-detect line endings instead."
    (let ((cs (and cs (coding-system-change-eol-conversion cs nil))))
      ;; `undecided' means EditorConfig asked for nothing but `end_of_line',
      ;; so return nil and leave the remaining detection functions their turn.
      (unless (eq cs 'undecided) cs)))

  (editorconfig-mode 1)
  )

(use-package clang-format
  :ensure t
  :bind (("C-c C-f" . clang-format-region)
		 )
  )

(use-package clipmon
  :config
  ;; clipmon calls `kill-new' on every clipboard change, and `kill-new' fires
  ;; `interprogram-cut-function', which writes the text straight back out to the
  ;; system clipboard. That echo lands as a second entry in Windows clipboard
  ;; history (Win+V) for every single copy. Suppress the write-back for clipmon's
  ;; own handler only -- ordinary copying from Emacs is untouched, and clipmon's
  ;; dedup still works because it compares against the kill ring, not the echo.
  (defun my/clipmon-no-clipboard-writeback (orig &rest args)
    "Let clipmon fill the kill ring without echoing back to the system clipboard."
    (let ((interprogram-cut-function nil))
      (apply orig args)))
  (advice-add 'clipmon--on-clipboard-change :around #'my/clipmon-no-clipboard-writeback)
  (clipmon-mode-start)
  )

(defvar my-lsp-bridge-keymap (make-sparse-keymap)
  "Keymap for my custom lsp-bridge bindings.")

(defvar-local my-lsp-bridge-hover-timer nil
  "Idle timer for C and C++ symbol hover.")

(defvar-local my-lsp-bridge-hover-dismissed nil
  "Point and buffer change tick where automatic hover was dismissed.")

(defvar-local my-lsp-bridge-quit-command nil
  "Non-nil while handling C-g in this buffer.")

(defun my-lsp-bridge-hover-dismissed-p ()
  "Return non-nil if automatic hover is dismissed at point."
  (and my-lsp-bridge-hover-dismissed
       (equal my-lsp-bridge-hover-dismissed
              (cons (point) (buffer-chars-modified-tick)))))

(defun my-lsp-bridge-popup-documentation ()
  "Show documentation even when automatic hover was dismissed."
  (interactive)
  (setq my-lsp-bridge-hover-dismissed nil)
  (lsp-bridge-popup-documentation))

(defun my-lsp-bridge-popup-documentation-unless-dismissed (original &rest args)
  "Ignore delayed hover responses after C-g; otherwise call ORIGINAL with ARGS."
  (unless (with-current-buffer (window-buffer (selected-window))
            (my-lsp-bridge-hover-dismissed-p))
    (apply original args)))

(defun my-lsp-bridge-preserve-highlight-on-quit (original)
  "Call ORIGINAL except when C-g should leave C/C++ highlights in place."
  (unless (and my-lsp-bridge-quit-command
               (memq major-mode '(c-mode c++-mode c-ts-mode c++-ts-mode))
               (bound-and-true-p lsp-bridge-mode)
               lsp-bridge-enable-document-highlight)
    (funcall original)))

(defun my-lsp-bridge-dismiss-hover-on-quit ()
  "Dismiss automatic hover on C-g without stopping document highlights."
  (setq my-lsp-bridge-quit-command (eq this-command 'keyboard-quit))
  (when my-lsp-bridge-quit-command
    (when my-lsp-bridge-hover-timer
      (cancel-timer my-lsp-bridge-hover-timer))
    (setq my-lsp-bridge-hover-timer nil
          my-lsp-bridge-hover-dismissed
          (cons (point) (buffer-chars-modified-tick)))
    (lsp-bridge-hide-doc-tooltip)))

(defun my-lsp-bridge-activate-c-family-display ()
  "Enable C and C++ display modes once lsp-bridge is ready."
  (when (lsp-bridge-call-file-api-p)
    (unless lsp-bridge-breadcrumb-mode
      (lsp-bridge-breadcrumb-mode 1))))

(defun my-lsp-bridge-hover-at-point (buffer position)
  "Show hover in BUFFER if point is still at POSITION."
  (when (buffer-live-p buffer)
    (with-current-buffer buffer
      (setq my-lsp-bridge-hover-timer nil)
      (when (and (eq (window-buffer (selected-window)) buffer)
                 (bound-and-true-p lsp-bridge-mode))
        (my-lsp-bridge-activate-c-family-display)
        (when (and (= (point) position)
                   (bounds-of-thing-at-point 'symbol)
                   (not (my-lsp-bridge-hover-dismissed-p)))
          (lsp-bridge-popup-documentation))))))

(defun my-lsp-bridge-schedule-hover ()
  "Schedule symbol hover after a short pause in a C or C++ buffer."
  (when my-lsp-bridge-hover-timer
    (cancel-timer my-lsp-bridge-hover-timer))
  (setq my-lsp-bridge-hover-timer nil)
  (unless (my-lsp-bridge-hover-dismissed-p)
    (setq my-lsp-bridge-hover-dismissed nil)
    (setq my-lsp-bridge-hover-timer
          (run-with-idle-timer 0.7 nil #'my-lsp-bridge-hover-at-point
                               (current-buffer) (point)))))

(defun my-lsp-bridge-enable-c-family-features ()
  "Enable C and C++ language-server display features in this buffer."
  (add-hook 'pre-command-hook #'my-lsp-bridge-dismiss-hover-on-quit nil t)
  (add-hook 'post-command-hook #'my-lsp-bridge-schedule-hover nil t)
  (add-hook 'lsp-bridge-mode-hook #'my-lsp-bridge-cleanup-c-family-display nil t)
  (setq-local lsp-bridge-enable-document-highlight t)
  (when lsp-bridge-mode
    (lsp-bridge-enable-document-highlight-timer)
    (lsp-bridge-document-highlight-setup)))

(defvar my-lsp-bridge-python-checked nil
  "Non-nil once `lsp-bridge-python-command' has been validated.")

(defun my-lsp-bridge-python-environment ()
  "Return `process-environment' without variables that leak foreign modules.
Shells such as DICE fbenv set PYTHONPATH to packages built for another
Python, which breaks lsp-bridge's dependencies."
  (append '("PYTHONPATH" "PYTHONHOME") process-environment))

(defun my-lsp-bridge-python-usable-p (python)
  "Return non-nil if PYTHON can import lsp-bridge's core dependencies."
  (let ((process-environment (my-lsp-bridge-python-environment)))
    (eq 0 (ignore-errors
            (call-process python nil nil nil "-c"
                          "import epc, orjson, sexpdata, six")))))

(defun my-lsp-bridge-python-candidates ()
  "Return Python executables on `exec-path', in search order."
  (delete-dups
   (cl-loop for dir in exec-path
            nconc (cl-loop for name in '("python3" "python")
                           for exe = (locate-file name (list dir) exec-suffixes
                                                  #'file-executable-p)
                           when exe collect exe))))

(defun my-lsp-bridge-select-python ()
  "Point `lsp-bridge-python-command' at a Python with lsp-bridge's dependencies."
  (unless my-lsp-bridge-python-checked
    (setq my-lsp-bridge-python-checked t)
    (unless (and lsp-bridge-python-command
                 (my-lsp-bridge-python-usable-p lsp-bridge-python-command))
      (if-let ((python (cl-find-if #'my-lsp-bridge-python-usable-p
                                   (my-lsp-bridge-python-candidates))))
          (setq lsp-bridge-python-command python)
        (message "lsp-bridge: no Python with epc/orjson/sexpdata/six found")))))

(defun my-lsp-bridge-start-process-isolated (orig-fn &rest args)
  "Start lsp-bridge with a usable Python and a clean Python environment.
ORIG-FN is `lsp-bridge-start-process', called with ARGS."
  (my-lsp-bridge-select-python)
  (let ((process-environment (my-lsp-bridge-python-environment)))
    (apply orig-fn args)))

(defun my-lsp-bridge-cleanup-c-family-display ()
  "Remove C and C++ display modes when `lsp-bridge-mode' is disabled."
  (unless lsp-bridge-mode
    (when lsp-bridge-breadcrumb-mode
      (lsp-bridge-breadcrumb-mode -1))))

(use-package lsp-bridge
  :load-path "~/lsp-bridge"
  :demand t
  :bind
  (("M-." . my-lsp-bridge-find-def-with-xref)
   )
  :hook ((c-mode . my-lsp-bridge-enable-c-family-features)
         (c++-mode . my-lsp-bridge-enable-c-family-features)
         (c-ts-mode . my-lsp-bridge-enable-c-family-features)
         (c++-ts-mode . my-lsp-bridge-enable-c-family-features))
  :init
  (define-key global-map (kbd "C-c l") my-lsp-bridge-keymap)
  (define-key my-lsp-bridge-keymap (kbd "q") #'lsp-bridge-restart-process)
  (define-key my-lsp-bridge-keymap (kbd "w") #'lsp-bridge-rename)
  (define-key my-lsp-bridge-keymap (kbd "f") #'lsp-bridge-code-format)
  (define-key my-lsp-bridge-keymap (kbd "p") #'lsp-bridge-peek)
  (define-key my-lsp-bridge-keymap (kbd "a") #'lsp-bridge-code-action)
  (define-key my-lsp-bridge-keymap (kbd "r") #'lsp-bridge-find-references)
  (define-key my-lsp-bridge-keymap (kbd "s") #'lsp-bridge-workspace-list-symbol-at-point)
  (define-key my-lsp-bridge-keymap (kbd "t") #'lsp-bridge-workspace-list-symbols)
  (define-key my-lsp-bridge-keymap (kbd "h") #'my-lsp-bridge-popup-documentation)

  :config
  (advice-add 'lsp-bridge-start-process :around
              #'my-lsp-bridge-start-process-isolated)
  (advice-add 'lsp-bridge-popup-documentation--callback :around
              #'my-lsp-bridge-popup-documentation-unless-dismissed)
  (advice-add 'lsp-bridge-document-highlight-cleanup :around
              #'my-lsp-bridge-preserve-highlight-on-quit)
  (setq lsp-bridge-get-project-path-by-filepath
        (lambda (filepath)
          (let* ((file (file-truename filepath))
                 (projectile-root (locate-dominating-file file ".projectile"))
                 (git-root (locate-dominating-file file ".git"))
                 (root (or projectile-root git-root)))
            (if root
                (directory-file-name (file-truename root))
              (directory-file-name (file-name-directory file))))))
  (setq lsp-bridge-enable-signature-help t)
  (global-lsp-bridge-mode)
  (setq lsp-bridge-enable-inlay-hint t)
  (setq lsp-bridge-enable-hover-diagnostic t)

  (defun my-lsp-bridge-find-def-with-xref ()
	  "Use lsp-bridge-find-def but with xref mark integration."
	(interactive)
	(xref-push-marker-stack)
	(lsp-bridge-find-def))
  )

(defvar my-gptel-keymap (make-sparse-keymap)
  "Keymap for my custom gptel bindings.")


(use-package gptel
  :ensure t
  :init
  (define-key global-map (kbd "C-c e") my-gptel-keymap)
  (define-key my-gptel-keymap (kbd "q") #'gptel-abort)
  (define-key my-gptel-keymap (kbd "c") #'gptel-context-remove-all)
  (define-key my-gptel-keymap (kbd "a") #'gptel-add)
  (define-key my-gptel-keymap (kbd "r") #'gptel-rewrite)
  (define-key my-gptel-keymap (kbd "e") #'gptel)
  (define-key my-gptel-keymap (kbd "m") #'gptel-menu)
  :config
  (if (string-match "DICE" (system-name))
	  ;; then
      (setq
	   gptel-model 'claude-sonnet-4.5
	   gptel-backend (gptel-make-gh-copilot "Copilot"))
	;; else
	(setq gptel-model 'lmstudio
		  gptel-backend
		  (gptel-make-openai "LM-Studio"
			:stream t
			:protocol "http"
			:host "localhost:1234"
			:models '(lmstudio))))
  ;; Optional: auto-wrap responses for readability:
  (defun my-gptel-fill-buffer (&rest _)
    (save-excursion
      (fill-region (point-min) (point-max))))
  (gptel-make-openai
	 "zai"
	:stream t
	:protocol "https"
	:host "api.z.ai"
	:endpoint "/api/paas/v4/chat/completions"
	:key (getenv "ZAI_API_KEY")
	:models '(glm-4.6 glm-4.5 glm-4.5-air)
	)

  (add-hook 'gptel-post-response-functions #'my-gptel-fill-buffer)
  )

(use-package org
  :hook (org-mode . visual-line-mode)
  )

(use-package symbol-overlay
  :ensure t
  :config
  (global-set-key (kbd "M-i") symbol-overlay-map)
  (define-key symbol-overlay-map (kbd "c") 'symbol-overlay-remove-all)
  )

(use-package lua-mode
  :ensure t
  )

(use-package protobuf-mode
  :ensure t
  )

(use-package ansi-color
  :ensure nil ;; it's built-in, no need to install
  :hook (compilation-filter . my/ansi-colorize-compilation-buffer)
  :config
  (defun my/ansi-colorize-compilation-buffer ()
    (let ((inhibit-read-only t))
      (ansi-color-apply-on-region compilation-filter-start (point)))))

(use-package cmake-mode
  :ensure t
;;  :bind (:map cmake-mode-map
;;			 ("C-c n" . my-projectile-build-project)
;;			 ("C-c l" . my-projectile-configure-project))
  )

(use-package ace-jump-mode
  :ensure t
  :init
  :bind (:map global-map
			  ("C-c SPC" . ace-jump-mode)
			  ("C-x SPC" . ace-jump-mode-pop-mark))
  )

;; https://github.com/casouri/tree-sitter-module
(use-package treesit
  :ensure nil
  :config
  ;;(setq treesit-language-source-alist
	;;	'((cpp "https://github.com/tree-sitter/tree-sitter-cpp" "v0.23.4")))
  ;; Optionally remap modes to use tree-sitter versions
  ;;(setq major-mode-remap-alist
  ;;      '((c++-mode . c++-ts-mode)
  ;;        (c-mode . c-ts-mode)))
  )

(use-package ddf-ts-mode
  :ensure nil
  :load-path "local-packages"
  :mode ("\\.ddf\\'" . ddf-ts-mode))

;; Load tree-sitter utilities (C++ symbol browsing with consult)
(use-package treesit-utils
  :ensure nil
  :load-path "local-packages"
  ;; Kept as fallback; primary keybinding is now symbols-server-find-symbols
  )

;; Load symbols-server client (C++ symbol server over JSON-stdio)
(use-package symbols-server
  :ensure nil
  :load-path "local-packages"
  :demand t ; installs save and xref hooks when loaded
  :bind(
        ("M-s M-s" . symbols-server-find-symbols)
        )
  )

(use-package scala-mode
  :interpreter
  ("scala" . scala-mode))

(use-package powershell
  :ensure t)

(when (string-match "DICE" (system-name))
  (use-package copilot
    :ensure t
    :preface
    (defconst my-copilot-max-buffer-size (* 1024 1024)
      "Maximum buffer size in bytes for automatic Copilot integration.")

    (defun my-copilot-buffer-too-large-p ()
      "Return non-nil if the whole buffer exceeds the Copilot size limit."
      (save-restriction
        (widen)
        (> (1- (position-bytes (point-max))) my-copilot-max-buffer-size)))

    (defun my-copilot-enable-if-small ()
      "Enable Copilot only in buffers within the size limit."
      (unless (my-copilot-buffer-too-large-p)
        (copilot-mode 1)))

    (defun my-copilot-enforce-buffer-size-limit (&rest _)
      "Disable Copilot if an edit makes the buffer exceed the size limit."
      (when (and copilot-mode (my-copilot-buffer-too-large-p))
        (copilot-mode -1)
        (message "Copilot disabled: buffer exceeds 1 MiB")))

    (defun my-copilot-size-limit-setup ()
      "Maintain the buffer-size guard when Copilot is toggled."
      (if copilot-mode
          (progn
            ;; Run after change tracking so unregistering its tracker is safe.
            (add-hook 'after-change-functions
                      #'my-copilot-enforce-buffer-size-limit t t)
            (my-copilot-enforce-buffer-size-limit))
        (remove-hook 'after-change-functions
                     #'my-copilot-enforce-buffer-size-limit t)))

    :hook ((prog-mode . my-copilot-enable-if-small)
           (copilot-mode . my-copilot-size-limit-setup))
    :config
    (remove-hook 'prog-mode-hook #'copilot-mode)
    (setq copilot-indent-offset-warning-disable t)
    (setq copilot-max-char-warning-disable t)
    (dolist (buffer (buffer-list))
      (with-current-buffer buffer
        (when (bound-and-true-p copilot-mode)
          (my-copilot-size-limit-setup))))
    :bind (:map copilot-completion-map
                ("<tab>" . copilot-accept-completion)
                ("TAB" . copilot-accept-completion)
                ("C-<tab>" . copilot-accept-completion-by-word)
                ("C-TAB" . copilot-accept-completion-by-word)
                ("C-n" . copilot-next-completion)
                ("C-p" . copilot-previous-completion))))

;; -------------------------------------------------------------------
;; run-exe

;; Define history variables so they are properly scoped
(defvar run-exe-last-path nil "Last used executable path for run-exe.")
(defvar run-exe-last-args nil "Last used arguments for run-exe.")

(defun run-exe (exe-path &optional args)
  "Run an executable at EXE-PATH with optional ARGS, capture stdout, stderr, and exit code, and display in a buffer."
  (interactive
   (let* ((base-dir (or run-exe-last-path default-directory))
          (path (read-file-name
                 "Path to executable: "
                 base-dir
                 run-exe-last-path
                 t))
          (arg-string (read-string
                       "Arguments (space-separated): "
                       nil ; history
                       run-exe-last-args)))
     ;; Store the values for the next run
     (setq run-exe-last-path path)
     (setq run-exe-last-args arg-string)
     ;; Return the arguments for the function
     (list path arg-string)))

  (let* (;; Split arguments only if the string is not nil or empty
         (arg-list (if (and args (not (string-blank-p args))) (split-string args " " t) nil))
         (buffer-name (concat "*run-exe: " (file-name-nondirectory exe-path) "*"))
         (output-buffer (get-buffer-create buffer-name))
         (exit-code 0))

    ;; Switch to the output buffer to prepare it
    (with-current-buffer output-buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert (format "Running: %s %s\n" exe-path (or args "")))
        (insert "--- stdout & stderr ---\n\n")))

    ;; --- KEY FIX ---
    ;; Run the process directly, sending output to our buffer.
    ;; The third argument to call-process is DESTINATION.
    ;; By providing a list `(BUFFER T)`, we instruct it to send
    ;; both stdout and stderr to our buffer.
    (setq exit-code (apply #'call-process exe-path nil `(,output-buffer t) nil arg-list))

    ;; Switch back to the output buffer to add final info and display it
    (with-current-buffer output-buffer
      (let ((inhibit-read-only t))
        (goto-char (point-max)) ; Go to the end to append
        (insert "\n--- Process Finished ---\n")
        (insert (format "Exit code: %d\n" exit-code))
        (goto-char (point-min)) ; Go to the top for the user
        (special-mode))) ; A simple mode for output buffers

    (display-buffer output-buffer)
    (message "Executable '%s' finished with exit code: %d" (file-name-nondirectory exe-path) exit-code)))

;; -------------------------------------------------------------------
;; run-exe-async

;; Define the sentinel function first, as it will be referenced by run-exe-async
(defun run-exe-async--sentinel (process event)
  "Process sentinel for `run-exe-async'. Appends exit status to the buffer."
  (let ((buffer (process-buffer process))
        (exit-status-info nil))
    (cond
     ((string-match "\\(finished\\|exited\\|signal\\)" event)
      (setq exit-status-info
            (format "\n--- Process %s %s --- Exit code: %s\n"
                    (process-name process)
                    (replace-regexp-in-string "\n$" "" event)
                    (process-exit-status process))))
     )
    (when (and exit-status-info buffer (buffer-live-p buffer))
      (with-current-buffer buffer
        (let ((buffer-read-only nil))
          (goto-char (point-max))
          (insert exit-status-info)
          (goto-char (point-max))
          (setq mode-line-process nil) ; Clear process from mode-line on exit
          )))))

;; Variable to store the last used arguments (list of strings)
(defvar run-exe-async--last-args nil
  "List of strings representing the last arguments used by `run-exe-async`.")

(defun run-exe-async (exe-path &optional args)
  "Run EXE-PATH asynchronously with optional ARGS (list of strings).

Capture stdout/stderr in real-time into a buffer named after
the executable (*myprogram.exe-output*). Append the exit code
upon completion.

When called INTERACTIVELY:
- Prompts for the executable path.
- Prompts for arguments, suggesting the last used arguments
  (from `run-exe-async--last-args`) as the default value.
- The arguments provided interactively are remembered for the next call.

When called PROGRAMMATICALLY:
- If ARGS is provided (non-nil list), these args are used and
  remembered as the 'last arguments' for the next interactive call.
- If ARGS is nil, the command runs with no arguments, and the
  'last arguments' suggestion is NOT updated.

Returns the process object on success, nil on failure to start."

  ;; --- Interactive Argument Handling ---
  (interactive
   (let* ((base-dir (or run-exe-last-path default-directory))
		  (path (read-file-name
				 "Path to executable: "
				 base-dir
				 run-exe-last-path
				 t))
		  (arg-string (read-string
					   "Arguments (space-separated): "
					   run-exe-last-args)))
	 (list path arg-string)))

  ;; --- Main Function Body ---

  ;; Basic check (using the provided exe-path)
  (unless (file-exists-p exe-path)
    (message "Error: File does not exist: %s" exe-path)
    (error "File not found: %s" exe-path))

  (when (and (not (called-interactively-p 'any)) exe-path)
	(setq run-exe-last-path exe-path))
  (when (and (not (called-interactively-p 'any)) args)
	(setq run-exe-last-args args))

  ;; Normalize path just for internal consistency/display
  (let* ((normalized-path (expand-file-name exe-path))
         (filename (file-name-nondirectory normalized-path))
         (process-name filename)
         (buffer-name (format "*%s-output*" filename))
         (output-buffer (get-buffer-create buffer-name))
         (process nil))

    ;; Prepare and display the output buffer
    (with-current-buffer output-buffer
      (let ((buffer-read-only nil))
        (erase-buffer)
        (insert (format "--- Starting: %s %s ---\nCommand: %s\nArguments: %s\n\n"
                        (format-time-string "%Y-%m-%d %H:%M:%S")
                        process-name
                        normalized-path
                        ;; Use the 'args' passed to the function body
                        (if args (mapconcat #'identity args " ") "<none>")))
        (goto-char (point-max))
        (setq buffer-read-only nil)))
    (display-buffer output-buffer)

    ;; Start the process
    (condition-case err
        (progn
          ;; Use the 'args' passed to the function body
		  (message "woah 1")
          (setq process (apply #'start-process
                               process-name output-buffer normalized-path args))
		  (message "woah 2")
          (set-process-sentinel process #'run-exe-async--sentinel)
		  (message "woah 3")
          (with-current-buffer output-buffer
            (setq mode-line-process `(:propertize ,process-name help-echo "Process Info")))
		  (message "woah 4")
          (message "Process '%s' started asynchronously (Args: %s)."
                   process-name (if args (prin1-to-string args) "<none>")))
      (error (message "Error starting process '%s': %s" normalized-path err)
             (with-current-buffer output-buffer
               (let ((buffer-read-only nil))
                 (goto-char (point-max))
                 (insert (format "\n--- ERROR starting process: %s ---" err))))
             (setq process nil)))
    process))

(defun my-make-file-writable ()
  "Make the current buffer's file writable (clear read-only file status).
Works on both Windows and Linux."
  (interactive)
  (let ((file (buffer-file-name)))
    (if (not file)
        (message "Buffer is not visiting a file!")
      (set-file-modes file
                      (file-modes-symbolic-to-number "u+w" (file-modes file)))
      (read-only-mode -1)
      (message "File '%s' is now writable." file))))

(defun my-projectile-related-file ()
  "Open the C++ file that corresponds to the one you are editing.

This command switches between source and header files, handling
`Impl` suffixes. For example, it can switch between `Foo.h` and
`Foo.cpp` or `FooImpl.cpp`.

* If exactly one match exists – open it automatically.
* If several matches exist – present a completing-read list.

The search is performed in the current Projectile project. If the
file is not part of a project or has an unsupported extension,
the command signals an error."
  (interactive)
  ;; 1. Grab the name/extension of the current buffer.
  (let* ((buf-file   (buffer-file-name))
         (ext        (and buf-file (file-name-extension buf-file)))
         (base       (and ext (file-name-base buf-file))))
    (unless (and base
                 (member ext '("cpp" "hpp" "h")))
      (user-error "This command only works on .cpp, .hpp, or .h files"))

    ;; 2. Compute target extensions and base names.
    (let* ((target-exts (if (string= ext "cpp")
                            '("hpp" "h")
                          '("cpp")))
           (target-bases (if (string-suffix-p "Impl" base)
                             (list base (string-remove-suffix "Impl" base))
                           (list base (concat base "Impl"))))
           (project-root   (or (projectile-acquire-root)
                               (user-error "Not in a Projectile project")))
           (all-files      (projectile-project-files project-root))
           ;; Keep files with a target base name and extension.
           (candidates     (cl-remove-if-not
                            (lambda (f)
                              (and (member (file-name-extension f) target-exts)
                                   (member (file-name-base f) target-bases)))
                            all-files)))

      (cond
       ((null candidates)
        (user-error "No corresponding file found for `%s`" base))

       ((= (length candidates) 1)
        (find-file (expand-file-name (car candidates) project-root))
        (message "Opened %s" (car candidates)))

       (t
        (let ((choice (completing-read "Select file: " candidates nil t)))
          (when choice
            (find-file (expand-file-name choice project-root))
            (message "Opened %s" choice))))))))

(defvar compilation-read-command)

(defun my-projectile-configure-project ()
  "Configure the current project using CMake with Ninja for Debug build."
  (interactive)
  (let ((compilation-read-command nil) ;; disable prompt
        (command-map (if (projectile--cache-project-commands-p) projectile-compilation-cmd-map)))
    (projectile--run-project-cmd "cmake -DCMAKE_EXPORT_COMPILE_COMMANDS=ON -DCMAKE_BUILD_TYPE=Debug -G \"Ninja\" -B build" command-map
                                 :show-prompt t
                                 :prompt-prefix "Compile command: "
                                 :save-buffers t
                                 :use-comint-mode projectile-compile-use-comint-mode)))

(defun my-projectile-build-project ()
  "Compile the current project using 'cmake --build build'."
  (interactive)
  (let ((compilation-read-command nil) ;; disable prompt
        (command-map (if (projectile--cache-project-commands-p) projectile-compilation-cmd-map)))
    (projectile--run-project-cmd "cmake --build build" command-map
                                 :show-prompt nil
                                 :prompt-prefix "Compile command: "
                                 :save-buffers t
                                 :use-comint-mode projectile-compile-use-comint-mode)))

(defun smarter-begining-of-line ()
  "Move point to first non-whitespace character or beginning of line."
  (interactive)
  (let ((pt (point)))
    (back-to-indentation)
    (when (eq pt (point))
	  (beginning-of-line))))


(defun mark-sexp-at-point ()
  "Like running backward-sexp, then forward sexp and mark."
  (interactive)
  (forward-sexp)
  (set-mark-command nil)
  (backward-sexp))

(defun move-line-up ()
  "Move the current line up one line."
  (interactive)
  (transpose-lines 1)
  (forward-line -2)
  (indent-according-to-mode))

(defun move-line-down ()
  "Move the current line down one line."
  (interactive)
  (forward-line 1)
  (transpose-lines 1)
  (forward-line -1)
  (indent-according-to-mode))

(defun copy-file-name ()
  "Copy the current file's filename to clipboard."
  (interactive)
  (if buffer-file-name
	  (progn
		(kill-new buffer-file-name)
		buffer-file-name)
	nil))

(defun my-copy-reference-to-here ()
  "Copy a file reference with line number to the clipboard.
Format: @Code/path/to/file.cpp L355, relative to projectile project root."
  (interactive)
  (if buffer-file-name
      (let* ((root (or (and (fboundp 'projectile-project-root)
                            (projectile-project-root))
                       (user-error "Not in a Projectile project")))
             (rel (file-relative-name buffer-file-name root))
             (rel-native (if (eq system-type 'windows-nt)
                             (replace-regexp-in-string "/" "\\\\" rel)
                           (replace-regexp-in-string "\\\\" "/" rel)))
             (line (line-number-at-pos))
             (ref (format "@%s L%d" rel-native line)))
        (kill-new ref)
        (message "Copied: %s" ref))
    (user-error "Buffer is not visiting a file")))

(defun create-cpp-include (file-path)
  "Create a c++ include from file path."
  (interactive "fFile path: ")
  (let* ((normalized-path (replace-regexp-in-string "\\\\" "/" file-path))
		 (public-pos (string-match "/Public/" normalized-path))
		 (code-pos (string-match "/Code/" normalized-path))
		 (include-path
		  (cond
		   (public-pos
			(substring normalized-path
					   (+ public-pos (length "/Public/"))))
		   (code-pos
			(substring normalized-path
					   (+ code-pos (length "/Code/"))))
		   (t normalized-path))))
	(kill-new (format "#include <%s>" include-path)))
  )

(defun create-cpp-include-from-current-buffer ()
  "Create a c++ include for the current buffer."
  (interactive)
  (create-cpp-include (copy-file-name))
  )
