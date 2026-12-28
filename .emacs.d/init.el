(setq inhibit-startup-message t)
(setq ring-bell-function 'ignore)
(scroll-bar-mode -1)
(tool-bar-mode -1)
(tooltip-mode -1)
(set-fringe-mode 20)
(menu-bar-mode -1)
(keymap-global-set "<escape>" 'keyboard-escape-quit)

(global-display-line-numbers-mode t)
(setq display-line-numbers-type 'relative)
(column-number-mode)

(set-default-coding-systems 'utf-8)
(prefer-coding-system 'utf-8)
(set-terminal-coding-system 'utf-8)
(set-keyboard-coding-system 'utf-8)

;; Increase how much data Emacs reads from the LSP process to 1MB
(setq read-process-output-max (* 1024 1024))

;; Increase the garbage collection threshold to 100MB to prevent stuttering
(setq gc-cons-threshold 100000000)

;; Scrolling
(setq scroll-margin 5)              ; Keep 5 lines visible above/below point
(setq scroll-conservatively 101)    ; Scroll line-by-line instead of recentering
(setq scroll-step 1)                ; Scroll one line at a time

;; Tab Width
(setq-default tab-width 4)
(add-hook 'prog-mode-hook
          (lambda ()
            (setq-local indent-tabs-mode nil)))

;; Truncate Lines
(add-hook 'prog-mode-hook
          (lambda ()
            (setq-local truncate-lines t)))

;; Windows GUI Emacs can find git.exe through Git/cmd, but Git's Unix
;; utilities (including diff.exe) live in Git/usr/bin instead.
(when (eq system-type 'windows-nt)
  (let ((git-usr-bin "C:/Program Files/Git/usr/bin"))
    (when (file-directory-p git-usr-bin)
      (add-to-list 'exec-path git-usr-bin)
      (setenv "PATH"
              (concat git-usr-bin ";" (getenv "PATH"))))))

;; macOS/Linux GUI Emacs may not inherit the login shell environment, so
;; import the executable path and related variables from the login shell.
(when (memq system-type '(darwin gnu/linux))
  (use-package exec-path-from-shell
    :ensure t
    :config
    (setq exec-path-from-shell-arguments '("-i" "-l"))
    (exec-path-from-shell-copy-envs
     '("PATH"
       "GOPATH"
       "JAVA_HOME"
       "DOTNET_ROOT"
       "NVM_DIR"))))

(defvar void/default-font-size 115)
(defvar void/my-ui-font (if (eq system-type 'windows-nt) "Segoe UI" "Cantarell"))

;; Font Config
(set-face-attribute 'default nil :font "JetBrainsMono NF" :height void/default-font-size)

;; Set the fixed pitch face
(set-face-attribute 'fixed-pitch nil :font "JetBrainsMono NF" :height void/default-font-size)

;; Set the variable pitch face
(set-face-attribute 'variable-pitch nil
  		            :font void/my-ui-font
  		            :height void/default-font-size
  		            :weight 'regular)

;; Better emoji/symbol fallback on Windows
(when (eq system-type 'windows-nt)
  (set-fontset-font t 'emoji
                    (font-spec :family "Segoe UI Emoji")
                    nil 'prepend)

  (set-fontset-font t 'symbol
                    (font-spec :family "Segoe UI Symbol")
                    nil 'append))

(org-babel-do-load-languages
 'org-babel-load-languages
 '((emacs-lisp . t)
   (python . t)))

(setq org-confirm-babel-evaluate nil)

(defun void/org-babel-tangle-config ()
  "Automatically tangle the Org file when saved."
  (when (string-equal (file-name-nondirectory (buffer-file-name)) "Emacs.org")
    (let ((org-confirm-babel-evaluate nil))
      (org-babel-tangle))))

(add-hook 'org-mode-hook 
          (lambda () 
            (add-hook 'after-save-hook #'void/org-babel-tangle-config nil t)))

(require 'package)

;; Git for Windows GPG expects /c/... instead of C:/... for --homedir.
(when (and (eq system-type 'windows-nt)
           (file-equal-p (executable-find "gpg") "C:/Program Files/Git/usr/bin/gpg.exe")
           (string-match "^[A-Za-z]:/" package-gnupghome-dir))
  (setq package-gnupghome-dir
        (concat "/" (downcase (substring package-gnupghome-dir 0 1))
                (substring package-gnupghome-dir 2))))

(setq package-archives '(("melpa" . "https://melpa.org/packages/")
			 ("org" . "https://orgmode.org/elpa/")
			 ("elpa" . "https://elpa.gnu.org/packages/")))

(package-read-all-archive-contents)
(unless package-archive-contents
  (package-refresh-contents))

;; Initialize use-package on non-linux platforms
(unless (package-installed-p 'use-package)
  (package-install 'use-package))
(require 'use-package)
(setq use-package-always-ensure t)

(dolist (mode '(org-mode-hook
                term-mode-hook
                eshell-mode-hook))
  (add-hook mode(lambda () (display-line-numbers-mode 0))))

(add-hook 'image-mode-hook
          (lambda ()
            (display-line-numbers-mode -1)))

;; Set faces for heading levels
(with-eval-after-load 'org-faces
  (dolist (face '((org-level-1 . 1.2)
		          (org-level-2 . 1.1)
		          (org-level-3 . 1.05)
		          (org-level-4 . 1.0)
		          (org-level-5 . 1.1)
		          (org-level-6 . 1.1)
		          (org-level-7 . 1.1)
		          (org-level-8 . 1.1)))
    (set-face-attribute (car face) nil :font void/my-ui-font :weight 'regular :height (cdr face))))

;; Ensure that anything that should be fixed-pitch in Org files appears that way
(with-eval-after-load 'org
  (set-face-attribute 'org-block nil :foreground nil :inherit 'fixed-pitch)
  (set-face-attribute 'org-code nil   :inherit '(shadow fixed-pitch))
  (set-face-attribute 'org-table nil   :inherit '(shadow fixed-pitch))
  (set-face-attribute 'org-verbatim nil :inherit '(shadow fixed-pitch))
  (set-face-attribute 'org-special-keyword nil :inherit '(font-lock-comment-face fixed-pitch))
  (set-face-attribute 'org-meta-line nil :inherit '(font-lock-comment-face fixed-pitch))
  (set-face-attribute 'org-checkbox nil :inherit 'fixed-pitch))

(defun void/org-mode-visual-fill ()
  (setq visual-fill-column-width 200
	    visual-fill-column-center-text t)
  (visual-fill-column-mode 1))

(defun void/org-mode-setup ()
  (electric-indent-local-mode 1)
  (variable-pitch-mode 1)
  (visual-line-mode 1))

(use-package atom-one-dark-theme
  :ensure t
  :config
  (load-theme 'atom-one-dark t))

(use-package command-log-mode)

(use-package ivy
  :bind (("C-s" . swiper)
         :map ivy-minibuffer-map
         ("TAB" . ivy-alt-done)	
         ("C-l" . ivy-alt-done)
         ("C-j" . ivy-next-line)
         ("C-k" . ivy-previous-line)
         :map ivy-switch-buffer-map
         ("C-k" . ivy-previous-line)
         ("C-l" . ivy-done)
         ("C-d" . ivy-switch-buffer-kill)
         :map ivy-reverse-i-search-map
         ("C-k" . ivy-previous-line)
         ("C-d" . ivy-reverse-i-search-kill))
  :config
  (ivy-mode 1))

(use-package counsel
  :bind (("M-x" . counsel-M-x)
    	 ("C-x b" . counsel-ibuffer)
    	 ("C-x C-f" . counsel-find-file)
    	 :map minibuffer-local-map
    	 ("C-r" . 'counsel-minibuffer-history))
  :config
  (setq ivy-initial-inputs-alist nil))

(use-package doom-modeline
  :ensure t
  :init (doom-modeline-mode 1)
  :custom ((doom-modeline-height 15)))

(use-package all-the-icons)

(use-package rainbow-delimiters
  :hook (prog-mode . rainbow-delimiters-mode))

(use-package which-key
  :init (which-key-mode)
  :diminish which-key-mode
  :config
  (setq which-key-idle-delay 0.2))

(use-package ivy-rich
  :init
  (ivy-rich-mode 1))

(use-package helpful
  :custom
  (counsel-describe-function-function #'helpful-callable)
  (counsel-describe-variable-function #'helpful-variable)
  :bind
  ([remap describe-function] . counsel-describe-function)
  ([remap describe-command] . helpful-command)
  ([remap describe-variable] . counsel-describe-variable)
  ([remap describe-key] . helpful-key))

(use-package doom-themes)

(use-package general
  :ensure t
  :after (evil which-key)
  :config
  (general-create-definer void/leader-keys
    :keymaps '(normal visual)
    :prefix "SPC"
    :global-prefix "C-SPC")
  
  (void/leader-keys
    "t"  '(:ignore t :which-key "toggles")
    "tt" '(counsel-load-theme :which-key "choose theme")
    ;; New bindings for docs
    "k"  '(:ignore t :which-key "docs")
    "ki" '(lsp-ui-doc-show :which-key "show hover doc")))

(use-package evil
  :ensure t
  :demand t
  :init
  (setq evil-want-integration t)
  (setq evil-want-keybinding nil)
  (setq evil-want-C-u-scroll t)
  (setq evil-want-C-i-jump nil)
  :config
  (evil-mode 1)
  (define-key evil-insert-state-map (kbd "C-g") 'evil-normal-state)
  (define-key evil-insert-state-map (kbd "C-h") 'evil-delete-backward-char-and-join)
                                        ; Use visual line motions even outside of visual-line-mode buffers
  (evil-global-set-key 'motion "j" 'evil-next-visual-line)
  (evil-global-set-key 'motion "k" 'evil-previous-visual-line)
  (evil-set-initial-state 'messages-buffer-mode 'normal)
  (evil-set-initial-state 'dashboard-mode 'normal)
  :custom ((evil-undo-system 'undo-redo)))

(use-package evil-collection
  :after evil
  :config
  (evil-collection-init))

(use-package hydra)
(defhydra hydra-text-scale (:timeout 6)
  "scale text"
  ("j" text-scale-increase "in")
  ("k" text-scale-decrease "out")
  ("f" nil "finished" :exit t))

(void/leader-keys
  "ts" '(hydra-text-scale/body :which-key "scale text"))

(use-package ivy-hydra
  :after (ivy hydra))

(use-package projectile
  :diminish projectile-mode
  :config (projectile-mode)
  :custom ((projectile-completion-system 'ivy))
  :bind-keymap
  ("C-c p" . projectile-command-map)
  :init
  (when (file-directory-p "~/Development")
    (setq projectile-project-search-path '("~/Development")))
  (setq projectile-switch-project-action #'projectile-dired))
                                        ; TODO: Add info about <M-o> giving more info on additional operations
(use-package counsel-projectile
  :config (counsel-projectile-mode))

(use-package magit
  :custom
  (magit-display-buffer-function #'magit-display-buffer-same-window-except-diff-v1))

;; Show Git changes in the fringe for tracked files.
(use-package diff-hl
  :ensure t
  :hook
  ((prog-mode . diff-hl-mode)
   (org-mode . diff-hl-mode))
  :config
  ;; flydiff needs an external GNU-compatible `diff'. On Windows this is
  ;; supplied by Git for Windows and added to PATH/exec-path above.
  (when (eq system-type 'windows-nt)
    (setq diff-program "diff"))
  (diff-hl-flydiff-mode 1)
  (diff-hl-margin-mode -1))

(use-package forge)                     ; TODO: Still need to configure this plugin

(use-package org
  :hook (org-mode . void/org-mode-setup)
  :config
  (setq org-startup-indented t
        org-adapt-indentation nil
        org-list-allow-alphabetical t
        org-special-ctrl-a/e t
        org-special-ctrl-k t)

  (defun void/org-insert-child-item ()
    "Append a child to the current list item without splitting its text."
    (interactive)
    (let ((element (org-element-at-point))
          (org-M-RET-may-split-line '((item . nil))))
      (unless (and (memq (org-element-type element) '(item paragraph))
                   (org-element-lineage element '(item) t)
                   (not (org-element-lineage element '(drawer special-block quote-block
                                                       center-block dynamic-block))))
        (user-error "Place point on a list item or its text"))
      (atomic-change-group
        (end-of-line)
        (when (save-excursion (beginning-of-line) (looking-at-p (concat org-list-full-item-re "$")))
          (user-error "Add item text first"))
        (unless (org-insert-item) (user-error "Cannot insert here"))
        (org-indent-item))))

  (defun void/org-normalize-list-indentation (beg end)
    "Align list paragraphs in the region or up to the next heading.
  Leave bullets, blank lines and non-paragraph elements alone."
    (interactive (if (use-region-p) (list (region-beginning) (region-end))
                   (list nil nil)))
    (save-excursion
      (save-restriction
        ;; Parse whole sections so a selection inside a block retains context.
        (let ((start (if beg (progn (goto-char beg) (line-beginning-position))
                       (point-min))))
          (unless (org-before-first-heading-p) (org-back-to-heading t))
          (let ((top (if (org-before-first-heading-p) (point-min) (point))))
            (when end (goto-char end))
            (outline-next-heading)
            (narrow-to-region top (point)))
          (let (edits)
            (org-element-map (org-element-parse-buffer 'element) 'paragraph
              (lambda (paragraph)
                (let ((item (org-element-property :parent paragraph)))
                  (when (eq (org-element-type item) 'item)
                    (goto-char (org-element-property :begin item))
                    (back-to-indentation)
                    (forward-char (length (org-element-property :bullet item)))
                    (let ((column (current-column))
                          (first (line-beginning-position)))
                      (goto-char (org-element-property :post-affiliated paragraph))
                      (beginning-of-line)
                      (while (< (point) (min (or end (point-max))
                                             (org-element-property :end paragraph)))
                        (when (and (>= (point) start) (> (point) first)
                                   (not (looking-at-p "[ \t]*$"))
                                   (/= (current-indentation) column))
                          (push (cons (point) column) edits))
                        (forward-line))))))
              nil nil '(drawer special-block quote-block center-block dynamic-block
                        footnote-definition))
            ;; Work backwards so changing whitespace preserves parsed positions.
            (atomic-change-group
              (dolist (edit edits)
                (goto-char (car edit))
                (indent-line-to (cdr edit)))))))))

  (define-key org-mode-map (kbd "C-c j") #'void/org-insert-child-item)
  (define-key org-mode-map (kbd "C-c i") #'void/org-normalize-list-indentation)

  (setq org-ellipsis " ▾")
  (setq org-agenda-start-with-log-mode t)
  (setq org-log-done 'time)
  (setq org-log-into-drawer t)
  
  (require 'org-tempo)
  (add-to-list 'org-structure-template-alist '("sh" . "src shell"))
  (add-to-list 'org-structure-template-alist '("el" . "src emacs-lisp"))
  (add-to-list 'org-structure-template-alist '("py" . "src python"))
  (add-to-list 'org-structure-template-alist '("cs" . "src csharp"))
  (setq org-src-fontify-natively t)
  (setq org-src-tab-acts-natively t)
  
  (use-package org-modern
    :after org
    :hook (org-mode . org-modern-mode)
    :custom
    (org-modern-star '("◉" "○" "●" "○" "●" "○" "●")))
  
  (use-package visual-fill-column
    :hook (org-mode . void/org-mode-visual-fill)))

(use-package csproj-mode)
(use-package sharper
  :demand t
  :bind
  ("C-c n" . sharper-main-transient))

(use-package typescript-mode)
(use-package web-mode
  :mode "\\.html?\\'")
;; scss-mode still registers legacy Flymake variables at load time.
;; Define them only when absent; SCSS compilation remains disabled.
(defvar flymake-allowed-file-name-masks nil)
(defvar flymake-err-line-patterns nil)
(use-package scss-mode
  :custom
  (scss-compile-at-save nil))


(use-package dirvish
  :ensure t
  :init
  ;; Use Dirvish whenever Dired is opened.
  (dirvish-override-dired-mode)

  :config
  ;; Evil's normal-state yank takes precedence over ordinary local keys.
  (keymap-set dirvish-mode-map "y" #'dirvish-yank-menu)
  (with-eval-after-load 'evil
    (evil-define-key* 'normal dirvish-mode-map "y" #'dirvish-yank-menu))

  :custom
  ;; Information displayed alongside files.
  (dirvish-attributes
   '(nerd-icons
     file-size
     collapse
     subtree-state
     vc-state
     git-msg))

  ;; 40% file browser / 60% preview.
  (dirvish-default-layout '(0 0.4 0.6)))

(use-package hl-todo
  :ensure t
  :hook (prog-mode . hl-todo-mode)
  :config
  (setq hl-todo-keyword-faces
        '(("TODO"    . "#FF8C00")
          ("FIXME"   . "#FF2D00")
          ("NOTE"    . "#3498DB")
          ("QUESTION"    . "#ed05a4")
          ("WARNING" . "#dbcd32")))

  (defun my-highlight-todo-comments ()
    (font-lock-add-keywords
     nil
     '(("\\(TODO\\).*?$"
        0 '(:foreground "#FF8C00") prepend)
       ("\\(FIXME\\).*?$"
        0 '(:foreground "#FF2D00") prepend)
       ("\\(NOTE\\).*?$"
        0 '(:foreground "#3498DB") prepend)
       ("\\(QUESTION\\).*?$"
        0 '(:foreground "#ed05a4") prepend)
       ("\\(WARNING\\).*?$"
        0 '(:foreground "#dbcd32") prepend))))

  (add-hook 'prog-mode-hook #'my-highlight-todo-comments))

;; `tab-prefix-map' (C-x t) and `project-prefix-map' (C-x p) live in built-in
;; packages that are not loaded at startup, so pull them in before binding.
(require 'tab-bar)
(require 'project)

;; `counsel-recentf' needs a recent file list to read from.
(recentf-mode 1)

(void/leader-keys
  ;; Buffers
  "b"  '(:ignore t :which-key "buffers")
  "bb" '(counsel-switch-buffer :which-key "switch buffer")
  "bi" '(counsel-ibuffer :which-key "ibuffer")
  "bd" '(kill-current-buffer :which-key "kill buffer")
  "bn" '(next-buffer :which-key "next buffer")
  "bp" '(previous-buffer :which-key "previous buffer")
  "br" '(revert-buffer-quick :which-key "revert buffer")
  "bs" '(save-buffer :which-key "save buffer")

  ;; Files
  "f"  '(:ignore t :which-key "files")
  "ff" '(counsel-find-file :which-key "find file")
  "fr" '(counsel-recentf :which-key "recent files")
  "fd" '(dired :which-key "dired")
  "fs" '(save-buffer :which-key "save file")
  "fS" '(write-file :which-key "save file as")

  ;; Git
  "g"  '(:ignore t :which-key "git")
  "gg" '(magit-status :which-key "status")
  "gb" '(magit-blame-addition :which-key "blame")
  "gd" '(magit-diff-buffer-file :which-key "diff file")
  "gl" '(magit-log-buffer-file :which-key "log file")
  "gL" '(magit-log-current :which-key "log branch")
  "gc" '(magit-clone :which-key "clone")
  "gG" '(diff-hl-mode :which-key "toggle diff-hl")

  ;; Sidebars and other windows worth opening
  "o"  '(:ignore t :which-key "open")
  "ot" '(treemacs :which-key "treemacs toggle")
  "op" '(treemacs-add-and-display-current-project-exclusively :which-key "treemacs this project")
  "os" '(treemacs-select-window :which-key "select treemacs")

  ;; Whole prefix maps, reachable from both their original prefix and SPC
  "p"   '(:keymap projectile-command-map :package projectile :which-key "projectile")
  "P"   '(:keymap project-prefix-map :which-key "project.el")
  "w"   '(:keymap evil-window-map :package evil :which-key "windows")
  "TAB" '(:keymap tab-prefix-map :which-key "tabs")

  ;; Restclient
  "r"   '(:ignore r :which-key "restclient"))

;; which-key prints "prefix" for any nested keymap that nothing has named.
;; Keymap-based labels attach to the map itself, so a label shows up under
;; every prefix that reaches it (SPC p and C-c p, for example).
(defun void/which-key-label (keymap-symbol &rest pairs)
  "Name prefix keys inside KEYMAP-SYMBOL for which-key.
  PAIRS is a sequence of KEY DESCRIPTION strings."
  (when (and (boundp keymap-symbol)
             (keymapp (symbol-value keymap-symbol)))
    (apply #'which-key-add-keymap-based-replacements
           (symbol-value keymap-symbol) pairs)))

(with-eval-after-load 'projectile
  (define-key projectile-command-map (kbd "s s") #'counsel-rg)

  (void/which-key-label 'projectile-command-map
                        "4" "other window"
                        "5" "other frame"
                        "s" "search"
                        "x" "run")

  (which-key-add-key-based-replacements
    "SPC p s s" "counsel-rg"))

;; lsp-mode ships descriptions for `lsp-command-map', but registers them
;; against `lsp-keymap-prefix' rather than the prefix the map is bound to.
;; Re-register them for the leader paths actually in use.
(with-eval-after-load 'lsp-mode
  (dolist (prefix '("SPC l" "C-SPC l"))
    (let ((lsp-keymap-prefix prefix))
      (lsp-enable-which-key-integration t))))

(use-package yaml-mode
  :ensure t
  :mode ("\\.ya?ml\\'" . yaml-mode))

(use-package markdown-mode
  :mode (("\\.md\\'" . markdown-mode)
         ("\\.markdown\\'" . markdown-mode))
  :config

  ;; Pandoc handles Markdown -> HTML.
  (setq markdown-command "pandoc -f markdown -t html5"
        markdown-split-window-direction 'right)

  ;; GitHub Markdown CSS expects the rendered document inside
  ;; an element with class="markdown-body".
  (setq markdown-xhtml-body-preamble
        "<article class=\"markdown-body\">"
        markdown-xhtml-body-epilogue
        "</article>")

  ;; Location of all Markdown themes.
  (setq my-markdown-css-directory
        (expand-file-name "markdown-css/" user-emacs-directory))

  ;; Available themes.
  (setq my-markdown-css-themes
        '(("GitHub"   . "github-markdown.css")
          ("Dracula"  . "dracula-markdown.css")
          ("Splendor" . "splendor.css")
          ("Modest"   . "modest.css")))

  ;; Encode local paths for the browser, including spaces and Windows drives.
  (require 'browse-url)
  (defun my-markdown-css-url (file)
    "Return a file URL for the local stylesheet FILE."
    (browse-url-file-url (expand-file-name file my-markdown-css-directory)))

  ;; Default theme: GitHub.
  (setq markdown-css-paths
        (list (my-markdown-css-url "github-markdown.css")))

  (defun my-markdown-select-css ()
    "Select the CSS theme for the current Markdown buffer."
    (interactive)

    (unless (derived-mode-p 'markdown-mode)
      (user-error "This command must be run from a Markdown buffer"))

    (let* ((theme
            (completing-read
             "Markdown theme: "
             (mapcar #'car my-markdown-css-themes)
             nil
             t))
           (filename
            (cdr (assoc theme my-markdown-css-themes)))
           (css-file
            (expand-file-name
             filename
             my-markdown-css-directory)))

      ;; Catch missing CSS files immediately.
      (unless (file-exists-p css-file)
        (user-error "Markdown CSS file does not exist: %s"
                    css-file))

      ;; Make the selection specific to this Markdown buffer.
      (setq-local markdown-css-paths (list (my-markdown-css-url css-file)))

      ;; Immediately refresh an active live preview.
      (when (bound-and-true-p markdown-live-preview-mode)
        (markdown-live-preview-export))

      (message "Markdown theme: %s" theme))))


;; Convert between Org and Markdown.
;; This lives outside use-package so it is available from either mode.
(defun my-convert-org-markdown ()
  "Convert the current buffer between Org and Markdown using Pandoc."
  (interactive)

  (cond
   ;; Org -> Markdown
   ((derived-mode-p 'org-mode)
    (let ((output-buffer
           (get-buffer-create "*Org → Markdown*")))
      (shell-command-on-region
       (point-min)
       (point-max)
       "pandoc -f org -t gfm"
       output-buffer)

      (with-current-buffer output-buffer
        (markdown-mode))

      (pop-to-buffer output-buffer)))

   ;; Markdown -> Org
   ((derived-mode-p 'markdown-mode)
    (let ((output-buffer
           (get-buffer-create "*Markdown → Org*")))
      (shell-command-on-region
       (point-min)
       (point-max)
       "pandoc -f gfm -t org"
       output-buffer)

      (with-current-buffer output-buffer
        (org-mode))

      (pop-to-buffer output-buffer)))

   ;; Anything else
   (t
    (user-error "Current buffer must be Org or Markdown"))))


;; Markdown / Org commands under SPC t
(void/leader-keys
  "tm" '(my-markdown-select-css
         :which-key "choose markdown theme")
  "tc" '(my-convert-org-markdown
         :which-key "convert org/markdown"))

(defun void/treesit-language-ready-p (language)
  "Return non-nil when LANGUAGE has a usable tree-sitter grammar."
  (and (fboundp 'treesit-available-p)
       (treesit-available-p)
       (treesit-language-available-p language)))

(when (void/treesit-language-ready-p 'typescript)
  (add-to-list 'auto-mode-alist '("\\.ts\\'" . typescript-ts-mode)))
(when (void/treesit-language-ready-p 'tsx)
  (add-to-list 'auto-mode-alist '("\\.tsx\\'" . tsx-ts-mode)))
(when (void/treesit-language-ready-p 'c-sharp)
  (add-to-list 'auto-mode-alist '("\\.cs\\'" . csharp-ts-mode)))
(when (void/treesit-language-ready-p 'css)
  (add-to-list 'auto-mode-alist '("\\.css\\'" . css-ts-mode)))

(defun void/csharp-highlighting-setup ()
  "Enable detailed syntax and semantic highlighting for C# buffers."
  (setq-local lsp-semantic-tokens-enable t)
  (when (derived-mode-p 'csharp-ts-mode)
    (setq-local treesit-font-lock-level 4)
    (treesit-font-lock-recompute-features)))

(add-hook 'csharp-mode-hook #'void/csharp-highlighting-setup)
(add-hook 'csharp-ts-mode-hook #'void/csharp-highlighting-setup)

(defun void/angular-project-p (&optional directory)
  "Return non-nil when DIRECTORY belongs to an Angular project."
  (locate-dominating-file (or directory default-directory) "angular.json"))

(defun void/web-mode-setup-angular-template ()
  "Enable Angular template editing for HTML files in Angular projects."
  (when (and buffer-file-name
             (void/angular-project-p (file-name-directory buffer-file-name)))
    (web-mode-set-engine "angular")))

(add-hook 'web-mode-hook #'void/web-mode-setup-angular-template)

;; External language servers: typescript-language-server, ngserver,
;; vscode-html-language-server, and vscode-css-language-server.
;; (setenv "LSP_USE_PLISTS" "true")
(use-package lsp-mode
  :commands (lsp lsp-deferred)
  ;; :init (setq lsp-keymap-prefix "SPC l")
  :hook ((csharp-mode . lsp-deferred)
         (csharp-ts-mode . lsp-deferred)
         (web-mode . lsp-deferred)
         (typescript-mode . lsp-deferred)
         (typescript-ts-mode . lsp-deferred)
         (tsx-ts-mode . lsp-deferred)
         (python-mode . lsp-deferred)
          (js-mode . lsp-deferred)
          (css-mode . lsp-deferred)
          (css-ts-mode . lsp-deferred))
  :custom
  (lsp-enable-snippet t)                   ; Ensure snippet support is on
  (lsp-completion-provider :capf)          ; Use the standard completion API
  (lsp-completion-show-detail t)           ; Force Roslyn to fetch docs/details
  (lsp-completion-show-kind t)             ; Show icons in the autocomplete menu
  :config
  (setq lsp-diagnostics-provider :flycheck)

   (with-eval-after-load 'lsp-javascript
     (setq lsp-clients-typescript-prefer-use-project-ts-server t))

   ;; MSSQL is loaded explicitly by `void/lsp-mssql-deferred' for SQL buffers.
   (setq lsp-client-packages (delq 'lsp-mssql lsp-client-packages))

   ;; Prefer lsp-mssql over the retained postgres-ls fallback for SQL buffers.
  (add-to-list 'lsp-disabled-clients '(sql-mode sql-ls sqls))

 (void/leader-keys
   "l" '(:keymap lsp-command-map :which-key "lsp")))

;; @angular/language-server loads `typescript/lib/tsserverlibrary', which
;; TypeScript 7 no longer ships, so a globally installed TypeScript 7 makes
;; the server crash on every start. Resolve TypeScript from the project's own
;; node_modules (Angular pins a 5.x/6.x release there) and refuse to start at
;; all unless every piece the server needs is present.
(require 'subr-x)
(require 'seq)

(defvar void/angular-ls-enabled t
  "When nil, `angular-ls' is never started.")

(defvar void/npm-global-node-modules nil
  "Cached path of the global npm node_modules directory.")

(defun void/npm-global-node-modules ()
  "Return the global npm node_modules directory, or nil when unavailable."
  (or void/npm-global-node-modules
      (setq void/npm-global-node-modules
            (let ((prefix (ignore-errors
                            (string-trim
                             (shell-command-to-string "npm config get --global prefix")))))
              (when (and prefix (file-directory-p prefix))
                (let ((modules (expand-file-name
                                (if (eq system-type 'windows-nt)
                                    "node_modules"
                                  "lib/node_modules")
                                prefix)))
                  (and (file-directory-p modules) modules)))))))

(defun void/angular-ts-probe-location (root)
  "Return ROOT's node_modules when it holds a usable tsserverlibrary."
  (let ((modules (expand-file-name "node_modules" root)))
    (and (file-exists-p (expand-file-name "typescript/lib/tsserverlibrary.js" modules))
         modules)))

(defun void/angular-ng-probe-locations (root)
  "Return directories that provide @angular/language-service for ROOT."
  (let* ((global-modules (void/npm-global-node-modules))
         (candidates (delq nil
                           (list (expand-file-name "node_modules" root)
                                 global-modules
                                 (when global-modules
                                   (expand-file-name
                                    "@angular/language-server/node_modules"
                                    global-modules))))))
    (seq-filter (lambda (directory)
                  (file-directory-p
                   (expand-file-name "@angular/language-service" directory)))
                candidates)))

(defun void/angular-ls-program (root)
  "Return the command that runs the Angular language server for ROOT."
  (let* ((global-modules (void/npm-global-node-modules))
         (entry (seq-find
                 #'file-exists-p
                 (delq nil
                       (list (expand-file-name
                              "node_modules/@angular/language-server/index.js" root)
                             (when global-modules
                               (expand-file-name
                                "@angular/language-server/index.js" global-modules))))))
         (node (executable-find "node")))
    (cond ((and entry node) (list node entry))
          ((executable-find "ngserver") (list "ngserver")))))

(defun void/angular-ls-root (&optional directory)
  "Return the Angular project root when `angular-ls' can start for DIRECTORY."
  (let ((root (and void/angular-ls-enabled
                   (void/angular-project-p directory))))
    (and root
         (void/angular-ls-program root)
         (void/angular-ts-probe-location root)
         (void/angular-ng-probe-locations root)
         root)))

(defun void/angular-ls-command ()
  "Return the `angular-ls' command line for the current buffer."
  (let ((root (or (void/angular-ls-root)
                  (user-error "Angular language server prerequisites are missing"))))
    (append (void/angular-ls-program root)
            (list "--stdio"
                  "--tsProbeLocations" (void/angular-ts-probe-location root)
                  "--ngProbeLocations" (string-join (void/angular-ng-probe-locations root) ",")))))

(defun void/angular-ls-activate-p (&rest _)
  "Return non-nil when `angular-ls' should attach to the current buffer."
  (and buffer-file-name
       (string-match-p "\\.\\(html\\|ts\\)\\'" buffer-file-name)
       (void/angular-ls-root (file-name-directory buffer-file-name))
       t))

(defun void/toggle-angular-ls ()
  "Toggle whether `angular-ls' is allowed to start."
  (interactive)
  (setq void/angular-ls-enabled (not void/angular-ls-enabled))
  (message "angular-ls %s" (if void/angular-ls-enabled "enabled" "disabled")))

(defun void/angular-ls-diagnose ()
  "Report what `angular-ls' resolves for the current buffer."
  (interactive)
  (let ((root (void/angular-project-p)))
    (message "angular.json root: %s | server: %s | ts probe: %s | ng probes: %s"
             root
             (and root (void/angular-ls-program root))
             (and root (void/angular-ts-probe-location root))
             (and root (void/angular-ng-probe-locations root)))))

(with-eval-after-load 'lsp-mode
  (require 'lsp-angular)
  (let ((client (gethash 'angular-ls lsp-clients)))
    (when client
      ;; lsp--client accessors register their setf forms only after lsp-mode
      ;; loads, so expand these assignments at configuration time.
      (eval `(setf (lsp--client-new-connection ,client)
                   (lsp-stdio-connection #'void/angular-ls-command)))
      (eval `(setf (lsp--client-activation-fn ,client)
                   #'void/angular-ls-activate-p)))))

(void/leader-keys
  "ta" '(void/toggle-angular-ls :which-key "toggle angular-ls")
  "tA" '(void/angular-ls-diagnose :which-key "diagnose angular-ls"))

;; SQLToolsService is downloaded on demand. sqlcmd is also required for
;; `void/sql-ms'.
(defconst void/lsp-mssql-sqltoolsservice-version "6.0.20260731.1")
(defconst void/lsp-mssql-sqltoolsservice-checksums
  '(("Microsoft.SqlTools.ServiceLayer-linux-arm64-net10.0.tar.gz" . "221a5ccbe9e7f81c4b920da40b3f6264d0df16d650e70a4dc7cc727b89e20ffd")
    ("Microsoft.SqlTools.ServiceLayer-linux-x64-net10.0.tar.gz" . "cf1ea0041de66079841a6bf7d76a3ce40679454acf4dfedd301a71d672b75d9a")
    ("Microsoft.SqlTools.ServiceLayer-osx-arm64-net10.0.tar.gz" . "576577b5f02db8fa5aea4593519116a9a056b15b88254b7ce2534c03554d512d")
    ("Microsoft.SqlTools.ServiceLayer-osx-x64-net10.0.tar.gz" . "2d4880d50671df4a96311fcb767d7b552180dc3147d2f26cdda2e5cabfd794c2")
    ("Microsoft.SqlTools.ServiceLayer-win-arm64-net10.0.zip" . "ab4e69b9b293cb060cea04e0dc1d8295e9cbfc481f7a49027962a4ebb89e558f")
    ("Microsoft.SqlTools.ServiceLayer-win-x64-net10.0.zip" . "0f10c2f91b85fffb87d69036613860bcd9ab24b699142802d603b79c7c901eda")
    ("Microsoft.SqlTools.ServiceLayer-win-x86-net10.0.zip" . "418e7c241059404266c1e1d527c9a20e74effe13429ddeebfbd7a942e5e4d481")))
(defconst void/lsp-mssql-install-marker ".sqltoolsservice-version")

;; Set this before lsp-mssql loads so it never selects the obsolete directory.
(setq lsp-mssql-download-location
      (expand-file-name (format "mssql/%s/" void/lsp-mssql-sqltoolsservice-version)
                        user-emacs-directory))

(defun void/lsp-mssql-deferred ()
  "Load the MSSQL client before starting LSP in a SQL buffer."
  (require 'lsp-mssql)
  (lsp-deferred))

(add-hook 'sql-mode-hook #'void/lsp-mssql-deferred)

(use-package lsp-mssql
  :defer t
  :config
  ;; lsp-mssql still defaults to an obsolete .NET Core 2.2 server release.
  ;; Keep the package untouched and use a current, pinned SQLToolsService.
  (defun void/lsp-mssql-server-archive ()
    "Return the SQLToolsService archive for this operating system."
    (let ((architecture (cond
                         ((string-match-p "aarch64\\|arm64" system-configuration) "arm64")
                         ((string-match-p "x86_64\\|amd64" system-configuration) "x64")
                         ((and (eq system-type 'windows-nt)
                               (string-match-p "i[3-6]86" system-configuration)) "x86")
                         (t (user-error "Unsupported SQLToolsService architecture: %s"
                                        system-configuration))))
          (platform (pcase system-type
                      ('gnu/linux "linux")
                      ('darwin "osx")
                      ('windows-nt "win")
                      (_ (user-error "Unsupported SQLToolsService platform: %s"
                                     system-type)))))
      (format "Microsoft.SqlTools.ServiceLayer-%s-%s-net10.0.%s"
              platform architecture (if (eq system-type 'windows-nt) "zip" "tar.gz"))))

  (defun void/lsp-mssql-launcher-present-p (directory)
    "Return non-nil when DIRECTORY contains the SQLToolsService launcher."
    (let ((launcher (expand-file-name "MicrosoftSqlToolsServiceLayer" directory)))
      (or (file-executable-p launcher)
          (and (eq system-type 'windows-nt)
               (file-exists-p (concat launcher ".exe"))))))

  (defun void/lsp-mssql-server-present-p (directory)
    "Return non-nil when DIRECTORY contains this completed server archive."
    (let ((marker (expand-file-name void/lsp-mssql-install-marker directory)))
      (and (void/lsp-mssql-launcher-present-p directory)
           (file-readable-p marker)
           (string-equal
            (with-temp-buffer
              (insert-file-contents marker)
              (string-trim (buffer-string)))
            (concat void/lsp-mssql-sqltoolsservice-version "\n"
                    (void/lsp-mssql-server-archive))))))

  (defun void/lsp-mssql-archive-sha256 (file)
    "Return the SHA-256 digest of FILE's literal bytes."
    (with-temp-buffer
      (set-buffer-multibyte nil)
      (insert-file-contents-literally file)
      (secure-hash 'sha256 (current-buffer))))

  (defun void/lsp-mssql-extract (archive target-directory)
    "Extract verified ARCHIVE into TARGET-DIRECTORY safely."
    (pcase system-type
      ('windows-nt
       (let ((process-environment (copy-sequence process-environment)))
         (setenv "SQLTOOLS_ARCHIVE" archive)
         (setenv "SQLTOOLS_DESTINATION" target-directory)
         (call-process "powershell" nil nil t
                       "-NoProfile" "-NonInteractive" "-Command"
                       (concat "Add-Type -AssemblyName System.IO.Compression.FileSystem;"
                               "[IO.Compression.ZipFile]::ExtractToDirectory("
                               "$env:SQLTOOLS_ARCHIVE, $env:SQLTOOLS_DESTINATION)"))))
      ((or 'gnu/linux 'darwin)
       (call-process "tar" nil nil t "xf" archive "-C" target-directory))
      (_ (error "Unsupported SQLToolsService platform: %s" system-type))))

  (defun void/lsp-mssql-server-command ()
    "Return the verified SQLToolsService command, installing it if requested."
    (let ((server (expand-file-name "MicrosoftSqlToolsServiceLayer"
                                    lsp-mssql-download-location)))
      (unless (void/lsp-mssql-server-present-p lsp-mssql-download-location)
        (unless (y-or-n-p "SQLToolsService is not installed. Download it? ")
          (user-error "SQLToolsService is not installed"))
        (lsp-mssql-download-server)
        (unless (void/lsp-mssql-server-present-p lsp-mssql-download-location)
          (error "SQLToolsService installation did not complete")))
      (list server)))

  (defun void/lsp-mssql-download-server ()
    "Download a current SQLToolsService release for `lsp-mssql'."
    (interactive)
    (let* ((archive (void/lsp-mssql-server-archive))
           (expected-checksum
            (alist-get archive void/lsp-mssql-sqltoolsservice-checksums nil nil #'string=))
           (url (format "https://github.com/microsoft/sqltoolsservice/releases/download/%s/%s"
                        void/lsp-mssql-sqltoolsservice-version archive))
           (install-directory (directory-file-name lsp-mssql-download-location))
           (install-parent (file-name-directory install-directory))
           download-location staging-directory backup-directory)
      (unless expected-checksum
        (error "No SHA-256 is pinned for SQLToolsService archive %s" archive))
      (unwind-protect
          (progn
            (make-directory install-parent t)
            (setq download-location
                  (make-temp-file "sqltoolsservice-" nil (concat "-" archive)))
            ;; A sibling staging directory keeps the final rename atomic.
            (setq staging-directory
                  (make-temp-file (expand-file-name ".sqltoolsservice-staging-" install-parent) t))
            (lsp--info "Downloading SQLToolsService from %s" url)
            (url-copy-file url download-location t)
            (let ((actual-checksum (void/lsp-mssql-archive-sha256 download-location)))
              (unless (string-equal actual-checksum expected-checksum)
                (error "SQLToolsService checksum mismatch for %s: expected %s, got %s"
                       archive expected-checksum actual-checksum)))
            (let ((exit-status (void/lsp-mssql-extract download-location staging-directory)))
              (unless (and (integerp exit-status) (zerop exit-status))
                (error "Failed to extract SQLToolsService archive %s (exit status %S)"
                       archive exit-status)))
            (dolist (file lsp-mssql-executable-files)
              (let ((target-file (expand-file-name file staging-directory)))
                (when (file-exists-p target-file)
                  (set-file-modes target-file #o755))))
            (unless (void/lsp-mssql-launcher-present-p staging-directory)
              (error "SQLToolsService archive %s did not contain its launcher" archive))
            (with-temp-file (expand-file-name void/lsp-mssql-install-marker staging-directory)
              (insert void/lsp-mssql-sqltoolsservice-version "\n" archive "\n"))
            ;; Defer C-g until either the new installation or the restored one
            ;; is back at the configured path.
            (let ((inhibit-quit t))
              (when (file-directory-p install-directory)
                (setq backup-directory
                      (make-temp-file (expand-file-name ".sqltoolsservice-backup-" install-parent) t))
                (delete-directory backup-directory t)
                (rename-file install-directory backup-directory))
              (condition-case err
                  (rename-file staging-directory install-directory)
                (error
                 (when (and backup-directory (file-directory-p backup-directory)
                            (not (file-exists-p install-directory)))
                   (rename-file backup-directory install-directory)
                   (setq backup-directory nil))
                 (signal (car err) (cdr err)))))
            (setq staging-directory nil)
            (when (and backup-directory (file-directory-p backup-directory))
              (delete-directory backup-directory t)
              (setq backup-directory nil))
            (lsp--info "Installed SQLToolsService %s" void/lsp-mssql-sqltoolsservice-version))
        (when (and download-location (file-exists-p download-location))
          (delete-file download-location))
        (when (and staging-directory (file-directory-p staging-directory))
          (delete-directory staging-directory t))
        ;; Preserve a backup if restoration itself fails.
        (when (and backup-directory (file-directory-p backup-directory)
                   (file-exists-p install-directory))
          (delete-directory backup-directory t)))))

  (advice-add 'lsp-mssql-download-server :override #'void/lsp-mssql-download-server)

  (let ((client (gethash 'sql lsp-clients)))
    ;; lsp--client accessors register their setf forms only after lsp-mode
    ;; loads, so expand this assignment at configuration time.
    (eval `(setf (lsp--client-new-connection ,client)
                 (lsp-stdio-connection #'void/lsp-mssql-server-command))))

  ;; lsp-mssql calls a removed lsp-treemacs function when opening its explorer.
  (when (and (fboundp 'lsp-treemacs-render)
             (not (fboundp 'lsp-treemacs-initialize)))
    (defun void/lsp-mssql-show-explorer (tree title)
      "Render the MSSQL object explorer with current lsp-treemacs."
      (lsp-treemacs-render tree title 0 "*SQL Object explorer*" nil)
      (with-current-buffer "*SQL Object explorer*"
        (display-buffer-in-side-window (current-buffer) '((side . right)))
        (lsp-mssql-object-explorer-mode)))
    (advice-add 'lsp-mssql--show-explorer :override #'void/lsp-mssql-show-explorer)))

(require 'sql)
(setq sql-ms-program "sqlcmd"
      sql-ms-options '("-w" "300" "-n"))

(defun void/sql-ms ()
  "Start a Microsoft SQL Server `sqlcmd' session."
  (interactive)
  (unless (executable-find sql-ms-program)
    (user-error "sqlcmd is not installed or is not on PATH"))
  (call-interactively #'sql-ms))

(void/leader-keys
  "m"  '(:ignore t :which-key "mssql/sql")
  "mc" '(lsp-mssql-connect :which-key "connect lsp")
  "md" '(lsp-mssql-disconnect :which-key "disconnect lsp")
  "mb" '(lsp-mssql-execute-buffer :which-key "execute buffer")
  "mr" '(lsp-mssql-execute-region :which-key "execute region")
  "mx" '(lsp-mssql-cancel :which-key "cancel query")
  "mo" '(lsp-mssql-object-explorer :which-key "object explorer")
  "ms" '(void/sql-ms :which-key "open sqlcmd")
  "mp" '(sql-send-paragraph :which-key "send paragraph")
  "mR" '(sql-send-region :which-key "send region")
  "mB" '(sql-send-buffer :which-key "send buffer"))

;; External formatters: prettier, csharpier, and sqlfluff.
(use-package apheleia
  :config
  (setf (alist-get 'prettier-angular apheleia-formatters)
        '("apheleia-npx" "prettier" "--stdin-filepath" filepath
          "--parser=angular"))
  (setf (alist-get 'sqlfluff-tsql apheleia-formatters)
        '("sqlfluff" "format" "--disable-progress-bar" "--dialect" "tsql"
          "--stdin-filename" filepath "-"))
  (setf (alist-get 'sql-mode apheleia-mode-alist) 'sqlfluff-tsql)

  (defun void/apheleia-web-mode-formatter ()
    "Choose the appropriate Prettier parser for a Web Mode buffer."
    (setq-local apheleia-formatter
                (if (void/angular-project-p default-directory)
                    'prettier-angular
                  'prettier-html)))

  (add-hook 'web-mode-hook #'void/apheleia-web-mode-formatter)
  (with-eval-after-load 'lsp-mode
    (define-key lsp-command-map (kbd "f") #'apheleia-format-buffer)
    (define-key lsp-command-map (kbd "C-f")
                (lambda () (interactive) (let ((current-prefix-arg '(4)))
                                           (call-interactively #'apheleia-format-buffer))))))

;; Put private database profiles in ~/.emacs.d/local.el (ignored by Git).
;; Example:
;; (setq lsp-mssql-connections
;;       [(:server "HOST" :database "DATABASE" :user "USER" :password "PASSWORD")]
;;       sql-connection-alist
;;       '(("example" (sql-product 'ms) (sql-server "HOST")
;;          (sql-database "DATABASE") (sql-user "USER") (sql-password "PASSWORD"))))
(let ((local-settings (locate-user-emacs-file "local.el")))
  (when (file-exists-p local-settings)
    (load local-settings nil 'nomessage)))

(defun void/lsp-mode-setup ()
  (setq lsp-header-breadcrumb-segments '(path-up-to-project file symbols))
  (lsp-headerline-breadcrumb-mode))

(add-hook 'lsp-mode-hook #'void/lsp-mode-setup)

(use-package company
  :after lsp-mode
  :hook (lsp-mode . company-mode)
  :bind (:map company-active-map
              ("<tab>" . company-complete-selection)
              ("TAB"   . company-complete-selection)
              :map lsp-mode-map
              ("<tab>" . company-indent-or-complete-common)
              ("TAB"   . company-indent-or-complete-common))
  :custom
  (company-minimum-prefix-length 1)
  (company-idle-delay 0.1))

(use-package lsp-ui
  :hook (lsp-mode . lsp-ui-mode)
  :custom
  ;; Sideline configuration
  (lsp-ui-sideline-enable t)
  (lsp-ui-sideline-show-diagnostics t)
  (lsp-ui-sideline-show-hover nil)
  
  ;; Documentation popup configuration (the "hover" effect)
  (lsp-ui-doc-enable t)
  (lsp-ui-doc-show-with-cursor nil)
  (lsp-ui-doc-show-with-mouse nil)
  (lsp-ui-doc-position 'at-point))

(use-package flycheck
  :ensure t
  :init (global-flycheck-mode)
  :config
  (with-eval-after-load 'lsp-mode
    (define-key lsp-command-map (kbd "g e") #'flycheck-list-errors)))

(use-package treemacs
  :ensure t
  :defer t
  :custom
  (treemacs-width 35)
  (treemacs-follow-after-init t))

(use-package treemacs-projectile
  :after (treemacs projectile))

(use-package lsp-treemacs
  :after lsp)

(use-package lsp-ivy
  :defer t)

(use-package evil-nerd-commenter
  :bind ("M-/" . evilnc-comment-or-uncomment-lines)
  :init
  (void/leader-keys
    "kc" '(evilnc-comment-or-uncomment-lines :which-key "comment lines")))

(use-package yasnippet
  :ensure t
  :config
  (yas-global-mode 1))

(require 'cl-lib)

(defun void/terminal-no-line-numbers ()
  (display-line-numbers-mode -1))

(dolist (hook '(shell-mode-hook eshell-mode-hook vterm-mode-hook))
  (add-hook hook #'void/terminal-no-line-numbers))

(defun void/vterm-copy-state ()
  "Synchronize Evil with explicit vterm copy mode."
  (if vterm-copy-mode
      (evil-normal-state)
    (evil-emacs-state)))

(defun void/vterm-resume-input ()
  "Leave read-only copy mode and resume terminal input."
  (interactive)
  (vterm-copy-mode -1))

(use-package vterm
  :if (and (memq system-type '(darwin gnu/linux))
           (bound-and-true-p module-file-suffix))
  :commands vterm
  :custom
  (vterm-max-scrollback 10000)
  (vterm-kill-buffer-on-exit nil)
  :config
  ;; Emacs state bypasses Evil's insert bindings, including Escape.
  ;; This runs after evil-collection's deferred vterm setup.
  (with-eval-after-load 'evil-collection-vterm
    (evil-set-initial-state 'vterm-mode 'emacs))
  (evil-set-initial-state 'vterm-mode 'emacs)
  (add-hook 'vterm-mode-hook #'evil-emacs-state)
  (add-hook 'vterm-copy-mode-hook #'void/vterm-copy-state)
  (define-key vterm-mode-map (kbd "<escape>") #'vterm-send-escape)
  (define-key vterm-mode-map (kbd "C-y") #'vterm-yank)
  (define-key vterm-mode-map (kbd "C-q") #'vterm-send-next-key)
  (evil-define-key 'normal vterm-copy-mode-map
    (kbd "i") #'void/vterm-resume-input))

(defun void/powershell-executable ()
  "Find the preferred native Windows interactive shell."
  (or (executable-find "pwsh.exe")
      (executable-find "powershell.exe")
      (user-error "Install PowerShell (pwsh.exe) or add powershell.exe to PATH")))

(when (eq system-type 'windows-nt)
  (require 'shell)
  ;; Do not change shell-file-name: background commands may need cmd/sh.
  (setq explicit-shell-file-name
        (or (executable-find "pwsh.exe")
            (executable-find "powershell.exe")))
  ;; shell.el selects argument variables using the executable basename.
  (setq explicit-pwsh.exe-args '("-NoLogo" "-NoExit" "-Command" "-")
        explicit-powershell.exe-args '("-NoLogo" "-NoExit" "-Command" "-")))

(defvar-local void/terminal-session nil
  "Non-nil in project terminal buffers managed by this configuration.")

(defun void/terminal-directory ()
  "Return the full local project root, or the current directory."
  (when (file-remote-p default-directory)
    (user-error "Project terminal launchers support local directories only"))
  (file-name-as-directory
   (file-truename
    (or (and (fboundp 'projectile-project-root)
             (projectile-project-root))
        default-directory))))

(defun void/terminal-show (buffer)
  "Select BUFFER in the shared bottom terminal pane."
  (select-window
   (display-buffer buffer
                   '((display-buffer-in-side-window)
                     (side . bottom) (slot . 0) (window-height . 0.33)))))

(defun void/terminal-open (kind &optional fresh)
  "Open or reuse a project session of KIND; FRESH creates another."
  (let* ((default-directory (void/terminal-directory))
         (name (format "*%s:%s*" kind default-directory))
         (existing (and (not fresh) (get-buffer name))))
    (when (and existing
               (not (or (with-current-buffer existing
                          (derived-mode-p 'eshell-mode))
                        (process-live-p (get-buffer-process existing)))))
      (with-current-buffer existing
        (rename-buffer (generate-new-buffer-name (concat name " [exited]"))))
      (setq existing nil))
    (if existing
        (void/terminal-show existing)
      (setq name (generate-new-buffer-name name))
      (pcase kind
        ('eshell
         (require 'eshell)
         (let ((eshell-buffer-name name))
           (save-window-excursion (eshell t))))
        ('shell
         (require 'shell)
         (when (eq system-type 'windows-nt)
           (setq explicit-shell-file-name (void/powershell-executable)))
         (save-window-excursion (shell name)))
        (_
         (unless (and (memq system-type '(darwin gnu/linux))
                      (bound-and-true-p module-file-suffix))
           (user-error "vterm needs macOS/Linux and Emacs modules; use SPC a s"))
         (condition-case err
             (require 'vterm)
           (error (user-error "vterm unavailable: %s. Check build prerequisites; SPC a s opens shell"
                              (error-message-string err))))
         (let ((vterm-shell
                (if (memq kind '(pi claude))
                    (shell-quote-argument
                     (or (executable-find (symbol-name kind))
                         (user-error "Install %s and expose it on Emacs PATH" kind)))
                  (or (getenv "SHELL") shell-file-name))))
           (save-window-excursion (vterm name)))))
      (with-current-buffer name
        (setq-local void/terminal-session t))
      (void/terminal-show (get-buffer name)))))

(defun void/project-terminal (&optional fresh)
  "Open the project terminal; with prefix FRESH open an additional one."
  (interactive "P")
  (void/terminal-open (if (eq system-type 'windows-nt) 'shell 'terminal) fresh))

(defun void/project-terminal-new ()
  "Create an additional project terminal."
  (interactive)
  (void/project-terminal t))

(defun void/project-shell ()
  "Open the ordinary project shell."
  (interactive)
  (void/terminal-open 'shell))

(defun void/project-eshell ()
  "Open the project Eshell."
  (interactive)
  (void/terminal-open 'eshell))

(defun void/terminal-select ()
  "Choose a managed embedded session, including retained output."
  (interactive)
  (let ((names (cl-loop for buffer in (buffer-list)
                        when (buffer-local-value 'void/terminal-session buffer)
                        collect (buffer-name buffer))))
    (unless names (user-error "No embedded sessions yet; use SPC a t"))
    (void/terminal-show (get-buffer (completing-read "Session: " names nil t)))))

(defun void/project-ai (tool)
  "Launch TOOL in a project vterm or native Windows Terminal tab."
  (if (eq system-type 'windows-nt)
      (let* ((default-directory (void/terminal-directory))
             (terminal (or (executable-find "wt.exe")
                           (user-error "Install Windows Terminal and enable wt.exe on PATH")))
             (program (or (executable-find tool)
                          (user-error "Install %s and expose it on Emacs PATH" tool)))
             (powershell (void/powershell-executable))
             ;; Use a PowerShell literal, never interpolate project paths as code.
             (command (concat "& '" (replace-regexp-in-string "'" "''" program t t) "'")))
        (make-process :name (concat "launch-" tool) :buffer nil :noquery t
                      :command (list terminal "-w" "0" "new-tab"
                                     "--startingDirectory" default-directory
                                     powershell "-NoLogo" "-NoExit" "-Command" command)
                      :sentinel (lambda (process event)
                                  (when (and (memq (process-status process) '(exit signal))
                                             (/= (process-exit-status process) 0))
                                    (message "Windows Terminal launcher failed: %s" event))))
        (message "Opened %s in Windows Terminal; external tabs are not tracked" tool))
    (void/terminal-open (intern tool))))

(defun void/project-pi ()
  "Launch or revisit project Pi."
  (interactive)
  (void/project-ai "pi"))

(defun void/project-claude ()
  "Launch or revisit project Claude Code."
  (interactive)
  (void/project-ai "claude"))

(void/leader-keys
  "a"  '(:ignore t :which-key "terminals / AI")
  "at" '(void/project-terminal :which-key "project terminal")
  "an" '(void/project-terminal-new :which-key "new terminal")
  "as" '(void/project-shell :which-key "ordinary shell")
  "ae" '(void/project-eshell :which-key "eshell")
  "ab" '(void/terminal-select :which-key "choose session")
  "ap" '(void/project-pi :which-key "Pi")
  "ac" '(void/project-claude :which-key "Claude Code"))

(use-package agent-shell
  :ensure t
  :bind
  (("C-c a a" . agent-shell)
   ("C-c a r" . agent-shell-send-region)
   ("C-c a f" . agent-shell-send-current-file)
   ("C-c a s" . agent-shell-switch-buffer)
   ("C-c a n" . agent-shell-new-shell))
  :custom
  (agent-shell-session-restore-verbosity 'full)
  (agent-shell-context-sources nil)
  :config
  (with-eval-after-load 'evil
    (evil-set-initial-state 'agent-shell-mode 'emacs)))

(use-package restclient
  :init
  (void/leader-keys
    "rr" '(restclient-http-send-current :which-key "Send request")))

(use-package elfeed)

(setq elfeed-feeds
      '(("https://restofworld.org/feed/" :readable t :title "Rest of World" emacs)
        ("https://www.ben-evans.com/benedictevans?format=rss" :readable t :title "Benedict Evans")
        ("https://www.reddit.com/r/LocalLLaMA.rss" :title "Reddit: LocalLLaMA")))
