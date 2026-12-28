;;; $DOOMDIR/config.el -*- lexical-binding: t; -*-

;;---------------------------------------------------------------
;; GENERAL CONFIG
;;---------------------------------------------------------------
(setq user-full-name "Mohamed Tarek"
      user-mail-address "m96tarek@gmail.com"
      doom-scratch-buffer-major-mode 'emacs-lisp-mode
      confirm-kill-emacs nil
      which-key-use-C-h-commands t
      markdown-fontify-code-blocks-natively t)

;; Editing behavior
(delete-selection-mode 1)  ;; Delete selection when pasting
(setq-default fill-column 120
              delete-by-moving-to-trash t
              delete-trailing-lines t
              scroll-margin 10
              scroll-conservatively 101)

;; Security/annoyance reduction
(advice-add 'risky-local-variable-p :override #'ignore)
(custom-set-variables
 '(warning-suppress-log-types '((lsp-mode) (iedit)))
 '(warning-suppress-types '((iedit))))

(after! treemacs (treemacs-follow-mode 1))
(remove-hook 'text-mode-hook #'auto-fill-mode)

(add-hook! 'better-jumper-post-jump-hook #'recenter)

(use-package! vim-file-locals
  :hook (after-init . vim-file-locals-mode))
;;---------------------------------------------------------------
;; MAGIT CONFIG
;;---------------------------------------------------------------
(after! magit
  ;; (setq magit-save-repository-buffers nil
  ;;       git-commit-style-convention-checks nil
  ;;       magit-display-buffer-function #'magit-display-buffer-same-window-except-diff-v1)

  (add-hook 'magit-process-prompt-functions
            'magit-process-git-credential-manager-core)
  (magit-wip-mode t))

(after! magit-todos
  (setq magit-todos-exclude-globs '("third-party/*" "third_party/*")))

;;---------------------------------------------------------------
;; UI CONFIG
;;---------------------------------------------------------------
(setq doom-theme 'doom-homage-black
      doom-themes-enable-bold t
      doom-themes-enable-italic t
      doom-font (font-spec :family "Google Sans Code NF" :size 15 :weight 'semi-bold)
      doom-variable-pitch-font (font-spec :family "Rubik")
      doom-symbol-font (font-spec :family "Google Sans Code NF" :size 15 :weight 'bold)
      doom-big-font (font-spec :family "Google Sans Code NF" :size 19 :weight 'extra-bold)
      ;; doom-font (font-spec :family "Maple Mono" :size 16 :weight 'semi-bold)
      ;; doom-variable-pitch-font (font-spec :family "Rubik")
      ;; doom-symbol-font (font-spec :family "Maple Mono" :size 16 :weight 'bold)
      ;; doom-big-font (font-spec :family "Maple Mono" :size 19 :weight 'extra-bold)
      display-line-numbers-type 'relative
      +workspaces-on-switch-project-behavior t)

;; Modeline Configuration
(after! doom-modeline
  (setq doom-modeline-buffer-file-name-style 'auto
        doom-modeline-major-mode-icon t
        doom-modeline-window-width-limit (- fill-column 10)
        doom-modeline-modal-icon nil
        evil-normal-state-tag   (propertize "NORMAL")
        evil-emacs-state-tag    (propertize "EMACS")
        evil-insert-state-tag   (propertize "INSERT")
        evil-motion-state-tag   (propertize "MOTION")
        evil-visual-state-tag   (propertize "VISUAL")
        evil-operator-state-tag (propertize "OPERATOR")))

;; Custom Faces
(custom-theme-set-faces! doom-theme
  `(doom-modeline-debug-visual :background ,(doom-blend 'red 'bg 0.3))
  `(mode-line :background ,(doom-color 'base2))
  `(mode-line-inactive :background ,(doom-color 'bg-alt))
  `(hl-line :background ,(doom-blend 'blue 'bg-alt 0.1))
  `(vertical-border :foreground ,(doom-color 'bg-alt))
  `(show-paren-match :background ,(doom-blend 'green 'bg 0.6) :foreground ,(doom-color 'grey))

  '(markdown-header-face-1 :inherit 'org-level-1)
  '(markdown-header-face-2 :inherit 'org-level-2)
  '(markdown-header-face-3 :inherit 'org-level-3)
  '(tide-hl-identifier-face :inherit 'lsp-face-highlight-read)

  ;; Diagnostics
  `(flyspell-incorrect :underline ,(doom-color 'red))
  `(flyspell-duplicate :underline ,(doom-color 'orange))
  `(flymake-warning :underline (:style wave :color ,(doom-color 'yellow)))
  `(flycheck-warning :underline (:style wave :color ,(doom-color 'yellow)))
  `(flycheck-error :underline (:style wave :color ,(doom-color 'red)))
  `(flycheck-info :underline (:style wave :color ,(doom-color 'green)))
  `(lsp-ui-peek-highlight :foreground ,(doom-color 'blue))

  ;; Debugging
  `(breakpoint-enabled :background ,(doom-color 'red) :foreground ,(doom-lighten (doom-color 'red) 0.5))
  `(dap-ui-pending-breakpoint-face :background ,(doom-color 'red) :foreground "white")
  `(dap-ui-verified-breakpoint-face :background ,(doom-blend 'red 'bg 0.2)))

(defface breakpoint-enabled '((t)) "Breakpoint face.")

;; Popup Rules
;; (set-popup-rules!
;;   '(("^\\*helpful" :size 0.35)
;;     ("^\\*Ibuffer\\*$" :size 0.35)
;;     ("^\\*info.*" :size 80 :side right)
;;     ("^\\*Man.*" :size 80 :side right)
;;     ("^\\*keycast.*" :size 50 :side right)
;;     ("^\\*Customize" :actions display-buffer)
;;     ("^\\*edit-indirect" :size 0.6)
;;     ("^\\*grep\\*$" :size 0.35)
;;     ("\\*.*server log\\*$" :side top :size 0.20 :select nil)))

;; Render \uXXXX and \UXXXXXXXX escape sequences as their actual glyphs
(defvar +unicode-preview-escapes-keywords
  '(("\\\\u\\([0-9a-fA-F]\\{4\\}\\)"
     (0 (prog1 nil
          (compose-region (match-beginning 0) (match-end 0)
                          (string-to-number (match-string 1) 16)))))
    ("\\\\U00\\([0-9a-fA-F]\\{6\\}\\)"
     (0 (prog1 nil
          (compose-region (match-beginning 0) (match-end 0)
                          (string-to-number (match-string 1) 16))))))
  "Font-lock keywords that display \\uXXXX and \\U00XXXXXX as real characters.")

(define-minor-mode +unicode-preview-mode
  "Preview Unicode escape sequences as the characters they represent."
  :lighter " \\u"
  (if +unicode-preview-escapes-mode
      (font-lock-add-keywords nil +unicode-preview-escapes-keywords 'append)
    (font-lock-remove-keywords nil +unicode-preview-escapes-keywords)
    (with-silent-modifications
      (decompose-region (point-min) (point-max))))
  (when font-lock-mode
    (font-lock-flush)
    (font-lock-ensure)))

;;---------------------------------------------------------------
;; BROWSER CONFIG
;;---------------------------------------------------------------
(setq browse-url-browser-function 'browse-url-generic
      browse-url-generic-program
      (cond
       ((executable-find "helium-browser") "helium-browser")
       ((executable-find "thorium-browser") "thorium-browser")
       ((executable-find "thorium") "thorium")
       ((executable-find "fireox") "firefox")
       ((executable-find "floorp") "floorp")))

;;---------------------------------------------------------------
;; EVIL CONFIG
;;---------------------------------------------------------------
(setq evil-cross-lines t
      evil-split-window-below t
      evil-vsplit-window-right t
      evil-ex-substitute-global t
      evil-kill-on-visual-paste nil
      evil-escape-key-sequence "jk"
      evil-escape-delay 0.1)

(after! evil
  (evil-define-text-object evil-inner-buffer (count &optional beg end type)
    (list (point-min) (point-max)))
  (define-key evil-inner-text-objects-map "g" 'evil-inner-buffer))

(after! evil-snipe
  (setq evil-snipe-scope 'buffer
        evil-snipe-repeat-scope 'buffer))

;;---------------------------------------------------------------
;; ESHELL CONFIG
;;---------------------------------------------------------------
(after! eshell
  ;; eshell-mode imenu index
  (add-hook! 'eshell-mode-hook (setq-local imenu-generic-expression '(("Prompt" " λ \\(.*\\)" 1))))

  (defun eshell/l (&rest args) (eshell/ls "-l" args))
  (defun eshell/e (file) (find-file file))
  (defun eshell/md (dir) (eshell/mkdir dir) (eshell/cd dir))
  (defun eshell/ft (&optional arg) (treemacs arg))

  (defun eshell/up (&optional pattern)
    (let ((p (locate-dominating-file
              (f-parent default-directory)
              (lambda (p)
                (if pattern
                    (string-match-p pattern (f-base p))
                  t)))
             ))
      (eshell/pushd p))))
;;---------------------------------------------------------------
;;https://google.com
;; LSP MODE
;;---------------------------------------------------------------
(setq compilation-read-command t)

(after! lsp-mode
  ;; General Settings
  (setq lsp-log-io nil
        lsp-lens-mode t
        +lsp-prompt-to-install-server 'quiet
        lsp-headerline-breadcrumb-enable t
        lsp-headerline-breadcrumb-icons-enable t
        lsp-headerline-breadcrumb-segments '(path-up-to-project file symbols)
        lsp-imenu-index-symbol-kinds '(File Module Namespace Package Class Method
                                       Enum Interface Function Variable Constant
                                       Struct Event Operator TypeParameter))

  ;; Ignored directories
  (dolist (dir '("[/\\\\]\\.ccls-cache\\'"
                 "[/\\\\]\\.mypy_cache\\'"
                 "[/\\\\]\\.pytest_cache\\'"
                 "[/\\\\]\\.cache\\'"
                 "[/\\\\]\\.clwb\\'"
                 "[/\\\\]__pycache__\\'"
                 "[/\\\\]third_party\\'"
                 "[/\\\\]third-party\\'"
                 "[/\\\\]buildtools\\'"
                 "[/\\\\]out\\'"
                 "[/\\\\]build\\'"
                 ))
    (push dir lsp-file-watch-ignored-directories)))

;;--------------
;; WEB MODE
;;--------------
(after! web-mode
  (web-mode-toggle-current-element-highlight)
  (web-mode-dom-errors-show)
  (add-to-list 'auto-mode-alist '("\\.html\\'" . web-mode))
  (add-to-list 'auto-mode-alist '("\\.jinja2\\'" . web-mode))
  (add-to-list 'web-mode-engines-alist '("\\.jinja2\\'" . "django"))
  (setq web-mode-enable-auto-pairing t
        web-mode-enable-auto-closing t
        web-mode-enable-auto-indentation t))

;;--------------
;; LUA MODE
;;--------------
(after! lsp-lua
  (setq lsp-lua-hint-enable t
        lsp-lua-telemetry-enable nil
        lsp-lua-workspace-max-preload 10000
        lsp-lua-workspace-preload-file-size 1000))

;;--------------
;; C/C++ MODE
;;--------------
(after! lsp-clangd
  (setq lsp-clients-clangd-args '("-j=3"
                                  "--background-index"
                                  "--clang-tidy"
                                  "--completion-style=detailed"
                                  "--header-insertion=never"
                                  "--header-insertion-decorators=0"))
  (set-lsp-priority! 'clangd 2)
  (after! dap-mode (require 'dap-codelldb)))
(add-to-list 'auto-mode-alist '("\\.inl\\'" . +cc-c-c++-objc-mode))
(add-to-list 'auto-mode-alist '("\\.inc\\'" . +cc-c-c++-objc-mode))

;;--------------
;; NIX MODE
;;--------------
(after! nix-mode
  (set-formatter! 'alejandra
    '("alejandra" "--quiet")
    :modes '(nix-mode)))
(after! nix-ts-mode
  (set-formatter! 'alejandra
    '("alejandra" "--quiet")
    :modes '(nix-ts-mode)))
(after! lsp-mode
  (setq lsp-disabled-clients
        '((nix-mode . nix-nil)
          (nix-ts-mode . nix-nil)))

  (setopt lsp-nix-nixd-server-path "nixd"
          lsp-nix-nixd-formatting-command ["alejandra" "--quiet"]
          lsp-nix-nixd-nixos-options-expr "(builtins.getFlake \"/home/xero/XeroNixOS\").nixosConfigurations.XeroNixOS.options"
          lsp-nix-nixd-home-manager-options-expr "(builtins.getFlake \"/home/xero/XeroNixOS\").homeConfigurations.\"xero\".options"
          lsp-nix-nixd-nixpkgs-expr "import <nixpkgs> { }"))

;;--------------
;; JAVA MODE
;;--------------
(after! lsp-java
  (setq lsp-java-vmargs
        `("-XX:GCTimeRatio=9"
          ;; G1GC
          "-XX:+UseG1GC"
          "-XX:MaxGCPauseMillis=200"
          ;; ZGC
          ;; "-XX:+UseZGC"
          ;; "-XX:ZAllocationSpikeTolerance=5.0"
          ;; Shenandoah
          ;; "-XX:+UseShenandoahGC"
          ;; "-XX:ShenandoahGCMode=iu"
          ;;
          "-XX:+HeapDumpOnOutOfMemoryError"
          "-XX:SoftRefLRUPolicyMSPerMB=50"
          "-Dsun.zip.disableMemoryMapping=true"
          "-Djava.awt.headless=true"
          "-Xms2G"
          "-Xmx4G")
        lsp-java-completion-max-results 50
        lsp-java-progress-reports nil
        lsp-java-autobuild-enabled nil
        lsp-java-jdt-download-url "https://www.eclipse.org/downloads/download.php?file=/jdtls/milestones/1.47.0/jdt-language-server-1.47.0-202505151856.tar.gz"))

;;--------------
;; LSP UI CONFIG
;;--------------
(after! lsp-ui
  (setq lsp-ui-doc-enable t
        lsp-ui-doc-show-with-mouse t
        lsp-ui-doc-include-signature t
        lsp-modeline-workspace-status-enable nil
        lsp-ui-doc-max-height 15
        lsp-ui-doc-max-width 100
        lsp-ui-sideline-enable t
        lsp-ui-sideline-show-code-actions nil))
;;---------------------------------------------------------------
;; ORG MODE
;;---------------------------------------------------------------
(after! org
  ;; File Locations
  (setq org-directory "~/org/"
        org-agenda-files '("~/org/agenda.org")
        org-ellipsis " ▼ "
        org-hide-emphasis-markers t
        org-pretty-entities t
        org-babel-python-command "python3"
        org-bullets-bullet-list '("#"))

  ;; Todo Keywords
  (setq org-todo-keywords
        '((sequence "TODO(t)" "NEXT(n)" "WAIT(w)" "|" "DONE(d)" "CANC(c)")))

  ;; Capture Templates
  (setq org-capture-templates
        '(("t" "Personal todo" entry
           (file+headline +org-capture-todo-file "Inbox")
           "* TODO %?\n%i" :prepend t :kill-buffer t)
          ("n" "Personal notes" entry
           (file+headline +org-capture-notes-file "Inbox")
           "* %u %?\n%i" :prepend t :kill-buffer t)

          ;; Will use {project-root}/{todo,notes,changelog}.org, unless a
          ;; {todo,notes,changelog}.org file is found in a parent directory.
          ("p" "Templates for projects")
          ("pt" "Project todo" entry       ; {project-root}/todo.org
           (file+headline +org-capture-project-todo-file "Inbox")
           "* TODO %?\n%i" :prepend t :kill-buffer t)
          ("pn" "Project notes" entry      ; {project-root}/notes.org
           (file+headline +org-capture-project-notes-file "Inbox")
           "* TODO %?\n%i" :prepend t :kill-buffer t)
          ("pc" "Project changelog" entry  ; {project-root}/changelog.org
           (file+headline +org-capture-project-notes-file "Unreleased")
           "* TODO %?\n%i" :prepend t :kill-buffer t))))

(after! (:and org-agenda all-the-icons)
  (setq org-agenda-category-icon-alist
        `(("work" ,(list (all-the-icons-material "work")) nil nil :ascent center)
          ("chore" ,(list (all-the-icons-material "home")) nil nil :ascent center)
          ("events" ,(list (all-the-icons-material "event")) nil nil :ascent center)
          ("todo" ,(list (all-the-icons-material "check_box")) nil nil :ascent center)
          ("solution" ,(list (all-the-icons-material "done")) nil nil :ascent center)
          ("birthday" ,(list (all-the-icons-material "cake")) nil nil :ascent center)
          ("anniversary" ,(list (all-the-icons-material "favorite")) nil nil :ascent center))))

;;---------------------------------------------------------------
;; DRAG-STUFF
;;---------------------------------------------------------------
(use-package! drag-stuff
  :defer t  ; Important for Doom's lazy loading
  :init
  (drag-stuff-global-mode 1)
  :config
  ;; Exception modes
  (dolist (mode '(term-mode vterm-mode eshell-mode pdf-view-mode))
    (add-to-list 'drag-stuff-except-modes mode))

  ;; Settings
  (setq drag-stuff-modify-undone nil
        drag-stuff-delay 0.02
        drag-stuff-highlight t)

  ;; Safer keybindings (these work in both terminal and GUI)
  (map! :n "M-C-h"  #'drag-stuff-left
        :n "M-C-l" #'drag-stuff-right
        :n "M-C-j"  #'drag-stuff-down
        :n "M-C-k"    #'drag-stuff-up))

;;---------------------------------------------------------------
;; PYTHON MODE
;;---------------------------------------------------------------
;;;###autoload
(defun get-python-path ()
  "Get the path of Python executable."
  (interactive)
  (let ((venv-path (getenv "VIRTUAL_ENV"))
        (py-path nil))
    ;; Decide which python executable to use for mypy
    (if venv-path
        (setq py-path (concat venv-path "/bin/python"))
      (progn
        (setq py-path (executable-find "python3"))
        (unless py-path
          (setq py-path (executable-find "python"))
          (unless py-path
            (setq py-path "python")))))
    (message "Python path: %s" py-path)
    py-path))

(map!
 (:after python
  :localleader
  :map python-mode-map
  (:prefix ("v" . "ENV")
           "c" #'conda-env-activate
           "C" #'conda-env-deactivate
           "v" #'poetry-venv-toggle
           "P" #'pyvenv-workon
           "p" #'pyvenv-activate))
 (:after pyenv-mode
         (:map pyenv-mode-map
               "C-c C-s" nil
               "C-c C-u" nil)))

(after! python
  (setq python-indent-offset 4
        python-shell-interpreter "python"
        pippel-python-command "python")
  (when (file-exists-p! "~/.conda")
    (setq conda-env-home-directory (expand-file-name "~/.conda"))))

(after! lsp-pyright
  (setq lsp-pyright-auto-import-completions t
        lsp-pyright-langserver-command "basedpyright"
        lsp-pyright-diagnostic-mode "workspace"
        lsp-pyright-python-executable-cmd "python3"
        lsp-pyright-typechecking-mode "basic"
        lsp-pyright-auto-search-paths t
        lsp-pyright-use-library-code-for-types t))

(after! pipenv
  (setq pipenv-with-projectile t)
  ;; Override pipenv--clean-response to trim color codes
  (defun pipenv--clean-response (response)
    "Clean up RESPONSE from shell command."
    (replace-regexp-in-string "\n\\[0m$" "" (s-chomp response)))

  ;; restart flycheck-mode after env activate and deactivate
  (dolist (func '(pipenv-activate pipenv-deactivate))
    (progn
      (when (modulep! :checkers syntax)
        (advice-add func :after #'reset-flycheck))
      (advice-add func :after #'+lsp/restart))))


(after! conda
  ;; restart flycheck-mode after env activate and deactivate
  (dolist (func '(conda-env-activate conda-env-deactivate))
    (progn
      (when (modulep! :checkers syntax)
        (advice-add func :after #'reset-flycheck))
      (advice-add func :after #'+lsp/restart))))

(after! poetry
  (remove-hook 'python-mode-hook #'poetry-tracking-mode)
  (dolist (func '(poetry-venv-workon poetry-venv-deactivate))
    (progn
      (when (modulep! :checkers syntax)
        (advice-add func :after #'reset-flycheck))
      (advice-add func :after #'+lsp/restart))))

;; For pytest-mode
(set-evil-initial-state! '(comint-mode) 'normal)


(after! dap-python
  (setq dap-python-executable "python3"
        dap-python-debugger 'debugpy))

;;---------------------------------------------------------------
;; AUTOLOAD FUNCTIONS
;;---------------------------------------------------------------
;;;###autoload
(defun toggle-display-line-numbers-type ()
  (interactive)
  (if display-line-numbers-type
      (setq display-line-numbers-type nil)
    (setq display-line-numbers-type t))
  (revert-buffer-no-confirm))

;; a function to toggle 'transparency'
;;;###autoload
(defun toggle-transparency ()
  (interactive)
  (let* ((alpha (frame-parameter nil 'alpha-background))
         (active (if (numberp alpha) alpha (car alpha))))
    (set-frame-parameter
     nil 'alpha-background
     (if (eql active 100)
         95 100))))

;;---------------------------------------------------------------
;; KEYBINDINGS
;;---------------------------------------------------------------
(defun my/fold-methods-except-current-and-return ()
  "Fold all class methods EXCEPT the current one."
  (interactive)
  (save-excursion
    (goto-char (point-min))
    (execute-kbd-macro (kbd "2 z m")))  ; Fold everything
  (execute-kbd-macro (kbd "z a"))
  (execute-kbd-macro (kbd "z z")))      ; Unfold at current position

(defun my/fold-all-methods-and-return ()
  "Fold all class methods EXCEPT the current one."
  (interactive)
  (save-excursion
    (goto-char (point-min))
    (execute-kbd-macro (kbd "2 z m")))) ; Fold everything

;; Distinguish C-i from TAB (important for terminal users)
(when (display-graphic-p)
  (define-key input-decode-map "\C-i" [C-i])
  (map! "<C-i>" #'evil-jump-forward))

;;; Core Keybindings
(map!
 ;; Basic Navigation
 :i "M-j" #'next-line
 :i "M-k" #'previous-line
 :i "M-h" #'backward-char
 :i "M-l" #'forward-char
 :gnvi "C-S-v" #'yank
 :gnmvi "C-e" #'doom/forward-to-last-non-comment-or-eol
 :gnmvi "C-a" #'doom/backward-to-bol-or-indent
 :gi "C-k" #'kill-line

 ;; Conflict with vertico
 :g "C-SPC" nil :g "C-@" nil
 :gn "C-t" nil

 ;; Window Management
 :n "C-S-k"     #'evil-scroll-line-up
 :n "C-S-j"     #'evil-scroll-line-down
 :n "C-S-h"     #'+tabs:previous-or-goto
 :n "C-S-l"     #'+tabs:next-or-goto
 :gn "M-h"       #'evil-window-left
 :gn "M-l"       #'evil-window-right
 :gn "M-j"       #'evil-window-down
 :gn "M-k"       #'evil-window-up
 "C-<left>"  #'evil-window-increase-width
 "C-<right>" #'evil-window-decrease-width
 "C-<up>"    #'evil-window-increase-height
 "C-<down>"  #'evil-window-decrease-height


 ;; Text Editing
 :i "C-S-w" #'kill-word
 :i "M-d" #'evil-multiedit-match-symbol-and-next
 "M-z" #'undo
 "M-Z" #'redo
 "M-c" #'evil-yank
 "M-v" #'evil-paste-after
 "M-s" #'evil-write-all
 "M-/" #'evilnc-comment-or-uncomment-lines
 "M-a" #'align-regexp


 ;; frame-local font scaling
 "M-0"   #'doom/reset-font-size
 "M-="   #'doom/increase-font-size
 "M--"   #'doom/decrease-font-size

 ;; Search
 "M-f" #'consult-ripgrep
 "C-s" #'+default/search-buffer

 "M-p"   (λ! (projectile-invalidate-cache nil) (projectile-find-file))
 ;; Macros
 "<M-m>" #'kmacro-call-macro)

(evil-define-minor-mode-key 'insert 'corfu-mode (kbd "C-g") #'corfu-quit)

;;; Leader Keybindings https://www.google.com
(map! :leader
      :desc "Fold Methods EXCEPT POINT" "z" #'my/fold-methods-except-current-and-return
      :desc "Fold All Methods" "Z" #'my/fold-all-methods-and-return

      ;; Toggle
      (:prefix "t"
               "C" #'colorful-mode
               "T" #'toggle-transparency
               "I" #'lsp-inlay-hints-mode
               "u" #'+unicode-preview-mode)

      (:prefix "s"                      ; search
       :desc "Open link at point"    "l" #'link-hint-open-link-at-point)

      (:prefix "TAB"
       :desc "Load worksapce from file" "L" #'+workspace/load
       :desc "Swap left"  "h" #'+workspace/swap-left
       :desc "Swap right" "l" #'+workspace/swap-right))

(map!
 (:prefix "C-x"
  :n "e"  #'pp-eval-last-sexp)
 (:prefix "C-c"
  :desc "Text properties at point" :nmv "f" (cmd! (message "%S" (text-properties-at (point))))))

(map!
 ;; Elisp Mode
 (:after elisp-mode
  :map emacs-lisp-mode-map
  :n "gh" #'helpful-at-point)

 ;; Org Mode
 (:after org
         ;; Evil-Org
         (:after evil-org
          :map evil-org-mode-map
          :i "C-d" nil :i "C-t" nil :i "C-h" nil :i "C-k" nil) ; Unbinds

         (:map org-mode-map
          :localleader
          "z" #'org-add-note
          "L" #'org-toggle-link-display))

 ;; LSP UI
 (:after lsp-ui
  (:map lsp-ui-mode-map
        "C-j" #'lsp-ui-doc-mode)

  (:map lsp-ui-peek-mode-map
        "h" #'lsp-ui-peek--select-prev-file
        "j" #'lsp-ui-peek--select-next
        "k" #'lsp-ui-peek--select-prev
        "l" #'lsp-ui-peek--select-next-file)

  :nv "gb" #'lsp-ui-peek-jump-backward)

 ;; Vertico (if enabled)
 (:when (modulep! :completion vertico)
   (:after vertico
    :map vertico-map
    "C-j" #'vertico-next
    "C-k" #'vertico-previous
    "C-M-<return>" #'+vertico/embark-preview
    "C-n" #'vertico-next
    "C-p" #'vertico-previous
    "C-M-k" #'+vertico/previous-candidate-preview
    "C-M-j" #'+vertico/next-candidate-preview
    "C-S-p" #'vertico-previous-group
    "C-S-n" #'vertico-next-group)

   (:after minibuffer
    :map minibuffer-local-map
    "M-RET" #'vertico-exit-input))

 ;; Info Mode
 (:after evil-collection-info
  :map Info-mode-map
  "/" #'Info-search
  "?" #'Info-search-backward)

 ;; Minibuffer (global)
 (:after minibuffer
  :map minibuffer-local-map
  "C-t" #'marginalia-cycle
  "C-k" #'kill-line))
