;;; +ui.el -*- lexical-binding: t; -*-

;; Theme and Font Configuration
(setq doom-theme 'doom-tomorrow-night
      doom-themes-enable-bold t
      doom-themes-enable-italic t
      doom-font (font-spec :family "Google Sans Code NF" :size 16 :weight 'semi-bold)
      doom-variable-pitch-font (font-spec :family "Rubik")
      doom-symbol-font (font-spec :family "Google Sans Code NF" :size 16 :weight 'bold)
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

;; Terminal-specific settings
(unless (display-graphic-p)
  (custom-set-faces!
    `(mode-line-inactive :background ,(doom-darken (doom-color 'bg-alt) 0.05) :foreground ,(doom-color 'fg))))


;; Popup Rules
(set-popup-rules!
  '(("^\\*helpful" :size 0.35)
    ("^\\*Ibuffer\\*$" :size 0.35)
    ("^\\*info.*" :size 80 :side right)
    ("^\\*Man.*" :size 80 :side right)
    ("^\\*keycast.*" :size 50 :side right)
    ("^\\*Customize" :actions display-buffer)
    ("^\\*edit-indirect" :size 0.6)
    ("^\\*grep\\*$" :size 0.35)
    ("\\*.*server log\\*$" :side top :size 0.20 :select nil)))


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
