;;; $DOOMDIR/init.el -*- lexical-binding: t; -*-


(doom! :completion
       ;;company                             ; the ultimate code completion backend
       (corfu +orderless +icons +dabbrev)    ; complete with cap(f), cape and a flying feather!
       ;;helm                                ; the *other* search engine for love and life
       ;;ido                                 ; the other *other* search engine...
       ;;ivy                                 ; a search engine for love and life
       (vertico +icons)                      ; the search engine of the future

       :ui
       ;;deft                                ; notational velocity for Emacs
       doom                                  ; what makes DOOM look the way it does
       dashboard                             ; a nifty splash screen for Emacs
       ;;doom-quit                           ; DOOM quit-message prompts when you quit Emacs
       ;;(emoji +unicode)                    ; 🙂
       hl-todo                               ; highlight TODO/FIXME/NOTE/DEPRECATED/HACK/REVIEW
       indent-guides                         ; highlighted indent columns
       ligatures                             ; ligatures and symbols to make your code pretty again
       ;;minimap                             ; show a map of the code on the side
       modeline                              ; snazzy, Atom-inspired modeline, plus API
       nav-flash                             ; blink cursor line after big motions
       ;;neotree                             ; a project drawer, like NERDTree for vim
       ophints                               ; highlight the region an operation acts on
       (popup +defaults +all)                ; tame sudden yet inevitable temporary windows
       (smooth-scroll)                       ; So smooth you won't believe it's not butter
       tabs                                  ; a tab bar for Emacs
       (treemacs +lsp)                       ; a project drawer, like neotree but cooler
       ;;unicode                             ; extended unicode support for various languages
       (vc-gutter +pretty)                   ; vcs diff in the fringe
       vi-tilde-fringe                       ; fringe tildes to mark beyond EOB
       ;;window-select                       ; visually switch windows
       workspaces                            ; tab emulation, persistence & separate workspaces
       (zen +focus)                          ; distraction-free coding or writing

       :editor
       (evil +everywhere)                    ; come to the dark side, we have cookies
       file-templates                        ; auto-snippets for empty files
       fold                                  ; (nigh) universal code folding
       (format +onsave +lsp)                 ; automated prettiness
       ;;god                                 ; run Emacs commands without modifier keys
       ;;lispy                               ; vim for lisp, for people who don't like vim
       multiple-cursors                      ; editing in many places at once
       ;;objed                               ; text object editing for the innocent
       ;;parinfer                            ; turn lisp into python, sort of
       rotate-text                           ; cycle region at point between text candidates
       snippets                              ; my elves. They type so I don't have to
       (whitespace +guess +trim)             ; a butler for your whitespace
       word-wrap                             ; soft wrapping with language-aware indent

       :emacs
       (dired +icons +dirvish)               ; making dired pretty [functional]
       electric                              ; smarter, keyword-based electric-indent
       ;;eww                                 ; the internet is gross
       (ibuffer +icons)                      ; interactive buffer management
       tramp                                 ; remote files at your arthritic fingertips
       undo                                  ; persistent, smarter undo for your inevitable mistakes
       vc                                    ; version-control and Emacs, sitting in a tree

       :term
       eshell                                ; the elisp shell that works everywhere
       ;;shell                               ; simple shell REPL for Emacs
       ;;term                                ; basic terminal emulator for Emacs
       ;;vterm                               ; almost the best terminal emulation in Emacs
       (ghostel +everywhere)                 ; the best terminal emulation in Emacs

       :checkers
       (syntax +icons)                       ; tasing you for every semicolon you forget
       ;;(spell +flyspell)                   ; tasing you for misspelling mispelling
       ;;grammar                             ; tasing grammar mistake every you make

       :tools
       ;;ansible
       ;;biblio                              ; Writes a PhD for you (citation needed)
       ;;collab                              ; buffers with friends
       debugger                              ; stepping through code, to help you add bugs
       direnv
       ;;docker
       editorconfig                          ; let someone else argue about tabs vs spaces
       ;;ein                                 ; tame Jupyter notebooks with emacs
       (eval +overlay)                       ; run code, run (also, repls)
       lookup                                ; navigate your code and its documentation
       ;;llm                                 ; when I said you needed friends, I didn't mean...
       (lsp +peek)                           ; M-x vscode
       magit                                 ; a git porcelain for Emacs
       make                                  ; run make tasks from Emacs
       ;;pass                                ; password manager for nerds
       pdf                                   ; pdf enhancements
       ;;terraform                           ; infrastructure as code
       ;;tmux                                ; an API for interacting with tmux
       tree-sitter                           ; syntax and parsing, sitting in a tree...
       ;;upload                              ; map local to remote projects via ssh/ftp

       :os
       (:if (featurep :system 'macos) macos) ; improve compatibility with macOS
       tty                                   ; improve the terminal Emacs experience

       :lang
       ;;ada                                 ; In strong typing we (blindly) trust
       ;;elixir                              ; erlang done right
       ;;elm                                 ; care for a cup of TEA?
       ;;latex                               ; writing papers in Emacs has never been so fun
       (cc +lsp +tree-sitter)
       (csharp +dotnet +lsp +tree-sitter)
       data
       emacs-lisp
       (go +lsp +tree-sitter)
       (graphql +lsp +tree-sitter)
       (json +lsp +tree-sitter)
       (java +lsp +tree-sitter)
       (javascript +lsp +tree-sitter)
       (kotlin +lsp +tree-sitter)
       (lua +lsp +tree-sitter)
       (markdown +grip +lsp +tree-sitter)
       (nix +lsp +tree-sitter)
       (org +pretty)
       (python +lsp +tree-sitter +pyright)
       (rust +lsp +tree-sitter)
       (scala +lsp +tree-sitter)
       (sh +lsp +tree-sitter)
       (web +lsp +tree-sitter)
       (yaml +lsp +tree-sitter)
       (zig +lsp +tree-sitter)
       (fortran +lsp +intel)
       (gdscript +lsp +tree-sitter)
       (haskell +lsp +tree-sitter)
       (ocaml +lsp)
       (odin +lsp +tree-sitter)
       (qt +lsp +tree-sitter)
       (rest +jq)
       (scad +lsp +tree-sitter)

       :email
       ;;(mu4e +org +gmail)
       ;;notmuch
       ;;(wanderlust +gmail)

       :app
       ;;calendar
       ;;emms
       ;;everywhere                          ; *leave* Emacs!? You must be joking
       ;;irc                                 ; how neckbeards socialize
       ;;(rss +org)                          ; emacs as an RSS reader

       :config
       ;;literate
       (default +bindings +smartparens))


(setq custom-file (expand-file-name "custom.el" doom-local-dir))
(load custom-file 'no-error 'no-message)

(add-to-list 'default-frame-alist '(alpha-background . 95))
(add-to-list 'default-frame-alist '(fullscreen . maximized))
(setq corfu-preview-current nil
      corfu-auto nil)
