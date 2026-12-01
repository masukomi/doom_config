;; -*- no-byte-compile: t; -*-
;;; $DOOMDIR/packages.el

;; To install a package with Doom you must declare them here and run 'doom sync'
;; on the command line, then restart Emacs for the changes to take effect -- or
;; use 'M-x doom/reload'.


;; To install SOME-PACKAGE from MELPA, ELPA or emacsmirror:
;(package! some-package)

;; To install a package directly from a remote git repo, you must specify a
;; `:recipe'. You'll find documentation on what `:recipe' accepts here:
;; https://github.com/radian-software/straight.el#the-recipe-format
;(package! another-package
;  :recipe (:host github :repo "username/repo"))

;; If the package you are trying to install does not contain a PACKAGENAME.el
;; file, or is located in a subdirectory of the repo, you'll need to specify
;; `:files' in the `:recipe':
;(package! this-package
;  :recipe (:host github :repo "username/repo"
;           :files ("some-file.el" "src/lisp/*.el")))

;; If you'd like to disable a package included with Doom, you can do so here
;; with the `:disable' property:
;(package! builtin-package :disable t)

;; You can override the recipe of a built in package without having to specify
;; all the properties for `:recipe'. These will inherit the rest of its recipe
;; from Doom or MELPA/ELPA/Emacsmirror:
;(package! builtin-package :recipe (:nonrecursive t))
;(package! builtin-package-2 :recipe (:repo "myfork/package"))

;; Specify a `:branch' to install a package from a particular branch or tag.
;; This is required for some packages whose default branch isn't 'master' (which
;; our package manager can't deal with; see radian-software/straight.el#279)
;(package! builtin-package :recipe (:branch "develop"))

;; Use `:pin' to specify a particular commit to install.
;(package! builtin-package :pin "1a2b3c4d5e")


;; Doom's packages are pinned to a specific commit and updated from release to
;; release. The `unpin!' macro allows you to unpin single packages...
;(unpin! pinned-package)
;; ...or multiple packages
;(unpin! pinned-package another-pinned-package)
;; ...Or *all* packages (NOT RECOMMENDED; will likely break things)
;(unpin! t)


; INTERACTION STUFF
; (package! avy) it's installed by default so no need for it here
;                check out the gs prefix for many doom specific avy jump things
(package! evil-surround)
(package! expand-region)
(package! buffer-move)
(package! reformatter)
; Shows keyboard macros or latest interactive commands as emacs lisp.
(package! elmacro)
; A GNU Emacs library to ensure environment variables inside Emacs look the same as in the user's shell.
(package! exec-path-from-shell)
; use sane regexp (PCRE) in emacs
(package! pcre2el)

(package! undo-tree)

; UI STUFF
;
; a theme specifically for writing prose
(package! poet-theme)

;; normally centaur-tabs is included via "tabs" in init.el
;; However, there's a bug in it that I have fixed locally.
(package! centaur-tabs)
  ; :recipe (:local-repo "~/workspace/centaur-tabs"))

; extends Vline Mode https://www.emacswiki.org/emacs/VlineMode
(package! col-highlight)
;; (column-highlight-mode 0) ; 1 = highlighting, 0 = off
; TODO re column-highlight change the color
; list-faces-display
; shows you a col-highlight face that controls the color of the highlight column
; edit that face to change what it looks like.

(package! winpulse
  :recipe (:host github :repo "xenodium/winpulse"))
;; (use-package winpulse
;;   :vc (:url "https://github.com/xenodium/winpulse"
;;        :rev :newest)
;;   :config
;;   (winpulse-mode +1))

(package! darktooth-theme)
;; (package! minimap)
(package! nerd-icons)
(package! nlinum-relative)
; extends org-mode's clickable link support to other modes
; the built-in version is goto-address mode which works well,
; but doesn't support as many link types
(package! orglink)
(package! powerline)

; treemacs-icons-dired gives icons by each file in dired
(package! treemacs-icons-dired)

; Pins the most recent method signature to the top of the window
; https://github.com/alphapapa/topsy.el#readme
(package! topsy
  :recipe (:host github :repo "alphapapa/topsy.el"))
(package! rainbow-mode)
;; (package! visual-regexp-steroids)
(package! xterm-color)
; (package! git-gutter)
;; (package! git-gutter-fringe)


; LANGUAGES
; -- Crystal
(package! crystal-mode)

; -- Docker
(package! dockerfile-mode)

; -- Dylan
; The dylan package (Dylan editing modes)
(package! dylan)
; The dime package (Dylan interaction mode, an IDE derived from SLIME):
; requires dswank to be installed which is part of OpenDylan
; see https://github.com/dylan-lang/dylan-emacs-support?tab=readme-ov-file#setting-up-dime
; for instructions on configuring dime in emacs once you have it installed
;(package! dime)

; -- Elisp
(package! elisp-autofmt)

; -- Elixir (with treesitter)
(package! elixir-ts-mode)

; -- Fennel
; https://github.com/emacsmirror/fennel-mode#readme
;; (package! fennel-mode)
; LSP language server for fennel
;; (package! fennel-ls
;;   :recipe (:host sourcehut :repo "xerool/fennel-ls"))

; -- Fish shell
(package! fish-mode)

; -- HTML, JavaScript, CSS
(package! handlebars-mode)
(package! htmlize)
(package! multi-web-mode)
(package! polymode)
(package! sass-mode)
(package! web-mode)
(package! typescript-mode)
(package! tt-mode) ; Perl Template Toolkit & Raku Template6
(package! json-reformat)

(package! erb-mode
  :recipe (:host github :repo "qdzhang/erb-mode"))

; -- Language Server Protocol (lsp) stuff
(package! lsp-mode) ; https://emacs-lsp.github.io/lsp-mode/
(package! lsp-ui) ; https://emacs-lsp.github.io/lsp-ui/

; -- Lua
;; (package! lua-mode)

; -- protobuffers
(package! protobuf-mode)

; -- Raku
(package! raku-mode)
(package! ob-raku)

; -- Ruby
(package! rubocop :disable t) ; arg fuck off rubocop!
(package! rspec-mode)
;; (package! ruby-hash-syntax)
(package! ruby-tools) ; https://github.com/rejeep/ruby-tools.el

; -- Rust
(package! rust-mode)

; -- Schemes
; (package! geiser-chicken) # FORBIDDEN - EVIL BREAKS EVERYTHING
(package! racket-mode)
(package! scheme-complete)
(package! scribble-mode) ; racket documentation is "scribble"

; -- SQL
(package! sql-indent)

; -- Svelte
(package! svelte-mode)

; -- Wisp
; whitespace indented scheme
; https://www.draketo.de/software/wisp
; ships with Guile
;
(package! wisp-mode)

; -- Yaml
(package! yaml-mode)

; -- Markdown
; ; DISABLED because the one that ships with doom is dog slow, and the default one
; ; keeps making things bounce as I navigate the document. That's probably a bad
; ; interaction with my theme or something but I don't feel like fighting it any more.
; (package! markdown-mode)
; (package! markdown-toc)
; (package! edit-indirect )
; (package! evil-markdown :recipe (:host github :repo "Somelauw/evil-markdown") )


; -- Org-Mode
; newer version of org mode broke searching in folder sections
; Please revisit this ticket and see if it's changed
; https://github.com/doomemacs/doomemacs/issues/6478
; last revisited by me on Aug 29, 2023.
; last update to ticket was Jan 27, 2023
;
(package! org-mode) ; :pin "971eb6885ec996c923e955730df3bafbdc244e54")

; pretty bullets
;; (package! org-bullets)
; in config: (add-hook 'org-mode-hook (lambda () (org-bullets-mode 1)))
; alternative org-superstar adds fancyness to unordered lists
; (package! org-superstar)
; in config: (add-hook 'org-mode-hook (lambda () (org-superstart-mode 1)))

; Make invisible parts of Org elements appear visible. Usually emphasis markers.
; See https://github.com/awth13/org-appear for docs.
(package! org-appear
  :recipe (:host github
           :repo "awth13/org-appear"))
(package! evil-org)
(package! org-hide-drawers)
(package! org-modern)
(package! ox-clip)
(package! ox-epub)
(package! ox-epub-k
   :recipe (:local-repo "~/workspace/ox-epub-k"))
; fiction-writing helpers (characters, dates, TOC, chat blocks…)
(package! writing-k
   :recipe (:local-repo "~/workspace/writing-k"))
(package! ox-gfm)
; ox-pandoc has a lot of configuration stuff
; https://github.com/kawabata/ox-pandoc
(package! ox-pandoc)
(package! denote)
(package! plantuml-mode)
; (package! flycheck-plantuml)
(package! org-attach-screenshot)
(package! org-wc)
(package! wc-mode)
(package! toc-org) ; table of contents generator
(package! ox-zola :recipe (:host github :repo "gicrisf/ox-zola"))
;; note: i have no idea why I'm using a local copy.
;; (package! ox-zola :recipe (:local-repo "/Users/masukomi/workspace/reference/elisp/ox-zola"))

; UTILITIES

; nice integration for claude-code
; usage documented in README
; https://github.com/manzaltu/claude-code-ide.el#usage
(package! claude-code-ide
        :recipe (:host github :repo "manzaltu/claude-code-ide.el"))
; Emulate A Terminal, in a region, in a buffer and in Eshell
; only installed to support claude-code-idea package (above)
; https://codeberg.org/akib/emacs-eat
(package! eat)

; agent-shell
; https://github.com/xenodium/agent-shell
;; (package! shell-maker)
;; (package! acp)
;; (package! agent-shell)

; dtrt-indent: An Emacs minor mode that guesses the indentation offset
; originally used for creating source code files and transparently adjusts the
; corresponding settings in Emacs, making it more convenient to edit foreign
; files.
(package! dtrt-indent)


; envrc uses .envrc files like dot-env uses .env files
; same basic idea, but buffer specific
; instead of global like direnv.el
(package! envrc)
; interactive align
(package! ialign)

; inheritenv allows background processes
; to inheret the env from emacs.
(package! inheritenv)

; folding based on indentation
(package! yafolding)
; tailing files only better
; usage: M-x itail RET /file/to/tail
; customization: M-x customize RET (search for itail)
;; key        binding
;; ---        -------
;; C-c -      itail-remove-last-filter
;; C-c c      itail-clear
;; C-c f      itail-toggle-filter
;; C-c g      itail-add-grep
;; C-c h      itail-highlight
;; C-c r      itail-remove-all-filters
;; C-c s      itail-show-filters
;; C-c u      itail-unhighlight
;; C-c C-k    itail-reload
;; C-c C-c    itail-kill
(package! itail)

; APP Support
(package! ox-hugo) ; hugo file format for org mode
;; (package! ox-slack)
(package! ox-slack
  :recipe (:host github :repo "masukomi/ox-slack" :branch "main"))
(package! ox-bb)
;; (package! flycheck-vale)
;; (package! ox-leanpub)
;; ox-leanpub commit dd21c99705bc3863c43e05c9d24ab33646789711
;; from 2023 has broken support for specifying a directory
;; mine vvv fixes that
 ;; (package! ox-leanpub
 ;;   :recipe (:host gitlab :repo "masukomi/ox-leanpub" :branch "output_dir_bugs"))
(package! ox-leanpub
  :recipe (:local-repo "~/workspace/ox-leanpub"))

; ripgrep (rg)
;; (package! rg)
;; (package! sqlite3)

;; what normal people would use...
;; (package! private-comments-mode)
;; when I'm working on it...
;; (package! private-comments-mode
;;   :recipe (:local-repo "~/workspace/private-comments-mode"
;;            ;; the following is to avoid having to run 'doom sync' every time you
;;            ;; change the package.
;;            :build (:not compile)
;;                        ))

(package! explain-pause-mode
  :recipe (:host github :repo "lastquestion/explain-pause-mode"))


; (package! example
;   :recipe (:host github :repo "masukomi/private-comments-mode"))

;
;; (package! copilot
;;   :recipe (:host github :repo "zerolfx/copilot.el" :files ("*.el" "dist")))

;; TEMPORARY (hopefully) Bullshittery
;; via https://emacs.stackexchange.com/a/75836/30947
;; (package! transient
;;       :pin "c2bdf7e12c530eb85476d3aef317eb2941ab9440"
;;       :recipe (:host github :repo "magit/transient"))

;; (package! with-editor
;;           :pin "bbc60f68ac190f02da8a100b6fb67cf1c27c53ab"
;;           :recipe (:host github :repo "magit/with-editor"))
