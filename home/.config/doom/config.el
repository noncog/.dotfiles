;;; $DOOMDIR/config.el -*- lexical-binding: t; -*-

;;; Initial Setup

;; Set user variables.
(when (string= user-login-name "noncog")
  (setq user-full-name "noncog"
        user-mail-address "noncog@github.com"))

;; Extend user variables.
(defconst user-home-directory (getenv "HOME")
  "Filepath of the user's home directory.")

(defconst user-system-name (string-remove-suffix ".local" (system-name))
  "Name of the user's system.")

;; Setup per-system settings using a basic wrapper around alist.
(defvar system-settings-list nil
  "An associative list holding per-system settings for variables.")

(defun system-settings-get (setting)
  "Return the first value found for `SETTING' in `system-settings-list'."
  (alist-get setting system-settings-list))

;; Update load-path to include subdirectories of the Doom config directory.
(add-to-list 'load-path (expand-file-name "lisp" doom-user-dir))

;; Initialize macOS setup.
(when (featurep :system 'macos)
  ;; Unify macOS keybinds (based on current OS keybind settings) with
  ;; standard Linux layout. Keep your Linux muscle memory on a Mac.
  (setq mac-command-modifier 'control ; Maps Command -> Control
        ns-command-modifier 'control
        mac-control-modifier 'meta    ; Maps Control -> Alt (Meta)
        ns-control-modifier 'meta
        mac-option-modifier 'super   ; Maps Option -> Super
        ns-option-modifier 'super)
  ;; Update the default Bash shell to a newer one from Homebrew.
  ;; NOTE: This value is currently hard-coded. Instead, could search for
  ;;       HOMEBREW_PREFIX variable and use the expanded path if it exists.
  (when (file-exists-p "/opt/homebrew/bin/bash")
    (setq shell-file-name "/opt/homebrew/bin/bash"))
  ;; Setup the frame for rounded corners with no title, if available.
  (when (>= emacs-major-version 29)
    (add-to-list 'default-frame-alist '(undecorated-round . t)))
  ;; Reuse existing GUI frames for `emacsclient -r' (org-protocol links
  ;; from emacs-plus' Emacs Client.app). emacsclient asks for display "ns",
  ;; but GUI frames report the hostname, so server.el would create a new
  ;; frame per-reqeust.
  (after! server
    (define-advice server--on-display-p (:around (fn frame display) ns-any)
      (or (funcall fn frame display)
          (and (equal display "ns") (eq (framep frame) 'ns))))))

;;; Interface

;; Display

(use-package doom-ui
  :defer t
  :init
  ;; (setq doom-theme 'modus-vivendi-deuteranopia)
  ;; (setq doom-theme 'leuven)
  (setq doom-theme 'doom-one)
  (setq doom-font (font-spec :family "JetBrains Mono" :size 11.0)
        doom-big-font (font-spec :family "JetBrains Mono" :size 14.0)))

;; Dashboard

;; Always start from "$HOME" at the dashboard.
(setq +doom-dashboard-pwd-policy user-home-directory)

;; Line Numbers

(use-package display-line-numbers
  :defer t
  :config
  (setq display-line-numbers-type 'visual     ; Performance:
        display-line-numbers-width 3          ; Set minimum to start with.
        display-line-numbers-grow-only nil    ; Avoid pre-command-hook for width change.
        display-line-numbers-width-start nil) ; Avoid initial buffer scan for minimum width.
  (add-hook 'org-mode-hook #'doom-disable-line-numbers-h))

;; Cursor

(global-subword-mode 1)           ; Enable iterating through camelcase words.
(setq-default x-stretch-cursor t) ; Show cursor (point) as wide as glyph under it.

;; Help

(use-package! helpful
  :defer t
  :config
  ;; Increase max window count for greater help buffer traversal.
  ;; Helpful deletes buffers after this count so you can't move
  ;; back through them with something like winner undo.
  (setq helpful-max-buffers 10)

  ;; Doom centers the page when you visit a source file.
  ;; The information is often hidden behind the helpful window, so
  ;; I remove the old advice and update it to display at the top of the screen.
  (advice-remove 'helpful--navigate #'+popup--helpful-open-in-origin-window-a)

  (defadvice! my/+popup--helpful-open-in-origin-window-a (button)
    "Open links in non-popup, originating window rather than helpful's window."
    :override #'helpful--navigate
    (let ((path (substring-no-properties (button-get button 'path)))
          enable-local-variables
          origin)
      (save-popups!
       (find-file path)
       (when-let (pos (get-text-property button 'position
                                         (marker-buffer button)))
         (goto-char pos))
       (setq origin (selected-window))
       (recenter 0)) ; NOTE: Added argument 0 to cause recenter to top of screen.
      (select-window origin))))

;; Global Keybinds

;; Remap defaults: Move 'toggle' binds from 'help' menu to 'toggle' menu.
;; Disable frame fullscreen keybinds. Breaks on different window managers.
;; TODO: Verify 'super' is bound to 's' and not 'S', may be different across operating systems.
(map! "C-s-f" nil
      :leader
      "h T" nil
      "t T" #'doom/toggle-profiler
      "h t" nil
      "t t" #'load-theme
      "t F" nil
      "t o" #'doom/set-frame-opacity)

;; Evil Keybinds

(use-package evil-vars
  :defer t
  :config
  (setq evil-want-fine-undo t          ; Enable granular undo for evil operations.
        evil-split-window-below t      ; Emulate i3 horizontal window splits.
        evil-vsplit-window-right t     ; Emulate i3 vertical window splits.
        evil-kill-on-visual-paste nil) ; Prevent paste from adding to kill ring. Allows multiple pastes.
  (setq-default evil-scroll-count 10)) ; Reduce scroll count instead of scroll by pages.

(use-package evil-collection
  :defer t
  :config
  (setq evil-collection-calendar-want-org-bindings t))

;; Window Manager Keybinds

;; Unify internal/external window management.
;; Allows use of same keybinds across window managers and Emacs windows.

;; To change window-manager per system use something like this for each variable:
;; (setq wm-command (system-settings-get 'wm-command))
(use-package windman
  :config
  (setq windman-command "i3-msg "
        windman-focus-command "focus"
        windman-move-command "move"
        windman-direction-left "left"
        windman-direction-right "right"
        windman-direction-up "up"
        windman-direction-down "down")
  ;; Window manager keybinds using super within Emacs:
  (map! "C-s-h" #'windman-resize-win-left
        "C-s-j" #'windman-resize-win-down
        "C-s-k" #'windman-resize-win-up
        "C-s-l" #'windman-resize-win-right
        :map global-map
        "s-h" #'windman-focus-win-left
        "s-j" #'windman-focus-win-down
        "s-k" #'windman-focus-win-up
        "s-l" #'windman-focus-win-right
        "s-H" #'windman-move-win-left
        "s-J" #'windman-move-win-down
        "s-K" #'windman-move-win-up
        "s-L" #'windman-move-win-right
        "s-=" #'balance-windows
        "s-v" #'evil-window-vsplit
        "s-s" #'evil-window-split
        "s-Q" #'evil-quit
        ;; Doom leader-ket window management binds to outside of Emacs.
        :leader "w h" #'windman-focus-win-left
        "w j" #'windman-focus-win-down
        "w k" #'windman-focus-win-up
        "w l" #'windman-focus-win-right
        "w H" #'windman-move-win-left
        "w J" #'windman-move-win-down
        "w K" #'windman-move-win-up
        "w L" #'windman-move-win-right))

(use-package vertico
  :defer t
  :config
  ;; Add Vim scroll binds to minibuffer.
  (map! :map vertico-map "C-u" #'scroll-down-command
        :map vertico-map "C-d" #'scroll-up-command))

(use-package dired
  :defer t
  :config
  ;; TODO: Investigate how dired handles overwrites.
  ;;       - Where are the backups/
  ;;       - Can we prompt instead?
  (setq dired-backup-overwrite t
        ;; TODO: Investigate if dired-backup-overwrite is loaded in time from dired-aux.
        ;; Move files to trash instead of deleting.
        ;; Dired wronged me with careless keybind use.
        ;; TODO: Perhaps try trashed, for integration into evil and gui.
        ;; See: magit-delete-by-moving-to-trash, evil-collection-trashed-setup
        delete-by-moving-to-trash t
        remote-file-name-inhibit-delete-by-moving-to-trash nil))

(use-package autorevert
  :defer t
  :config
  ;; Enable auto-revert in all buffers to show file changes on disk.
  (setq global-auto-revert-non-file-buffers t
        auto-revert-verbose t)
  (global-auto-revert-mode 1))

;;; Lookup

;; Add or remove lookup providers I don't agree with or won't use.
;; NOTE: Overwrites any conditional providers added from modules.
(setq +lookup-provider-url-alist
      '(("Doom issues"       "https://github.com/orgs/doomemacs/projects/2/views/30?filterQuery=%s")
        ;;("Doom discourse"    "https://discourse.doomemacs.org/search?q=%s")
        ;;("Google"            +lookup--online-backend-google "https://google.com/search?q=%s")
        ;;("Google images"     "https://www.google.com/images?q=%s")
        ;;("Google maps"       "https://maps.google.com/maps?q=%s")
        ("Kagi"              "https://kagi.com/search?q=%s")
        ("Project Gutenberg" "http://www.gutenberg.org/ebooks/search/?query=%s")
        ("Debian Package" "https://packages.debian.org/search?keywords=%s")
        ("DuckDuckGo"        +lookup--online-backend-duckduckgo "https://duckduckgo.com/?q=%s")
        ("DevDocs.io"        "https://devdocs.io/#q=%s")
        ("StackOverflow"     "https://stackoverflow.com/search?q=%s")
        ("StackExchange"     "https://stackexchange.com/search?q=%s")
        ("Github"            "https://github.com/search?ref=simplesearch&q=%s")
        ("Youtube"           "https://youtube.com/results?aq=f&oq=&search_query=%s")
        ("Wolfram alpha"     "https://wolframalpha.com/input/?i=%s")
        ("Wikipedia"         "https://wikipedia.org/search-redirect.php?language=en&go=Go&search=%s")
        ("MDN"               "https://developer.mozilla.org/en-US/search?q=%s")
        ("Internet archive"  "https://web.archive.org/web/*/%s")
        ("Sourcegraph"       "https://sourcegraph.com/search?q=context:global+%s&patternType=literal")
        ;; FIXME: %3 breaks string expansion for this url/provider.
        ;; ("Arch Wiki" "https://wiki.archlinux.org/index.php?search=%s&title=Special%3ASearch&wprov=acrw1")
        ("AUR" "https://aur.archlinux.org/packages?O=0&K=%s")))

;;; Project Management

(use-package magit
  :defer t
  :config
  (setq magit-repository-directories
        '(("~/.dotfiles" . 0)
          ("~/development" . 1)            ; My projects.
          ("~/development/projects" . 1))) ; Other's code.
  ;; Load my custom commit linter.
  (require 'magit-lint))

(use-package projectile
  :defer t
  :config
  (setq projectile-auto-discover nil
        projectile-track-known-projects-automatically nil
        projectile-project-search-path
        '(("~/.dotfiles" . 0)
          ("~/development" . 1)             ; My projects.
          ("~/development/projects" . 1)))) ; Other's code.

(use-package ghostel
  :defer t
  :init
  ;; Update Bash version on macOS if available.
  (when (and (featurep :system 'macos)
             (file-exists-p "/opt/homebrew/bin/bash"))
    (setq ghostel-shell "/opt/homebrew/bin/bash")))

(use-package evil-ghostel
  :defer t
  :config
  ;; Keybinds
  ;; - Fix M-backspace keybind on macOS. Doom binds [M-backspace] to
  ;;   `backward-kill-word' in the global insert state map, which shadows
  ;;   ghostel's own binding. Evil minor-mode state maps take precedence.
  (defun +ghostel/send-meta-backspace ()
    "Send M-DEL to the terminal (readline `backward-kill-word')."
    (interactive)
    (if (evil-ghostel--terminal-live-p)
        (ghostel-send-key "backspace" "meta")
      (call-interactively #'backward-kill-word)))
  (evil-define-key* 'insert evil-ghostel-mode-map
    [M-backspace] #'+ghostel/send-meta-backspace))

(use-package sh-script
  :defer t
  ;; :init (set-file-template! "\\.sh" :trigger "__sh" :mode 'sh-mode)
  :config
  (set-formatter! 'shfmt
    '("shfmt" "-filename" filepath "-ci" "-bn" "-sr" "-ln"
      (pcase sh-shell (`bash "bash") (`mksh "mksh") (_ "posix"))
      (when apheleia-formatters-respect-indent-level
        (list "-i"
              (number-to-string
               (cond
                (indent-tabs-mode 0)
                ((boundp 'sh-basic-offset)
                 sh-basic-offset)
                (t 4))))))
    :modes '(sh-mode)))

;;; Load "modules".

(load "+notes.el")
(load "+ai.el")

