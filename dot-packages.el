;; -*- lexical-binding: t; -*-
;; == Set up bundled Emacs packages ==

;; Move between windows using M-Arrows
(require 'windmove)
(windmove-default-keybindings 'meta)
;; This is a fallback for terminals
(global-set-key (kbd "\e <up>") 'windmove-up)
(global-set-key (kbd "\e <down>") 'windmove-down)
(global-set-key (kbd "\e <left>") 'windmove-left)
(global-set-key (kbd "\e <right>") 'windmove-right)

;; Use C-c left and C-c right to undo/redo window configuration changes
(winner-mode 1)

;; When opening another file with the same name, instead of <N> suffix,
;; use directory name
(require 'uniquify)
(setq uniquify-buffer-name-style 'reverse)
(setq uniquify-separator "|")
(setq uniquify-after-kill-buffer t)
(setq uniquify-ignore-buffers-re "^\\*")

;; Support ANSI control sequences in shell
(require 'ansi-color)
;; Since we use "inverse" color scheme (see dot-custom.el), invert the order
;; of grayscale colors which are set via ESC[38;5;⟨n⟩m sequence.
(defun invert-ansi-grayscale (l)
  (let ((color (car l)))
    (if (and (>= color 232) (<= color 255))
        (list (- 487 color)) l)))
(advice-add 'ansi-color--code-as-hex :filter-args 'invert-ansi-grayscale)
;; Use of property faces puts less strain compared to overlays used by default
(setq ansi-color-apply-face-function #'ansi-color-apply-text-property-face)
(add-hook 'shell-mode-hook 'ansi-color-for-comint-mode-on)
(setq comint-prompt-read-only t)

;; Whitespace highlighting
(require 'whitespace)
(setq whitespace-style (quote (face trailing tabs empty)))
(setq whitespace-global-modes '(not shell-mode lisp-interaction-mode))
(global-whitespace-mode 1)

;; == Set up external packages ==

;; (byte-recompile-directory (expand-file-name "~/emacs/site-lisp") 0)
(add-to-list 'load-path (concat emacs-root "site-lisp"))
(add-to-list 'load-path (concat emacs-root "site-lisp/expand-region"))
(add-to-list 'load-path (concat emacs-root "site-lisp/gptel"))
(add-to-list 'load-path (concat emacs-root "site-lisp/haskell-mode"))
(add-to-list 'load-path (concat emacs-root "site-lisp/rust-mode"))
(setq packages-root (concat emacs-root "site-lisp/"))

;; Handle more ANSI escape sequences in shell-mode and compile-with-comint
(require 'comint-9term)

;; Swap contents of the buffers
(require 'buffer-move)
;; C-b and C-f are "canonical" move by character shortcuts, however
;; I only use arrows for that, and I do move buffers around a lot.
(global-set-key (kbd "C-b") 'buf-move-left)
(global-set-key (kbd "C-f") 'buf-move-right)

(require 'term/xterm)
;; Bracketed paste replaces the active region, if it is set (same behavior as yank)
(put 'xterm-paste 'delete-selection t)

;; == OS-specific setup ==
(if (eq system-type 'windows-nt)
    (load-file (concat emacs-root "dot-windows.el")))
(when (not window-system)
  (unless (fboundp 'xterm-set-window-title)
    (defun xterm-set-window-title (&optional terminal)
      "Set the window title of the Xterm TERMINAL. The title is constructed from `frame-title-format'."
      (unless (display-graphic-p terminal)
        (send-string-to-terminal
         (format "\e]2;%s\a" (format-mode-line frame-title-format))
         terminal))))
  (add-hook 'post-command-hook 'xterm-set-window-title))

(defun is-windows-wsl ()
  (string-match-p (regexp-quote "WINDOWS/system32") (getenv "PATH")))

(when window-system
  ;; enable wheelmouse support by default
  (mwheel-install)
  ;; use extended compound-text coding for X clipboard
  (set-selection-coding-system 'compound-text-with-extensions)
  ;; Fixing Cut and Paste under X
  (setq x-select-enable-clipboard t))

(require 'osc52)

(defmacro my-define-osc52-fallback (name osc-func fallback-func)
  "Emit a cut function named NAME that uses OSC-FUNC, falling back to FALLBACK-FUNC."
  `(defun ,name (text &optional replace yank-handler)
     (let ((b64-length (+ (* (length text) 3) 2))
           (max-size (if (boundp 'osc52-max-sequence)
                         osc52-max-sequence
                       100000)))
       (if (<= b64-length max-size)
           (,osc-func text replace yank-handler)
         (,fallback-func text)))))

;; Test command to check whether "direct" OSC52 works:
;; printf "\033]52;c;$(printf testOSC52 | base64)\a"
;; Test command to check whether DCS-wrapped OSC52 works:
;; printf "\033P\033]52;c;$(printf testOSC52DCS | base64)\a\033\\"

;; If emacs runs as a console program in a terminal or under screen
;; clipboard functions need to be set up in order to interact with
;; external clipboards
(unless window-system
  (cond ((or (getenv "DISPLAY") ;; X/Wayland
             (and (getenv "TERM_PROGRAM") (eq system-type 'darwin))
             (is-windows-wsl))
         ;; In this case the host has X running. We assume that emacs is running
         ;; under screen or tmux.
         (defun xsel-cut-function (text &optional push)
           ;; I used to use a temp buffer and `call-process-region` here,
           ;; but for really large selections this could end up with some
           ;; garbage being passed at the end of the text to the clipboard
           ;; program. Writing the selection into the file seems to work
           ;; better.
           (let ((temp-file (make-temp-file "clip")))
             (write-region text nil temp-file nil 0)
             (cond ((eq system-type 'darwin) (call-process "pbcopy" temp-file))
                   ((is-windows-wsl) (call-process "clip.exe" temp-file))
                   (t (call-process "xclip" temp-file 0 nil "-in" "-selection" "clipboard")))))
         (defun xsel-paste-function ()
           ;; Find out what is current selection by xsel. If it is different
           ;; from the top of the kill-ring (car kill-ring), then return
           ;; it. Else, nil is returned, so whatever is in the top of the
           ;; kill-ring will be used.
           (let ((xsel-output
                  (shell-command-to-string (if (eq system-type 'darwin) "pbpaste" "xsel --clipboard --output"))))
             (unless (string= (car kill-ring) xsel-output)
               xsel-output)))
         (my-define-osc52-fallback my-hybrid-cut-tmux osc52-select-text xsel-cut-function)
         (my-define-osc52-fallback my-hybrid-cut-screen osc52-select-text-dcs xsel-cut-function)
         (cond ((getenv "TMUX") (setq interprogram-cut-function #'my-hybrid-cut-tmux))
               ((getenv "STY") (setq interprogram-cut-function #'my-hybrid-cut-screen))
               (t (setq interprogram-cut-function #'xsel-cut-function)))
         (setq interprogram-paste-function #'xsel-paste-function))
        ((getenv "SSH_TTY")
         ;; On the host, X is not running, emacs runs under screen/tmux remotely.
         ;; We assume that on the client side a graphical terminal is used.
         ;; Paste from external clipboard has to be done using the terminal.
         (if (getenv "TMUX")
             (setq interprogram-cut-function #'osc52-select-text)
           (setq interprogram-cut-function #'osc52-select-text-dcs)))
        ))

(require 'eat)
(define-key eat-mode-map (kbd "C-c C-k") nil)
;; Send M-b/M-f for C-<left>/C-<right> so apps move cursor by word.
(define-key eat-semi-char-mode-map (kbd "C-<left>")
            (lambda (n) (interactive "p") (eat-self-input n ?\M-b)))
(define-key eat-semi-char-mode-map (kbd "C-<right>")
            (lambda (n) (interactive "p") (eat-self-input n ?\M-f)))
(add-hook 'eat-mode-hook
          (lambda ()
            (set (make-local-variable 'global-hl-line-mode) nil)))
(defun my-eat-report-black-foreground ()
  "Force Eat to report black foreground (RGB: 0/0/0)."
  (funcall (eat--t-term-input-fn eat--t-term) eat--t-term
           "\e]10;rgb:0000/0000/0000\e\\"))
(defun my-eat-report-white-background ()
  "Force Eat to report white background (RGB: ffff/ffff/ffff)."
  (funcall (eat--t-term-input-fn eat--t-term) eat--t-term
           "\e]11;rgb:ffff/ffff/ffff\e\\"))
(advice-add 'eat--t-report-foreground-color :override #'my-eat-report-black-foreground)
(advice-add 'eat--t-report-background-color :override #'my-eat-report-white-background)
;; Claude Code drops all text attributes, including bold, when it
;; thinks that the terminal has no colors, as is the case for `eat-mono'.
(defun my-eat-exec-force-color (fn &rest args)
  "Call `eat-exec' (FN) with ARGS, with FORCE_COLOR=1 in the environment."
  (let ((process-environment (cons "FORCE_COLOR=1" process-environment)))
    (apply fn args)))
(advice-add 'eat-exec :around #'my-eat-exec-force-color)

;; Expose the active agent session ID in `list-buffers-directory' so
;; `ibuffer' (and `list-buffers') show it in Filename/Process.
;; Works with status lines like "<uuid> / <model> / 12%" (Gemini,
;; Claude Code).  The line's position on screen and any indentation
;; before the UUID do not matter.
(defconst my-eat-agent-status-regexp
  (rx (group (= 8 hex) "-" (= 4 hex) "-" (= 4 hex) "-" (= 4 hex) "-" (= 12 hex))
      ;; Be lenient with the separator: any horizontal whitespace
      ;; (including NBSP), and don't require the trailing "<pct>%",
      ;; since agents may truncate the line in a narrow window.
      (+ blank) "/" (+ blank) (not (any blank "\n")))
  "Regexp matching the agent status line `<uuid> / <model> ...' in Eat.")

(defun my-eat-agent-session-id ()
  "Return the agent session UUID from the visible Eat display, or nil.
If several status lines are visible, the lowest one wins."
  (when (and (derived-mode-p 'eat-mode) eat-terminal)
    (save-restriction
      (widen)
      (save-excursion
        (save-match-data
          (let ((beg (eat-term-display-beginning eat-terminal))
                (end (eat-term-end eat-terminal)))
            (and beg end (< beg end)
                 (progn (goto-char end)
                        (re-search-backward my-eat-agent-status-regexp beg t))
                 (match-string-no-properties 1))))))))

(defun my-eat-update-agent-id ()
  "Update `list-buffers-directory' from the active agent status line.
Keep the previous value when the status line is not on screen at the
moment (agents redraw it in several steps, or hide it temporarily)."
  (when-let* ((id (my-eat-agent-session-id)))
    (unless (equal list-buffers-directory id)
      (setq-local list-buffers-directory id))))

(defun my-eat-clear-agent-id (_process)
  "Clear `list-buffers-directory' when the Eat process exits."
  (setq-local list-buffers-directory nil))

(defun my-eat-refresh-agent-ids (&rest _)
  "Refresh the agent ID of all Eat buffers.
Idle agents do not redraw, so `eat-update-hook' may not have run since
the ID appeared."
  (dolist (buf (buffer-list))
    (with-current-buffer buf
      (when (derived-mode-p 'eat-mode)
        (my-eat-update-agent-id)))))

(add-hook 'eat-update-hook #'my-eat-update-agent-id)
(add-hook 'eat-exit-hook #'my-eat-clear-agent-id)
(advice-add 'ibuffer-update :before #'my-eat-refresh-agent-ids)

;; == Other packages ==

;; Fill-Column-Indicator
(setq-default fill-column 80)
(add-hook 'c-mode-hook 'display-fill-column-indicator-mode)
(add-hook 'c++-mode-hook 'display-fill-column-indicator-mode)
(add-hook 'python-mode-hook 'display-fill-column-indicator-mode)
(add-hook 'java-mode-hook 'display-fill-column-indicator-mode)
(add-hook 'js2-mode-hook 'display-fill-column-indicator-mode)

;; Flyspell for comments
(add-hook 'c-mode-hook 'flyspell-prog-mode)
(add-hook 'c++-mode-hook 'flyspell-prog-mode)
(add-hook 'python-mode-hook 'flyspell-prog-mode)
(add-hook 'java-mode-hook 'flyspell-prog-mode)
(add-hook 'js2-mode-hook 'flyspell-prog-mode)

;; Handle Git commit message editing in a special way
(add-hook 'find-file-hook
          (lambda ()
            (when (and (buffer-file-name)
                       (string-match-p "COMMIT_EDITMSG\\'" (buffer-file-name)))
              (flyspell-mode 1)
              (set-fill-column 72))))

;; Expand region: press Alt-= repeatedly to expand the region
;; starting from inside.
;; I've chosen Alt-= because it used to run 'count-words-region'.
(require 'expand-region)
(global-set-key (kbd "M-=") 'er/expand-region)

;; Langtool, if present
;; Download from https://languagetool.org/download/LanguageTool-stable.zip
(setq langtool-language-tool-jar "~/LanguageTool-6.1/languagetool-commandline.jar")
(setq langtool-default-language "en-US")
(if (and (or (eq system-type 'gnu/linux) (eq system-type 'darwin)) (file-exists-p langtool-language-tool-jar))
    (require 'langtool))

;; GIT and Mercurial support
(require 'vc-git)
(require 'vc-hg)
(global-auto-revert-mode)

;; C++ style
(defun c-style-comment-dwim (&optional arg)
  "Call `comment-dwim' with comments style override to C."
  (interactive "*P")
  (let ((comment-start "/*") (comment-padding "") (comment-end "*/"))
    (call-interactively 'comment-dwim)))

(unless use-google-stuff
    (require 'google-c-style)
    (unless (or (string-match "chrome" use-project) (string-match "v8" use-project) (string-match "android" use-project))
            (add-hook 'c-mode-common-hook 'google-set-c-style))
    (add-hook 'c-mode-common-hook 'google-make-newline-indent)
    ;; Train shell to hide SSO passwords.
    (setq comint-password-prompt-regexp
          (concat
           "\\("
           comint-password-prompt-regexp
           "\\)\\|[Ee]nter \\(same \\)?passphrase"
           "\\|SSO password"
           "\\|Enter password"
           "\\|Please enter the pass-phrase to decrypt these private key(s)"
           "\\|Please enter your unix login (kerberos) password:"
           "\\|Password for"))
    (add-hook 'comint-output-filter-functions 'comint-watch-for-password-prompt))

(add-hook 'c-mode-common-hook
          (lambda ()
            (local-set-key (kbd "M-*") 'c-style-comment-dwim)))

;; gyp
(require 'gyp)

;; Octave
(add-to-list 'auto-mode-alist '("\\.m$" . octave-mode))

;; Haskell
(require 'haskell-mode-autoloads)

;; Rust
(require 'rust-mode)

;; Faust
(require 'faust-mode)
(add-to-list 'auto-mode-alist '("\\.dsp$" . faust-mode))

;; Groovy
(autoload 'groovy-mode "groovy-mode" "Major mode for editing Groovy code." t)
(add-to-list 'auto-mode-alist '("\\.\\(groovy\\|gradle\\)\\'" . groovy-mode))

;; Shell completion
;; Set TERM before native-complete-setup-bash, which overrides "dumb" to "vt50".
(setq comint-terminfo-terminal "dumb-emacs-ansi")
(require 'native-complete)
(with-eval-after-load 'shell
  (native-complete-setup-bash))

;; Markdown
(autoload 'markdown-mode "markdown-mode"
   "Major mode for editing Markdown files" t)
(add-to-list 'auto-mode-alist
             '("\\.\\(?:md\\|markdown\\|mkd\\|mdown\\|mkdn\\|mdwn\\)\\'" . markdown-mode))
(add-hook 'markdown-mode-hook 'visual-line-mode)
(set-variable 'markdown-fontify-code-blocks-natively t)

(autoload 'gfm-mode "markdown-mode"
   "Major mode for editing GitHub Flavored Markdown files" t)
(add-to-list 'auto-mode-alist '("README\\.md\\'" . gfm-mode))
(add-hook 'gfm-mode-hook 'visual-line-mode)

(defconst mdtrap--buffer-format "*%s-transcript*"
  "Format string for `mdtrap' buffer names.")

(defun mdtrap (guid)
  "Return a markdown transcript buffer for GUID.
The GUID is looked up as a Google Antigravity conversation ID or as a
Claude Code session ID, whichever has a transcript on this machine."
  (or (get-buffer (format mdtrap--buffer-format guid))
      (mdtrap--create guid)))

(defun mdtrap--create (guid)
  "Create and populate a markdown transcript buffer for GUID."
  (let* ((candidates
          (cons
           ;; Google Antigravity
           (expand-file-name
            (format "~/.gemini/jetski/brain/%s/.system_generated/logs/transcript_full.jsonl" guid))
           ;; Claude Code: one project directory per working directory.
           (file-expand-wildcards
            (expand-file-name (format "~/.claude/projects/*/%s.jsonl" guid)))))
         (transcript (or (seq-find #'file-exists-p candidates)
                         (user-error "Transcript not found for %s (looked in %s)"
                                     guid (string-join candidates ", "))))
         (script (concat emacs-root "tools/transcript_to_md.py"))
         (buf (get-buffer-create (format mdtrap--buffer-format guid)))
         (ok nil))
    (unwind-protect
        (progn
          (mdtrap--populate buf script transcript)
          (setq ok t)
          buf)
      (unless ok
        (kill-buffer buf)))))

(defun mdtrap--populate (buf script transcript)
  "Populate BUF with markdown rendered by SCRIPT from TRANSCRIPT."
  (with-current-buffer buf
    ;; 1. Enable major mode first (this resets local variables)
    (markdown-mode)
    ;; 2. Set buffer-local variables
    (setq-local mdtrap--script script)
    (setq-local mdtrap--transcript transcript)
    ;; 3. Setup revert function
    (setq-local revert-buffer-function
                (lambda (&rest _)
                  (let ((inhibit-read-only t))
                    (erase-buffer)
                    (call-process mdtrap--script nil t nil mdtrap--transcript))))
    ;; 4. Execute for the first time
    (funcall revert-buffer-function)))

;; Toggle between an Eat agent buffer and its markdown transcript.
;;
;;   Eat buffer  --[ C-c o: my-eat-update-agent-id -> mdtrap ]-->  *<id>-transcript*
;;   Eat buffer <--[ C-c o: my-eat-refresh-agent-ids -> match ]--  *<id>-transcript*
;;
;; Transcript buffers keep `my-eat--session-id' and a child keymap of
;; `markdown-mode-map' so `C-c o' is scoped to them and survives revert.

(defconst my-eat--toggle-key (kbd "C-c o")
  "Key sequence to toggle between Eat and its markdown transcript.")

(defvar-local my-eat--session-id nil
  "Agent session ID associated with this transcript buffer.")

(defvar my-eat--transcript-map nil
  "Child keymap of `markdown-mode-map' for `mdtrap' transcript buffers.")

(defun my-eat--setup-transcript (buf id)
  "Configure transcript buffer BUF for session ID without altering text."
  (unless my-eat--transcript-map
    (require 'markdown-mode)
    (let ((map (make-sparse-keymap)))
      (set-keymap-parent map markdown-mode-map)
      (define-key map my-eat--toggle-key #'my-eat-toggle-transcript)
      (setq my-eat--transcript-map map)))
  (with-current-buffer buf
    (setq-local my-eat--session-id id)
    (use-local-map my-eat--transcript-map)))

(defun my-eat--live-buffer (id)
  "Return the live Eat buffer running session ID, or nil."
  (seq-find (lambda (buf)
              (with-current-buffer buf
                (and (derived-mode-p 'eat-mode)
                     eat-terminal
                     (process-live-p (get-buffer-process buf))
                     (equal list-buffers-directory id))))
            (buffer-list)))

(defun my-eat--show-here (buf)
  "Show BUF in the selected window without splitting or using another."
  (let ((switch-to-buffer-obey-display-actions nil))
    (switch-to-buffer buf nil t)))

(defun my-eat--to-transcript ()
  "Switch the selected window from an Eat buffer to its transcript."
  (my-eat-update-agent-id)
  (let* ((id (or list-buffers-directory
                 (user-error "No agent session ID in this Eat buffer")))
         (buf (mdtrap id)))
    (my-eat--setup-transcript buf id)
    (my-eat--show-here buf)))

(defun my-eat--to-eat ()
  "Switch the selected window from a transcript buffer to its Eat buffer."
  (my-eat-refresh-agent-ids)
  (let ((buf (or (my-eat--live-buffer my-eat--session-id)
                 (user-error "No live Eat buffer for session %s"
                             my-eat--session-id))))
    (my-eat--show-here buf)))

(defun my-eat-toggle-transcript ()
  "Flip the selected window between an Eat session and its transcript."
  (interactive)
  (cond
   ((derived-mode-p 'eat-mode) (my-eat--to-transcript))
   (my-eat--session-id (my-eat--to-eat))
   (t (user-error "Not in an Eat or transcript buffer"))))

(define-key eat-mode-map my-eat--toggle-key #'my-eat-toggle-transcript)

;; String Inflection: switch between various naming styles.
(require 'string-inflection)
(global-set-key (kbd "C-c C-b") 'string-inflection-all-cycle)
;; C-c C-b in C mode is for sending bug reports.
(add-hook 'c++-mode-hook
          (lambda () (local-set-key (kbd "C-c C-b") 'string-inflection-all-cycle)))
(add-hook 'java-mode-hook
          (lambda () (local-set-key (kbd "C-c C-b") 'string-inflection-all-cycle)))

;; Minibuffer completion
(require 'vertico)
(vertico-mode)
(require 'vertico-flat)
(vertico-flat-mode)
(require 'orderless)
(setq completion-styles '(orderless basic)
      completion-category-overrides '((file (styles partial-completion))))
(setq orderless-matching-styles '(orderless-flex))

;; gptel
;; Helper to read API keys from files
(defun my-read-api-key (file)
  (let ((path (expand-file-name file)))
    (when (file-exists-p path)
      (with-temp-buffer
        (insert-file-contents path)
        (string-trim (buffer-string))))))

(require 'gptel-anthropic)
(require 'gptel-gemini)

(when-let ((key (my-read-api-key "~/gemini.key")))
  (setq my-gemini-backend 
        (gptel-make-gemini "Gemini"
          :key key
          :stream t
          :models '(gemini-pro-latest gemini-flash-latest)))
  (setq-default gptel-backend my-gemini-backend
                gptel-model 'gemini-pro-latest))

(when-let ((key (my-read-api-key "~/claude.key")))
  (setq my-claude-backend 
        (gptel-make-anthropic "Claude"
          :key key
          :stream t
          :models '(claude-fable-5 claude-opus-5 claude-sonnet-5))))

(require 'gptel-context)
(require 'gptel-transient)
(defvar gptel-prefix-map
  (define-keymap
    ;; Caveat! With 'cua-mode', when adding a selection to context,
    ;; double-tap 'C-x' to avoid invoking "cut" function.
    "a" #'gptel-add
    "g" #'gptel
    "m" #'gptel-menu
    "r" #'gptel-context-remove-all)
  "Map for gptel commands.")
(keymap-set global-map "C-x g" gptel-prefix-map)

;; NOTE: If at some point you decide you need `xterm-color`,
;; here is how to set it up:
;;
;; (require 'xterm-color)
;; (setq compilation-environment '("TERM=xterm-16color"))
;;
;; ;; This is to avoid problems with `ag`
;; (defun my-advice-compilation-filter (f proc string)
;;   (funcall f proc (if (string-prefix-p "*compilation" (buffer-name (process-buffer proc)))
;;                       (xterm-color-filter string) string)))
;; (advice-add 'compilation-filter :around #'my-advice-compilation-filter)
;;
;; ;; This is to get proper basic colors in "non-window" mode
;; (custom-set-variables
;;  '(xterm-color-use-bold-for-bright t)
;;  '(xterm-color-names ["#000000" "#cd0000" "#00cd00" "#cdcd00" "#0000ee" "#cd00cd" "#00cdcd" "#e5e5e5"])
;;  '(xterm-color-names-bright ["#7f7f7f" "#ff0000" "#00ff00" "#ffff00" "#5c5cff" "#ff00ff" "#00ffff" "#ffffff"]))
