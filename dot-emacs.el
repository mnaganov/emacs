;; -*- lexical-binding: t; -*-
;; == My stuff ==

;; Set up the keyboard so the delete key on both the regular keyboard
;; and the keypad delete the character under the cursor and to the right
;; under X, instead of the default, backspace behavior.
(global-set-key [delete] 'delete-char)
(global-set-key [kp-delete] 'delete-char)

(global-set-key (kbd "C-c d") 'delete-trailing-whitespace)

;; I love to use diff mode and use it more often than macros,
;; but it's a disaster when it's applied to a wrong buffer.
(defun my-switch-fundamental-to-diff-mode ()
  (interactive
   (if (eq major-mode 'fundamental-mode)
       (diff-mode))))
(global-set-key [f3] 'my-switch-fundamental-to-diff-mode)

;; Reminder:
;; C-x 8 _ m inserts em dash,
;; C-x 8 _ n inserts en dash
;; C-x 8 SPC inserts nbsp
;; To see other shortcuts, type C-x 8 C-h

;; Turn off bell
(setq ring-bell-function 'ignore)

;; Always end a file with a newline
(setq require-final-newline t)

;; Stop at the end of the file, not just add lines
(setq next-line-add-newlines nil)

;; Paren match highlighting
(show-paren-mode t)

;; Enable CUA key bindings: C-z/x/c/v
(cua-mode t)
(global-set-key [f9] 'cua-set-rectangle-mark)

;; Disable splash screen
(setq inhibit-splash-screen t)

;; Disable toolbar, menubar, and tooltips
(if (fboundp 'tool-bar-mode) (tool-bar-mode -1))
(if (fboundp 'menu-bar-mode) (menu-bar-mode -1))
(if (fboundp 'tooltip-mode) (tooltip-mode -1))

;; Disable default "kill emacs" binding. Usually I press it incidentally.
(global-unset-key "\C-x\C-c")
;; Disable C-PgUp and C-PgDn -- used for tab switching in Chrome.
(global-unset-key [C-next])
(global-unset-key [C-prior])

;; Don't use TAB for indenting
(setq-default indent-tabs-mode nil)

;; Highlight current line
(global-hl-line-mode 1)
;; But turn it off for compile and comint buffers since it can be slow
;; for very long lines. Also turn off undo.
(defun my-turn-off-slow-funcs ()
  (set (make-local-variable 'global-hl-line-mode) nil)
  (buffer-disable-undo))
(defun my-compile-mode-tweaks ()
  ;; Allow moving between compile command and its output by words
  (setq-local inhibit-field-text-motion t)
  ;; Do now show column to avoid status line thrashing during compilation
  (setq-local column-number-mode nil))
(require 'compile)
(add-hook 'compilation-mode-hook 'my-turn-off-slow-funcs)
(add-hook 'compilation-mode-hook 'my-compile-mode-tweaks)
(require 'comint)
(add-hook 'comint-mode-hook 'my-turn-off-slow-funcs)
;; Keep undo in shell-mode: needed for editing input. `shell' enters
;; plain comint-mode first, so the hook above has already disabled it.
(add-hook 'shell-mode-hook 'buffer-enable-undo)
(add-hook 'comint-mode-hook
          (lambda ()
            ;; For "compile with comint" only
            (when (eq major-mode 'comint-mode)
              (my-compile-mode-tweaks))))

;; Instead of 'yes or no' use 'y or n'
(fset 'yes-or-no-p 'y-or-n-p)

;; Show column number in mode line
(column-number-mode 1)

;; Disable bidirectional editing to speed up lines handling
(setq-default bidi-paragraph-direction 'left-to-right)
(setq bidi-inhibit-bpa t)

;; Use standard `kill-line` even with line wrapping
(define-key visual-line-mode-map [remap kill-line] nil)

;; Max out buffering of process outputs to reduce flickering
;; Should not exceed /proc/sys/fs/pipe-max-size
(setq read-process-output-max (* 1024 1024))

;; Increase GC trigger threshold to 100MB
(setq gc-cons-threshold (* 100 1024 1024))

;; Enable recursive minibuffer
(setq enable-recursive-minibuffers t)
(minibuffer-depth-indicate-mode 1)

;; Don't unsplit windows on ESC ESC ESC
(defadvice keyboard-escape-quit (around my-keyboard-escape-quit activate)
  (let (orig-one-window-p)
    (fset 'orig-one-window-p (symbol-function 'one-window-p))
    (fset 'one-window-p (lambda (&optional nomini all-frames) t))
    (unwind-protect
        ad-do-it
      (fset 'one-window-p (symbol-function 'orig-one-window-p)))))

;; Rebind buffers list to Ibuffer
(global-set-key (kbd "C-x C-b") 'ibuffer)

;; Mute sound
(setq bell-volume 0)
(setq sound-alist nil)

;; Make completion ignore case by default
(setq completion-ignore-case t
      read-buffer-completion-ignore-case t
      read-file-name-completion-ignore-case t)

;; Frame title: <compact host name>:<one-of full-file-path dired-directory buffer-name>
(setq system-name-for-frame-title (when (string-match (concat (user-login-name) "[.-]?") (system-name))
                                    (replace-match "" nil nil (system-name))))
;; (symbol then else) shows <then> when <symbol> isn't empty, otherwise <else>
(setq frame-title-format (list
                          "" system-name-for-frame-title ":"
                          '(buffer-file-name "%f" (dired-directory dired-directory "%b"))))

;; Exit search normally, save the `search-string' on kill-ring.
(defun my-isearch-kill-and-exit ()
  (interactive)
  (isearch-done)
  (isearch-clean-overlays)
  (kill-new isearch-string))
(define-key isearch-mode-map (kbd "M-w") 'my-isearch-kill-and-exit)
;; Avoid using C-w in isearch for SSH-in-a-tab compatibility. Use C-d.
(define-key isearch-mode-map (kbd "C-d") 'isearch-yank-word-or-char)

;; Copy full file path of the buffer to clipboard on C-c f
(defun kill-buffer-file-name ()
  (interactive)
  (kill-new (buffer-file-name)))
(global-set-key (kbd "C-c f") 'kill-buffer-file-name)

;; Copy just file name of the buffer to clipboard on C-C n
(defun kill-buffer-file-name-nondirectory ()
  (interactive)
  (kill-new (file-name-nondirectory (buffer-file-name))))
(global-set-key (kbd "C-c n") 'kill-buffer-file-name-nondirectory)

;; Copy the buffer name to clipboard on C-C b
(defun kill-buffer-name ()
  (interactive)
  (kill-new (buffer-name)))
(global-set-key (kbd "C-c b") 'kill-buffer-name)

;; Quit without annoying confirmation
(defadvice save-buffers-kill-emacs (around no-query-kill-emacs activate)
  "Prevent annoying \"Active processes exist\" query when you quit Emacs."
  (cl-flet ((process-list ())) ad-do-it))

;; Change the threshold for "large" files warning.
(setq large-file-warning-threshold 100000000)

(defun generate-temp-dir-name (name)
  "Generate a name for a temporary dir"
  (if (eq system-type 'windows-nt)
      (concat (getenv "TEMP") "\\" name "\\")
      (if (eq system-type 'darwin)
          (concat "/Users/" (user-login-name) "/." name "/")
          (concat "/tmp/" name "/" (user-login-name) "/"))))

(defun generate-persistent-dir-name (name)
  "Generate a name for a persistent storage dir"
  (if (eq system-type 'windows-nt)
      (concat (getenv "TEMP") "\\" name "\\") ;; FIXME
      (if (eq system-type 'darwin)
          (concat "/Users/" (user-login-name) "/." name "/")
          (concat (getenv "HOME") "/." name "/" system-name "/"))))

(defun calculate-left-window-width (center-width)
  "Calculate the width of the left window, based on the width of the center window."
  ;; The left and right windows are 5/9 and 4/9.
  (/ (* (- (frame-text-width) center-width) 5) 9))

(unless (or (display-graphic-p) (< (frame-text-width) 160))
  (if (< (frame-text-width) 235)
      (split-window-vertically)
    (let ((center-width 104)
          (left-width (calculate-left-window-width 104)))
      (if (> left-width 120)
          ;; Must be plenty of space, make the center window wider
          (progn
            (setq center-width 120)
            (setq left-width (calculate-left-window-width center-width))))
      ;; Create 3 vertical windows. The center window is `center-width' chars,
      ;; the left and right windows are 5/9 and 4/9. The right one
      ;; is in addition split horizontally in half.
      (split-window-horizontally left-width)
      (other-window 1)
      (split-window-horizontally center-width)
      ;; Prevent the center window from being auto splitted on occasion
      (setq split-height-threshold (* (frame-text-height) 2))
      (setq split-width-threshold nil)
      (save-selected-window
       (other-window 1)
       (split-window-vertically)))))

;; Put autosave files (ie #foo#) in one place, *not* scattered all over the
;; file system! (The make-autosave-file-name function is invoked to determine
;; the filename of an autosave file.)
(defvar autosave-dir nil)
(setq autosave-dir (generate-temp-dir-name "emacs_autosaves"))
(defun make-autosave-dir ()
  (make-directory autosave-dir t))
(make-autosave-dir)
(run-with-timer (* 60 60 24) (* 60 60 24) 'make-autosave-dir)

(defun auto-save-file-name-p (filename)
  (string-match "^#.*#$" (file-name-nondirectory filename)))

(defun make-auto-save-file-name ()
  (concat autosave-dir
   (if buffer-file-name
      (concat "#" (file-name-nondirectory buffer-file-name) "#")
    (expand-file-name
     (concat "#%" (buffer-name) "#")))))

;; Put backup files (ie foo~) in one place too. (The backup-directory-alist
;; list contains regexp=>directory mappings; filenames matching a regexp are
;; backed up in the corresponding directory. Emacs will mkdir it if necessary.)
(defvar backup-dir (generate-temp-dir-name "emacs_backups"))
(setq backup-directory-alist (list (cons "." backup-dir)))

;; Always open .h files in c++-mode.
(add-to-list 'auto-mode-alist '("\\.h$" . c++-mode))

;; Track current dir in shell via procfs on Linux
(defun shell-procfs-dirtrack (str)
  (prog1 str
         (when (string-match comint-prompt-regexp str)
               (let ((directory (file-symlink-p
                                 (format "/proc/%s/cwd"
                                         (process-id
                                          (get-buffer-process
                                           (current-buffer)))))))
                 (when (file-directory-p directory)
                       (cd directory))))))

(define-minor-mode shell-procfs-dirtrack-mode
  "Track shell directory by inspecting procfs."
  nil nil nil
  (cond (shell-procfs-dirtrack-mode
         (when (bound-and-true-p shell-dirtrack-mode)
               (shell-dirtrack-mode 0))
         (when (bound-and-true-p dirtrack-mode)
               (dirtrack-mode 0))
         (add-hook 'comint-preoutput-filter-functions
                   'shell-procfs-dirtrack nil t))
        (t
         (remove-hook 'comint-preoutput-filter-functions
                      'shell-procfs-dirtrack t))))

(if (eq system-type 'gnu/linux)
   (add-hook 'shell-mode-hook 'shell-procfs-dirtrack-mode))

;; Make `ffap` always open the file in a different window
(setq ffap-file-finder #'find-file-other-window)
;; Make `ffap` to navigate to the line if it is specified
(defun my-ffap-jump-to-line (orig-fun &rest args)
  "Advice to jump to the line number if the filename at point has :LINENUM or #LLINENUM."
  (let* (;; Grab url or filename to safely capture the full file:///... string
         (string-at-point (or (thing-at-point 'url)
                              (thing-at-point 'filename)
                              (thing-at-point 'symbol)
                              ""))
         ;; Match either ":123" at the end of the string, or "#L123" anywhere
         (line-number (when (string-match "\\(?::\\([0-9]+\\)\\'\\|#L\\([0-9]+\\)\\)" string-at-point)
                        (string-to-number (or (match-string 1 string-at-point)
                                              (match-string 2 string-at-point))))))
    ;; Call the original ffap function
    (apply orig-fun args)
    ;; If we found a line number, jump to it
    (when line-number
      ;; forward-line is preferred over goto-line in Lisp scripts
      (goto-char (point-min))
      (forward-line (1- line-number)))))
(advice-add 'find-file-at-point :around #'my-ffap-jump-to-line)

;; Engage diff-mode automatically for output from Git commands
(defun auto-enable-diff-mode-in-shell-output (&rest _)
  "Enable `diff-mode` in `*Shell Command Output*` if a diff is detected."
  (when-let ((buf (get-buffer "*Shell Command Output*")))
    (with-current-buffer buf
      (save-excursion
        (goto-char (point-min))
        ;; Search the first 1000 characters for common diff headers
        (when (re-search-forward "^\\(?:diff --git\\|---\\|Index:\\) " 1000 t)
          (diff-mode))))))
(advice-add 'shell-command :after #'auto-enable-diff-mode-in-shell-output)

;; Remember the command and the directory for shell command output
;; so that the command can be re-run (similar to compile buffer).

(defvar-local my-shell-command-string nil)
(defvar-local my-shell-command-dir nil)

(defun my-shell-command-revert-fn (&rest _)
  (when (and my-shell-command-string my-shell-command-dir)
    (let ((default-directory my-shell-command-dir))
      (shell-command my-shell-command-string (current-buffer)))))

(defun my-shell-command-remember (command &optional output-buffer &rest _)
  (let ((buf-name (cond ((bufferp output-buffer) (buffer-name output-buffer))
                        ((stringp output-buffer) output-buffer)
                        (t "*Shell Command Output*"))))
    (when-let ((buf (get-buffer buf-name)))
      (with-current-buffer buf
        (setq my-shell-command-string command)
        (setq my-shell-command-dir default-directory)
        ;; Bind 'g' to revert/refresh the buffer
        (local-set-key (kbd "g") #'revert-buffer)))))

(advice-add 'shell-command :after #'my-shell-command-remember)

;; == Set up packages ==

(load-file (concat emacs-root "dot-packages.el"))


;; == Set up customizations ==

(setq custom-file (concat emacs-root "dot-custom.el"))
(load custom-file)


;; == Start up commands ==
(save-selected-window
  (shell))
(server-start)


;; == Project stuff ==

(if (not (eq use-project nil))
    (load-file (concat emacs-root "project-" use-project ".el")))

;; == Google stuff ==

(if use-google-stuff
    (load-file (concat emacs-root "dot-google.el")))
