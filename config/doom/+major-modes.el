;;; +major-modes.el -*- lexical-binding: t; -*-

(require 'cl-lib)
(require 'seq)
(require 'general)

(eval-when-compile
  (require 'doom-lib)
  (require 'doom))

(eval-and-compile
  (add-load-path! "./lisp"))

(eval-when-compile
  ;; (require 'doom-packages)
  (require 'akn-doom-use-package)
  ;; (require 'doom-modules)
  (require 'subr-x))

(eval-and-compile
  (setopt use-package-always-defer t))

(require 'akn)

;;; disable lsp-by-default
(defun akn/auto-lsp-p (&rest _)
  "`eglot' or `lsp-mode' are only enabled automatically if this returns non-nil."
  (not (or (bound-and-true-p so-long-minor-mode)
           (derived-mode-p 'nxml-mode
                           'json-mode
                           'sh-mode))))
(advice-add #'lsp! :before-while #'akn/auto-lsp-p)

;;; web, JavaScript, TypeScript, HTML, CSS, etc.

;; I want it to check for node_modules folders anywhere above default-directory,
;; not just anywhere above the current project folder.
(akn/advise-letf! +javascript-add-npm-path-h (akn/a)
  (#'doom-project-root #'ignore))

;;; astro js
;; https://edmundmiller.dev/posts/emacs-astro/
(use-package! astro-ts-mode
  :init
  (add-to-list 'auto-mode-alist '("\\.astro\\'" . astro-ts-mode))
  (add-hook! 'astro-ts-mode-hook :append #'lsp!))

(set-formatter! 'prettier-astro
  '("npx" "prettier" "--parser=astro")
  ;; (apheleia-formatters-indent "--use-tabs" "--tab-width" 'astro-ts-mode-indent-offset))
  :modes '(astro-ts-mode))

(after! lsp-tailwindcss
  (add-to-list 'lsp-tailwindcss-major-modes 'astro-ts-mode))

;;; compilation-mode
(after! compile
  (add-to-list 'compilation-error-regexp-alist-alist
               `(ruff ,(rx bol (+ upper) (+ digit) " " (+ nonl)
                           "\n"
                           (* space) "-->" (* space)
                           (group
                            (group (+ (not ":")))
                            (or
                             (: ":" (group (+ digit))
                                ":" (group (+ digit)))
                             (: ":cell " (* any))))
                           eol)
                 2 ;FILE
                 3 ;LINE
                 4 ;COLUMN
                 1 ;TYPE
                 ;; 1 ;HYPERLINK
                 . nil))
  (add-to-list 'compilation-error-regexp-alist
               'ruff)

  (map! :map (compilation-mode-map compilation-minor-mode-map)
        [remap flycheck-next-error] #'compilation-next-error))

;;; conf-mode
;; https://docs.netlify.com/manage/routing/redirects/overview/
(add-to-list 'auto-mode-alist '("/_redirects\\'" . conf-space-mode))
;; systemd files
(add-to-list 'auto-mode-alist '("\\.service\\'" . conf-unix-mode) 'append)
(add-to-list 'auto-mode-alist '("\\.timer\\'" . conf-unix-mode) 'append)

;;; csv

(setq-hook! 'csv-mode-hook
  buffer-read-only t)

(add-hook 'csv-mode-hook #'csv-align-mode)

;; raise so-long thresholds for CSVs
(when (and (version<= "29" emacs-version)
           (featurep 'native-compile)
           (native-comp-available-p))
  ;; line length
  (akn/advise-letf! doom-so-long-p (akn/csv-a)
    (so-long-threshold (if (string-match-p (rx (or ".csv" ".tsv" ".psv") eos)
                                           (or buffer-file-name ""))
                           (max so-long-threshold 100000)
                         so-long-threshold)))
  ;; num lines
  (akn/pushnew doom-file-lines-threshold-alist
    (cons (rx (or ".csv" ".tsv" ".psv") eos) 100000)))
;; don't word wrap
(akn/pushnew +word-wrap-disabled-modes #'csv-mode) ; not sure why this line isn't enough
(add-hook! 'csv-mode-local-vars-hook :append
  (+word-wrap-mode -1))

;;; dired/dirvish
(map! (:after (:or dired dirvish)
       :map (dired-mode-map wdired-mode-map dirvish-mode-map)
       "s->"                #'dired-omit-mode
       :nviemg "s-<return>" #'dired-find-file-other-window
       :gmn "<mouse-2>"     #'dired-mouse-find-file
       :gmn "s-<mouse-2>"   #'dired-mouse-find-file-other-window
       [remap +multiple-cursors/click-add-cursor] #'ignore
       [remap drag-stuff-up]         #'ar/dired-drag-item-up
       [remap drag-stuff-down]       #'ar/dired-drag-item-down
       [remap +fold/drag-stuff-up]   #'ar/dired-drag-item-up
       [remap +fold/drag-stuff-down] #'ar/dired-drag-item-down
       :gmn "t" nil
       :gmn "t t" #'dired-toggle-marks
       :gmn "t m" #'dired-toggle-marks
       :gmn "t h" #'dired-omit-mode
       :gmn "t r" #'dired-toggle-read-only)
      (:after dirvish
       :map dirvish-mode-map
       "M-l"            #'dirvish-ls-switches-menu
       :gmn "<tab>"     #'dirvish-subtree-toggle
       :gmn "TAB"       #'dirvish-subtree-toggle
       :gmn "<backtab>" #'dirvish-subtree-clear
       :gmn "S-<tab>"   #'dirvish-subtree-clear
       :gmn "S-TAB"     #'dirvish-subtree-clear
       :gmn "h"         #'akn/dirvish-close-subtree-or-up-directory
       :gmn "<left>"    #'akn/dirvish-close-subtree-or-up-directory
       :gmn "l"         (akn/cmds! (akn/dirvish-layout-p) #'dired-find-file #'akn/dirvish-toggle-subtree-or-open-file)
       :gmn "<right>"   (akn/cmds! (akn/dirvish-layout-p) #'dired-find-file #'akn/dirvish-toggle-subtree-or-open-file)
       :gmn "RET"       (akn/cmds! (akn/dirvish-side-p) #'akn/dirvish-toggle-subtree-or-open-file #'dired-find-file)
       :gmn "t f"       #'dirvish-side-follow-mode
       :gmn "t e"       #'dirvish-emerge-mode
       :gmn "t l"       #'dirvish-layout-toggle
       :gmn "t L"       #'dirvish-layout-switch
       :gmn "<"         (cmds! (akn/dirvish-side-p) #'dirvish-side-decrease-width #'dired-prev-dirline)
       :gmn ">"         (cmds! (akn/dirvish-side-p) #'dirvish-side-increase-width #'dired-next-dirline)
       [remap dired-up-directory] #'akn/dirvish-up-directory))

(after! dired
  (setopt dired-movement-style 'cycle-files
          dired-mouse-drag-files t
          mouse-drag-and-drop-region-cross-program t)
  (setq-hook! 'dired-mode-hook
    line-move-visual nil))

(after! dirvish
  (setopt dirvish-quick-access-entries
          '(("h" "~/"                          "home")
            ("p" "~/prog/"                     "prog")
            ("o" "~/Documents/obsidian-vault/" "obsidian vault")
            ("," "~/.config/doom/"             "private config")
            ("d" "~/.config/emacs/"            "doom source")
            ("/" "/"                           "root")
            ("t" "~/.Trash/"                   "trash")))
  (setopt dirvish-subtree-prefix "  │ ")
  (akn/pushnew dirvish-attributes 'collapse)

  ;; When `dirvish-use-header-line' is enabled, cycle-files doesn't work right.
  (setopt dired-movement-style (if (and dirvish-use-header-line (eq dired-movement-style 'cycle-files))
                                   'cycle
                                 'cycle-files))

  (add-hook! 'akn/dirvish-side-mode-hook
    (defun akn/dirvish-side-hide-modeline-h ()
      (if akn/dirvish-side-mode
          (setq-local dirvish-use-mode-line nil
                      dired-movement-style nil)
        (kill-local-variable 'dirvish-use-mode-line)
        (setq-local dired-movement-style 'cycle))
      (mode-line-invisible-mode (if akn/dirvish-side-mode 1 -1)))))

(after! dirvish-side
  (akn/remove-from-list 'dirvish-side-attributes 'file-size))

;;;; my dirvish hooks
(defvar akn/dirvish-hook nil)
(defvar akn/dirvish-layout-change-hook nil)
(add-hook! 'dirvish-find-entry-hook
  (defun akn/dirvish-find-entry-dired-hook-h (_filename find-fn)
    (when (eq find-fn 'dired)
      (run-hooks 'akn/dirvish-hook))))
(define-advice dirvish--build-layout (:after (&rest _) akn/run-layout-change-hooks-a)
  (run-hooks 'akn/dirvish-layout-change-hook))

(define-minor-mode akn/dirvish-mode
  "")
(define-minor-mode akn/dirvish-side-mode
  "")
(define-minor-mode akn/dirvish-basic-mode
  "")
(define-minor-mode akn/dirvish-peek-mode
  "")
(define-minor-mode akn/dirvish-layout-mode
  "")
(add-hook! '(akn/dirvish-hook akn/dirvish-layout-change-hook)
  (defun akn/set-dirvish-modes-h ()
    (unless akn/dirvish-mode (akn/dirvish-mode))
    (if (akn/dirvish-layout-p)
        (progn
          (unless akn/dirvish-layout-mode (akn/dirvish-layout-mode))
          (when akn/dirvish-side-mode (akn/dirvish-side-mode -1))
          (when akn/dirvish-basic-mode (akn/dirvish-basic-mode -1))
          (when akn/dirvish-peek-mode (akn/dirvish-peek-mode -1)))
      (when akn/dirvish-layout-mode (akn/dirvish-layout-mode -1))
      (pcase (dv-type (dirvish-curr))
        ('side    (akn/dirvish-side-mode))
        ('default (akn/dirvish-basic-mode))
        ('peek    (akn/dirvish-peek-mode))))))

;;;; dired ls flags
(after! (:or dired dirvish-subtree)
  (if (and (featurep :system 'bsd)
           (not (executable-find "gls")))
      (setopt dired-listing-switches           "-ahl"
              dirvish-subtree-listing-switches "-Ahl")
    ;; see dirvish/docs/CUSTOMIZING.org > Usage of GNU =ls=
    (setopt dired-listing-switches           "--all        -l --sort=version --human-readable --group-directories-first"
            dirvish-subtree-listing-switches "--almost-all -l --sort=version --human-readable --group-directories-first")))

;;;; visiting directories from the command line with dired
(add-hook! 'server-visit-hook
  (defun akn/server-visit-dired-h ()
    (unless (display-graphic-p)
      (akn/dirvish-do-layout)
      (akn/server-quit-mode))))

;;;; movement remaps
(map! :after dired
      :map dired-mode-map
      [remap beginning-of-buffer]  (cmds! (not current-prefix-arg) #'akn/dired-goto-beginning)
      [remap end-of-buffer]        (cmds! (not current-prefix-arg) #'akn/dired-goto-end)
      [remap evil-goto-first-line] (cmds! (not current-prefix-arg) #'akn/dired-goto-beginning)
      [remap evil-goto-line]       (cmds! (not current-prefix-arg) #'akn/dired-goto-end)
      [remap evil-next-line]            #'dired-next-line
      [remap evil-previous-line]        #'dired-previous-line
      [remap evil-next-visual-line]     #'dired-next-line
      [remap evil-previous-visual-line] #'dired-previous-line)

;;;; dired without dirvish
(map! :unless (fboundp 'dirvish)
      :after dired
      :map (dired-mode-map wdired-mode-map)
      "M-p"           #'dired-prev-dirline
      "M-n"           #'dired-next-dirline
      :mn "<tab>"     #'akn/dired-hide-subdir
      :mn "TAB"       #'akn/dired-hide-subdir
      :mn "<backtab>" #'dired-hide-all
      :mn "S-<tab>"   #'dired-hide-all
      :mn "S-TAB"     #'dired-hide-all)

;;;; aligning point to filenames in dired
(defadvice! akn/dired--align-a (&rest _)
  "Move point to the filename."
  :before #'dirvish-subtree-toggle
  :before #'dired-find-file
  (when (derived-mode-p 'dired-mode)
    (let (dired-movement-style)
      (dired-next-line 0))))
(add-hook! 'dired-mode-hook
  (defun akn/dired--align-h (&rest _)
    "Move point to the filename."
    (akn/after-idle! (0 :timer-name akn/dired--align-timer)
      (when (derived-mode-p 'dired-mode)
        (akn/dired--align-a)))))

;;;; updating refs when files change in dired
(define-advice dired-rename-file (:after (file newname &rest _) akn/update-refs-a)
  (ignore-errors
    (doom-require 'doom-lib 'files)
    (doom-files--update-refs file newname))
  (ignore-errors (when (projectile-project-root) (projectile-invalidate-cache nil))))
(define-advice dired-copy-file (:after (_from to &rest _) akn/update-refs-a)
  (ignore-errors
    (doom-require 'doom-lib 'files)
    (doom-files--update-refs to))
  (ignore-errors (when (projectile-project-root) (projectile-invalidate-cache nil))))
(define-advice dired-delete-file (:after (file &rest _) akn/update-refs-a)
  (ignore-errors
    (doom-require 'doom-lib 'files)
    (doom-files--update-refs file))
  (ignore-errors (when (projectile-project-root) (projectile-invalidate-cache nil))))
(define-advice dired-create-empty-file (:after (file &rest _) akn/update-refs-a)
  (ignore-errors
    (doom-require 'doom-lib 'files)
    (doom-files--update-refs file))
  (ignore-errors (when (projectile-project-root) (projectile-invalidate-cache nil))))

(after! dired
  (map! :map dired-mode-map))

;;;; dired diff-hl fix
(add-hook! 'dired-mode-hook :depth 90
  (defun akn/dired-diff-hl-thing-h ()
    ;; From `diff-hl-margin-local-mode'. Not sure why this is necessary, but the
    ;; marker in the fringe doesn't seem to be appearing without it.
    (set-window-buffer (selected-window) (current-buffer))
    (add-hook! 'window-configuration-change-hook :local
      (when (derived-mode-p 'dired-mode)
        (set-window-buffer (selected-window) (current-buffer))))))

;;; treemacs
;; Otherwise, when treemacs-follow-mode gets loaded (incrementally),
;; it immediately gets turned on and runs treemacs--follow-after-buffer-list-update constantly.
;; If we do want to enable treemacs-follow-mode, we shouldn't do that until treemacs is actually loaded.
(after! treemacs-follow-mode
  (unless (featurep 'treemacs)
    (treemacs-follow-mode -1)))
(use-package! treemacs
  :init
  ;; `deferred' was causing weird bugs, for example when running `treemacs-toggle-show-dotfiles'.
  ;; If this is slow, try `simple'.
  (setq +treemacs-git-mode 'extended)
  :config
  ;; might be cleaner to use advice for these
  (defun akn/treemacs-leftclick-action (event)
    (interactive "e" treemacs-mode)
    (setf (elt event 0) 'down-mouse-1)
    (treemacs-leftclick-action event))
  (defun akn/treemacs-single-click-expand-action (event)
    (interactive "e" treemacs-mode)
    (setf (elt event 0) 'mouse-1)
    (treemacs-single-click-expand-action event))
  (defun akn/treemacs-doubleclick-action (event)
    (interactive "e" treemacs-mode)
    (setf (elt event 0) 'double-mouse-1)
    (treemacs-doubleclick-action event))

  (map! :map treemacs-mode-map
        ;; "s->" #'treemacs-toggle-show-dotfiles
        "s->" (akn/cmds! treemacs-git-mode #'treemacs-hide-gitignored-files-mode #'treemacs-toggle-show-dotfiles)
        "s-<return>" #'treemacs-visit-node-horizontal-split
        :map evil-treemacs-state-map "<right>" #'treemacs-TAB-action
        :map evil-treemacs-state-map "<left>" #'treemacs-COLLAPSE-action

        ;; https://github.com/Alexander-Miller/treemacs?tab=readme-ov-file#mouse-interface
        "<mouse-1>" #'treemacs-single-click-expand-action
        "S-<mouse-1>" #'ignore-preserving-kill-region
        "S-<down-mouse-1>" #'akn/treemacs-leftclick-action
        "S-<double-down-mouse-1>" #'akn/treemacs-doubleclick-action
        "s-<mouse-1>" (defun akn/treemacs-command-click (event)
                        (interactive "e" treemacs-mode)
                        (let ((treemacs-doubleclick-actions-config
                               `((file-node-open   . treemacs-visit-node-horizontal-split)
                                 (file-node-closed . treemacs-visit-node-horizontal-split)
                                 ,@treemacs-doubleclick-actions-config)))
                          (akn/treemacs-single-click-expand-action event))))

  (add-hook! 'treemacs-mode-hook
    (defun akn/mode-line-invisible-mode ()
      (mode-line-invisible-mode)
      (akn/after-timer! (0)
        (mode-line-invisible-mode)
        (redraw-display))))
  (add-hook 'treemacs-mode-hook #'treemacs-follow-mode)
  (defalias 'akn/treemacs-preview-mode #'treemacs-peek-mode))

;;; speedbar
(use-package! speedbar
  :defer t
  :config
  (setopt speedbar-prefer-window t
          speedbar-default-position 'left
          speedbar-window-dedicated-window t
          speedbar-window-side 'left

          speedbar-file-unshown-regexp
          ;; (let ((nstr "")
          ;;       (noext completion-ignored-extensions))
          ;;   (while noext
          ;;     (setq nstr (concat nstr (regexp-quote (car noext)) "\\'"
          ;;                        (if (cdr noext) "\\|" ""))
          ;;           noext (cdr noext)))
          ;;   ;;               backup      refdir      lockfile
          ;;   (concat nstr "\\|#[^#]+#$\\|\\.\\.?\\'\\|\\.#"))
          (rx bos "." (* ".") eos)

          speedbar-directory-unshown-regexp
          ;; (rx bol (group "." (* nonl)) eos)
          (rx bos "." (* ".") eos)

          speedbar-show-unknown-files t))

;;; ibuffer
(after! ibuffer
  (add-hook! 'ibuffer-mode-hook #'ibuffer-auto-mode))

;;; bookmark
(map! :after bookmark
      :map bookmark-bmenu-mode-map
      :nviemg "J" #'bookmark-jump)

;;; help

(map! [remap describe-key] nil)

(after! help-mode
  (defadvice! akn/help-previous-override-a (&rest _args)
    :before-until #'previous-buffer
    (when (and (derived-mode-p 'help-mode) help-xref-stack)
      (help-go-back)
      t))
  (defadvice! akn/help-next-override-a (&rest _args)
    :before-until #'next-buffer
    (when (and (derived-mode-p 'help-mode) help-xref-forward-stack)
      (help-go-forward)
      t)))

(define-advice describe-symbol (:around (fn symbol &rest args) akn/helpful-a)
  (if (and (null args) (called-interactively-p 'interactive))
      (akn/describe symbol)
    (apply fn symbol args)))

(defun akn/describe (thing)
  (when-let* (((stringp thing))
              (sym (intern-soft thing))
              ((cl-some (lambda (x) (funcall (nth 1 x) sym))
                        describe-symbol-backends)))
    (setq thing sym))
  (cond
   ((and (symbolp thing)
         (> (seq-count (lambda (x) (funcall (nth 1 x) thing))
                       describe-symbol-backends)
            1))
    (describe-symbol thing))
   ((or (keymapp thing)
        (and (symbolp thing) (boundp thing) (keymapp (symbol-value thing))))
    (message "describe: %s" thing)
    (setq thing (akn/keymap-symbol-maybe thing))
    (message "desccribing %s" thing)
    (or (and (symbolp thing)
             (fboundp 'helpful-variable)
             (ignore-errors (helpful-variable thing) t))
        (describe-keymap thing)))
   ((and (stringp thing) (ignore-errors (fontset-name-p thing)))
    (describe-fontset thing))
   ((and (symbolp thing) (ignore-errors (fontset-name-p (symbol-name thing))))
    (describe-fontset (symbol-name thing)))
   ((ignore-errors (fontp thing))
    (condition-case nil
        (describe-font thing)
      (error
       ;; copied from `describe-font'
       (let ((xref-item (list #'describe-font fontname))
             (font-info (font-info fontname))
             (help-buffer-under-preparation t))
         (if (null font-info)
             (if (fontp fontname 'font-object)
                 (message "No information about \"%s\"" (font-xlfd-name fontname))
               (message "No matching font found"))
           (help-setup-xref xref-item (called-interactively-p 'interactive))
           (with-output-to-temp-buffer (help-buffer)
             (describe-font-internal font-info)))))))
   ((and (symbolp thing)
         (seq-some (lambda (x) (funcall (nth 1 x) thing)) describe-symbol-backends))
    (or (and (fboundp 'helpful-symbol) (ignore-errors (helpful-symbol thing) t))
        (describe-symbol thing)))
   ((or (arrayp thing)
        (and (consp thing)
             (arrayp (car thing))
             (arrayp (cdr thing))))
    (let ((ret (describe-key thing)))
      (if (and (stringp ret) (stringp thing) (string-match-p (rx " is undefined" eos) ret))
          (describe-key (kbd thing))
        ret)))
   (t (user-error "akn/describe: unrecognized thing: %s" thing))))
(defalias 'akn/help #'akn/describe)

;;; helpful (docs)
(after! (:or find-func helpful)
  ;; Set C source directory
  ;; can download from https://gnu.askapache.com/emacs/
  (setopt find-function-C-source-directory (or find-function-C-source-directory
                                               (akn/existing-file-truename (concat "~/Downloads/emacs-" emacs-version "/src")))))
;; https://github.com/Wilfred/helpful/issues/250#issuecomment-954262620
(after! helpful
  ;; Only needed when using Doom Emacs with (modulep! :ui popup).
  (set-popup-rule! (rx bol "*helpful ") :size 0.35 :ttl nil :select t)
  ;; In helpful-mode, override previous-buffer and next-buffer to
  ;; run (*helpful-previous) or (*helpful-next) instead.

  (defadvice! akn/helpful-previous-override-a (&rest _args)
    :before-until #'previous-buffer
    (when (akn/should-override-helpful-prev-buffer)
      (+emacs-lisp/helpful-previous)))
  (defadvice! akn/helpful-next-override-a (&rest _args)
    :before-until #'next-buffer
    (when (akn/should-override-helpful-prev-buffer)
      (+emacs-lisp/helpful-next)))
  (defun akn/should-override-helpful-prev-buffer ()
    (and (derived-mode-p 'helpful-mode)
         ;; if previous-buffer and next-buffer wouldn't work anyway
         ;; - for example, when the helpful window is maximized with SPC w m m, I don't want this
         (window-dedicated-p (frame-selected-window)))))

;;; ielm
(map!
 "C-:" #'akn/ielm
 "s-:" #'akn/ielm)
(defun akn/elisp-repl ()
  (interactive)
  (let ((b (current-buffer)))
    (ielm)
    (when (modulep! :editor evil) (evil-insert-state))
    (ielm-change-working-buffer b)))
(when (modulep! :editor evil)
  (add-to-list 'evil-insert-state-modes 'inferior-emacs-lisp-mode))
(defalias 'akn/ielm #'akn/elisp-repl)

;;; info (docs)
;; see `evil-collection-info-setup' for default keybindings

(after! (:and info evil-collection-info)
  ;; double-wheel-left and double-wheel-right seem to not work very well in emacs-mac.
  ;; previous-buffer and next-buffer still get called.
  (evil-collection-define-key 'normal 'Info-mode-map
    [double-wheel-left]  nil
    [double-wheel-right] nil))

;; ;; In Info-mode, override previous-buffer and next-buffer to
;; ;; run (Info-history-back) or (Info-history-forward) instead.
;; (undefadvice! akn/Info-previous-override-a (&rest _args)
;;   :before-until #'previous-buffer
;;   (when (derived-mode-p 'Info-mode)
;;     ;; TODO: catch the user-error that happens if there's no more Info history
;;     (condition-case nil
;;         (progn (Info-history-back)
;;                t)
;;       (user-error
;;        nil))))

;; (undefadvice! akn/Info-next-override-a (&rest _args)
;;   :before-until #'next-buffer
;;   (when (derived-mode-p 'Info-mode)
;;     (condition-case nil
;;         (progn (Info-history-forward)
;;                t)
;;       (user-error
;;        nil)))))

(defun akn/Info-follow-nearest-node (&optional fork)
  "Like `Info-follow-nearest-node', but always works if there's a link on
this line, even if it's not on point.

This is to mimic the behavior of RET in Stand-alone GNU Info."
  (interactive "P" Info-mode)
  (cl-block succeeded
    (let ((orig-point (point)))
      (condition-case ()
          (Info-follow-nearest-node fork)
        (:success (cl-return-from succeeded))
        (user-error
         (beginning-of-line)
         (while (not (eolp))
           (condition-case ()
               (Info-follow-nearest-node fork)
             (:success (cl-return-from succeeded))
             (user-error
              (forward-char))))))
      (goto-char orig-point)
      (user-error "No reference or menu item on line"))))

(map! :after (:or info evil-collection-info)
      :map Info-mode-map
      [remap Info-follow-nearest-node] #'akn/Info-follow-nearest-node
      [remap quit-window] (akn/cmds! (frame-parameter nil 'akn/Info-standalone)
                                     #'save-buffers-kill-terminal)
      "M-[" (akn/cmds! (display-graphic-p) #'Info-history-back)
      "M-]" (akn/cmds! (display-graphic-p) #'Info-history-forward)
      "s-[" #'Info-history-back
      "s-]" #'Info-history-forward
      :nviemorg "<" #'Info-top-node
      :nviemorg ">" #'Info-final-node
      :mn "^" #'Info-up
      :mn "c" #'Info-copy-current-node-name
      :mn "g w" #'Info-goto-node-web
      ;; :mn "h" #'Info-help
      :mn "H" #'Info-help
      :mn "?" #'Info-summary
      :mn "f" #'Info-scroll-up
      :mn "b" #'Info-scroll-down
      ;; :mn "1" #'Info-nth-menu-item
      ;; :mn "2" #'Info-nth-menu-item
      ;; :mn "3" #'Info-nth-menu-item
      ;; :mn "4" #'Info-nth-menu-item
      ;; :mn "5" #'Info-nth-menu-item
      ;; :mn "6" #'Info-nth-menu-item
      ;; :mn "7" #'Info-nth-menu-item
      ;; :mn "8" #'Info-nth-menu-item
      ;; :mn "9" #'Info-nth-menu-item
      :mn "[ [" #'Info-backward-node
      :mn "] ]" #'Info-forward-node
      :mn "p" #'Info-prev
      :mn "n" (akn/cmds! (not (or (bound-and-true-p isearch-opened-overlays)
                                  (evil-ex-hl-active-p 'evil-ex-search)
                                  (bound-and-true-p anzu--state)))
                         #'Info-next))

;; TUI new:      emacs -nw --eval '(akn/info-standalone "info")'
;; GUI new:      nohup emacs --eval '(akn/info-standalone "info")' </dev/null >/dev/null 2>&1 &
;; TUI existing: emacsclient -s term -nw --eval '(akn/info-standalone "info")'
;; GUI existing: emacsclient -nc --eval '(progn (akn/info-standalone "info") (akn/focus-this-frame))'
(defun akn/info-standalone (&optional topic)
  (setq topic (or topic
                  (and command-line-args-left
                       (not (string-match "^-" (car command-line-args-left)))
                       (car command-line-args-left))))
  (let ((display-buffer-overriding-action (cons #'display-buffer-same-window nil)))
    (info topic))
  (let ((buf (current-buffer)))
    (setf (frame-parameter nil 'akn/Info-standalone) t)
    (after! tab-line
      (akn/after-timer! (0)
        (with-current-buffer buf
          (when (buffer-live-p buf)
            (tab-line-mode -1)))))
    (after! tab-bar
      (akn/after-timer! (0)
        (when (buffer-live-p buf)
          (with-current-buffer buf
            (when (> (frame-parameter nil 'tab-bar-lines) 0)
              (toggle-frame-tab-bar))))))))

(after! info
  (akn/pushnew Info-directory-list)
  (cl-callf append
      Info-additional-directory-list
      (doom-glob (or (getenv-internal "HOMEBREW_CELLAR") "/opt/homebrew/Cellar")
                 "texinfo/*/share/info")
      (doom-glob "/opt/R/*/gfortran/share/info")))

;;; json

(when (modulep! :lang json +lsp)
  (remove-hook! '(json-mode-local-vars-hook jsonc-mode-local-vars-hook jsonian-mode-local-vars-hook jsonian-c-mode-local-vars-hook) #'lsp!)
  (define-minor-mode akn/json-always-lsp-mode
    "If enabled, always enable LSP for json files."
    :global t
    :group 'akn)
  (add-hook! '(json-mode-local-vars-hook jsonc-mode-local-vars-hook jsonian-mode-local-vars-hook jsonian-c-mode-local-vars-hook) :append
    (defun akn/json-maybe-lsp-h ()
      (when (or akn/json-always-lsp-mode
                (and (not (bound-and-true-p so-long-minor-mode))
                     (save-excursion
                       (let ((case-fold-search nil))
                         (save-restriction
                           (goto-char (point-min))
                           (search-forward "\"$schema\""
                                           (min (point-max)
                                                (+ (point-min) magic-mode-regexp-match-limit))
                                           t))))))
        (lsp!)))))

;;;; jsonl (json lines)

(when (modulep! :lang json)
  (define-derived-mode +json-lines-mode json-mode "JSONL"
    "A major mode for editing JSON Lines (JSONL) files."
    :group 'akn)
  (unless (modulep! :lang jsonian)
    (add-to-list 'auto-mode-alist '("\\.jsonl\\'" . +json-lines-mode))))

;;; akn/keymapper-conf-mode

(define-derived-mode akn/keymapper-conf-mode conf-unix-mode "Keymapper"
  "Major mode for editing keymapper configuration file.

See URL `https://github.com/houmain/keymapper'."
  (conf-mode-initialize "#"))

(add-to-list 'auto-mode-alist
             (cons (rx (or (: "/keymapper.conf" eos)
                           (: "/keymapper/" (* anychar) ".conf" eos)))
                   #'akn/keymapper-conf-mode))

(when (modulep! :checkers syntax -flymake)
  (add-hook 'akn/keymapper-conf-mode-hook #'flycheck-mode)
  (after! flycheck
    (flycheck-def-executable-var akn/keymapper "keymapper")
    (flycheck-define-command-checker 'akn/keymapper
      "Checker for `akn/keymapper-conf-mode'."
      :command '("keymapper" "--check" "--config" source)
      :error-patterns '((error line-start "ERROR: " (message) " in file '" (file-name) "'" " in line " line line-end)
                        (error line-start "ERROR: " (message) " in file '" (file-name) "'"                  line-end)
                        (error line-start "ERROR: " (message)                              " in line " line line-end)
                        (error line-start "ERROR: " (message)                                               line-end))
      :error-filter
      (lambda (errs)
        (flycheck-fill-empty-line-numbers (flycheck-sanitize-errors errs)))
      :modes '(akn/keymapper-conf-mode))
    (add-to-list 'flycheck-checkers 'akn/keymapper)))

;;; launchctl, macOS plists
(use-package! nxml-mode
  :init
  (add-to-list 'auto-mode-alist '("\\.plist$" . nxml-mode)))

;; https://www.emacswiki.org/emacs/MacOSXPlist
;; Allow editing of binary .plist files.
(after! jka-compr
  (when (executable-find "plutil")
    (defconst akn/plist-compression-info-entry
      ;;[regexp
      ;; compr-message  compr-prog  compr-args
      ;; uncomp-message uncomp-prog uncomp-args
      ;; can-append strip-extension-flag file-magic-bytes
      ;; uncompress-function]
      `[,(rx (or ".plist" ".dict") eos)
        ;; "plist compressing" "plutil" ("-convert" "binary1" "-o" "-" "-")
        nil nil nil ;not setting a compression program so compressed things become read-only
        "plist uncompressing" "plutil" ("-convert" "xml1" "-o" "-" "-")
        nil nil "bplist"
        nil]
      "Entry for decompressing/compressing macOS binary plist files.

This is an entry for `jka-compr-compression-info-list'. But I don't want
to permanently add this to `jka-compr-compression-info-list', since that
would cause Emacs to compress plist files that wern't already
compressed.")
    ;; (add-to-list 'jka-compr-compression-info-list akn/plist-compression-info-entry)

    (define-minor-mode akn/plist-decompression-global-mode
      "Decompress macOS binary plist files. Note that you should turn this mode
off again if you're dealing with non-compressed plist files."
      :global t
      :group 'compression
      (if akn/plist-decompression-global-mode
          (add-to-list 'jka-compr-compression-info-list akn/plist-compression-info-entry)
        (akn/remove-from-list 'jka-compr-compression-info-list akn/plist-compression-info-entry))
      (jka-compr-update))))

    ;; (defun akn/compressed-plist-magic-matcher ()
    ;;   (let ((case-fold-search nil))
    ;;    (and (stringp buffer-file-name)
    ;;         (string-match-p (rx (or ".plist" ".dict") eos) buffer-file-name)
    ;;         (not (member akn/plist-compression-info-entry jka-compr-compression-info-list))
    ;;         (save-excursion
    ;;           (search-forward-regexp (rx buffer-start "bplist") nil 'noerror)))))))

(use-package! launchctl
  :config
  ;; https://github.com/syl20bnr/spacemacs/blob/a58a7d79b3713bcf693bb61d9ba83d650a6aba86/layers/%2Bos/osx/packages.el#L69C1-L88C32
  (when (modulep! :editor evil)
    (add-to-list 'evil-motion-state-modes 'launchctl-mode))
  ;; (akn/defvar-setq akn/launchctl-search-path1 '("~/Library/LaunchAgents/" "/Library/LaunchAgents/" "/Library/LaunchDaemons/" "/System/Library/LaunchAgents/" "/System/Library/LaunchDaemons/"))
  ;; (akn/defvar-setq akn/launchctl-search-path2 '("~/Library/LaunchAgents/"))
  ;; (setopt launchctl-search-path akn/launchctl-search-path2)
  ;; (defun akn/toggle-all-search-paths ()
  ;;   (interactive)
  ;;   (setq-local launchctl-search-path (if (equal launchctl-search-path akn/launchctl-search-path2)
  ;;                                         akn/launchctl-search-path1
  ;;                                       akn/launchctl-search-path2)))
  (map!
   (:map launchctl-mode-map
    ;; :nm "t" #'akn/toggle-all-search-paths
    :desc "Refresh"                     :nm "g" #'launchctl-refresh
    :desc "Quit"                        :nm "q" #'kill-current-buffer
    :desc "Sort list"                   :nm "s" #'tabulated-list-sort
    :desc "New service config file"     :nm "n" #'launchctl-new
    :desc "Edit config file"            :nm "e" #'launchctl-edit
    :desc "View config file read-only"  :nm "v" #'launchctl-view
    :desc "Load service"                :nm "l" #'launchctl-load
    :desc "Unload service"              :nm "u" #'launchctl-unload
    :desc "Reload service"              :nm "r" #'launchctl-reload
    :desc "Disable service permanently" :nm "d" #'launchctl-disable
    :desc "Enable service permanently"  :nm "E" #'launchctl-enable
    :desc "Start service"               :nm "S" #'launchctl-start
    :desc "Stop service"                :nm "K" #'launchctl-stop
    :desc "Remove service"              :nm "D" #'launchctl-remove
    :desc "Service info"                :nm "i" #'launchctl-info
    :desc "Filter by regex"             :nm "f" #'launchctl-filter
    :desc "Clear filters"               :nm "F" (cmd! (setq launchctl-filter-regex ".") (launchctl-refresh))
    :desc "Set env variable"            :nm "=" #'launchctl-setenv
    :desc "Unset env variable"          :nm "#" #'launchctl-unsetenv
    :desc "Help"                        :nm "h" #'which-key-show-major-mode)))

;;; lisp

(add-to-list 'auto-mode-alist '("[./]sbclrc\\'" . common-lisp-mode))

(after! sly
  (set-popup-rule! (rx bol "*sly-mrepl") :slot 3 :side 'right :size 0.5 :select t :quit nil)
  (set-popup-rule! (rx bol "*aprepl")    :slot 2 :side 'right :size 0.5 :select t :quit nil)
  (set-popup-rule! (rx bol "*sly-db")    :slot 1 :side 'right :size 0.5 :select t :quit nil :height 0.8))

(set-lookup-handlers! '(sly-db-mode sly-mrepl-mode)
  :definition #'sly-edit-definition
  :documentation #'sly-describe-symbol)

(after! sly-mrepl
  (set-keymap-parent sly-mrepl-mode-map comint-mode-map)
  (add-hook! 'sly-mrepl-mode-hook
    (defun akn/sly-keymap-parent-h ()
      (set-keymap-parent sly-mrepl-mode-map comint-mode-map))))

(after! lisp-mode
  (map! :map (lisp-mode-map sly-editing-mode-map)
        "C-c C-c" #'sly-eval-buffer
        "C-c C-S-c" #'sly-compile-defun
        "C-c C-o" #'sly-compile-defun
        "C-c h o" #'sly-describe-symbol
        "C-c h f" #'sly-describe-function
        "C-c q" #'sly-quickload)

  (map! [remap sly-quickload] #'akn/sly-quickload)
  (defun akn/sly-quickload (system)
    (interactive
     (let ((current-system (when-let* ((f (sly-asdf-find-system-file default-directory)))
                             (file-name-base f))))
       (list (akn/completing-read "QL system? "
                                  (append (if current-system (list current-system))
                                          (sly-eval
                                           '(slynk-quicklisp:available-system-names)))
                                  :default (if current-system (list current-system))))))
    (sly-quickload system)))

(after! sly
  (setopt sly-complete-symbol-function 'sly-flex-completions
          sly-command-switch-to-existing-lisp 'always)

  (add-hook 'sly-db-mode-hook (akn/mode-disabler #'evil-snipe-local-mode)))

(map! :map sly-db-mode-map
      [remap sly-db-continue] #'akn/sly-db-continue)
(defun akn/sly-db-continue ()
  "Invoke the \"continue\" or \"record-event\" restart."
  (interactive)
  (cl-assert sly-db-restarts () "akn/sly-db-continue called outside of sly-db buffer")
  (akn/sly-db-invoke-one-of '("continue" "record-event")))
(defun akn/sly-db-invoke-one-of (restarts)
  (let ((available-restarts (mapcar #'downcase (mapcar #'car sly-db-restarts))))
    (if-let* ((restart-num (seq-some (lambda (restart) (seq-position available-restarts restart))
                                     restarts)))
        (sly-rex ()
            (`(slynk:invoke-nth-restart-for-emacs ,sly-db-level ,restart-num))
          ((:ok _)
           (message "Failed!"))
          ((:abort _)))
      (sly-message "No continue restarts found (%s)" (string-join restarts ", "))
      (ding))))

(after! (:or emacs sly)
  (when (boundp 'sly-contribs)
    (add-to-list 'sly-contribs 'sly-mrepl)))
;; Doom's :lang common-lisp tries to do this with (after! (:or emacs sly) ...),
;; but since doomemacs/core@cbc0f084c that only runs once, at startup, and sly
;; adds the hook again when it loads.
;; TODO: remove once Doom fixes this
(after! sly
  (remove-hook 'lisp-mode-hook #'sly-editing-mode))
(after! (:and sly sly-mrepl)
  (akn/load! "./lisp/sly-mrepl-sly-db")
  (map! :map sly-db-mode-map
        :mng "E" #'sly-db-mrepl-prompt-in-frame))

;;;; aprepl

;; https://github.com/phantomics/april/tree/master/aprepl

(defun akn/autoload-aprepl ()
  (require 'sly)
  (when-let* ((aprepl-file
               (sly-eval '(cl:namestring (asdf:system-relative-pathname :april "aprepl/aprepl.el")))))
    (load aprepl-file)
    t))

(unless (fboundp 'aprepl)
  (defun aprepl (&optional buf-name)
    "Interactively evaluate April APL expressions.
Switches to the buffer named BUF-NAME if provided (`*aprepl*' by default),
or creates it if it does not exist."
    (interactive)
    (if (akn/autoload-aprepl)
        (aprepl buf-name)
      (error "aprepl.el not found"))))

;;;; "try" testing library
(defun akn/load-mgl-try ()
  (interactive)
  (require 'sly)
  (sly-eval-async '(cl:progn
                     (ql:quickload "try")
                     (try:install-try-elisp "~/quicklisp/"))
    (lambda (_res)
      (load "~/quicklisp/mgl-try.el"))))

(after! mgl-try
  (set-popup-rule! (rx "*try*") :size 0.2 :select nil)
  (akn/undefine-advice mgl-try-try (:around (fn &rest args) akn)
    (save-selected-window
      (apply fn args)))
  (define-advice mgl-try-display (:around (fn &rest args) akn/a)
    (let ((switch-to-buffer-obey-display-actions t))
      (apply fn args)
      (akn/mgl-try-result-mode)))
  (define-minor-mode akn/mgl-try-result-mode
    ""
    :group 'akn
    :keymap (make-sparse-keymap))
  (map! :map akn/mgl-try-result-mode-map
        :mn "q" #'quit-window)

  ;; pretend sly is slime
  (defvaralias 'slime-minibuffer-map 'sly-minibuffer-map)
  (defvar slime-completion-at-point-functions
    '(sly-complete-filename-maybe
      sly-complete-symbol))
  (defun slime--completion-at-point ()
    (cond (sly-complete-symbol-function
           sly-complete-symbol-function)
          (t
           (run-hook-with-args-until-success
            'slime-completion-at-point-functions))))
  (defun slime-setup-completion ()
    (add-hook 'completion-at-point-functions #'slime--completion-at-point nil t))
  (defun slime-minibuffer-setup-hook ()
    (cons (let ((package (sly-current-package))
                (connection (sly-connection)))
            (lambda ()
              (setq sly-buffer-package package)
              (setq sly-buffer-connection connection)
              (set-syntax-table lisp-mode-syntax-table)
              (slime-setup-completion)))
          minibuffer-setup-hook))
  (defalias 'slime-eval #'sly-eval)
  (defalias 'slime-eval-async #'sly-eval-async)
  (defalias 'slime-symbol-at-point #'sly-symbol-at-point))

;; (defadvice! akn/sly-emulate-slime-a (fn &rest args)
;;   :around #'akn/load-mgl-try
;;   :around #'mgl-try
;;   :around #'mgl-try-try
;;   :around #'mgl-try-mode
;;   :around #'mgl-try-display
;;   :around #'mgl-try-rerun-!
;;   :around #'mgl-try-next-regexp
;;   :around #'mgl-try-rerun-!-all
;;   :around #'mgl-try-next-unexpected
;;   :around #'mgl-try-previous-regexp
;;   :around #'mgl-try-insert-with-face
;;   :around #'mgl-try-previous-unexpected
;;   :around #'mgl-try-read-from-minibuffer
;;   :around #'mgl-try-next-not-expected-success
;;   :around #'mgl-try-previous-not-expected-success
;;   ;; (defalias 'slime-symbol-at-point #'sly-symbol-at-point)
;;   (akn/letf! ((slime-minibuffer-setup-hook sly-minibuffer-setup-hook)
;;               (slime-minibuffer-map sly-minibuffer-map)
;;               (#'slime-eval #'sly-eval)
;;               (#'slime-eval-async #'sly-eval-async)
;;               (#'slime-symbol-at-point #'sly-symbol-at-point))
;;     (apply fn args)))


;;; lua

;;;; fennel

(after! fennel-mode
  (put 'unless 'fennel-indent-function 1)
  (put 'hs.hotkey.bind 'fennel-indent-function 'defun)
  (put 'bind 'fennel-indent-function 'defun))

;;; pdf

;; Without epdfinfo, `+pdf--install-epdfinfo-a' falls back to
;; `fundamental-mode'. Fall back to `doc-view-mode' instead.
(defadvice! akn/pdf-fall-back-to-doc-view-a (&rest _)
  :after #'+pdf--install-epdfinfo-a
  (when (eq major-mode 'fundamental-mode)
    ;; `doc-view-fit-page-to-window' seems to error if we call `doc-view-mode'
    ;; immediately, so use a timer.
    (run-with-timer 0 nil (lambda (buf)
                            (when (buffer-live-p buf)
                              (with-current-buffer buf (doc-view-mode))))
                    (current-buffer))))

(after! pdf-tools
  (map! :map pdf-view-mode-map
        :mniev "<right>" #'pdf-view-next-page-command
        :mniev "<left>"  #'pdf-view-previous-page-command
        :mniev "_"       #'pdf-view-shrink))

;; Often when I have a pdf open in emacs, it's changing regularly and
;; I want it to update immediately when it changes.
;; (e.g. compiling from latex)
(add-hook! '(pdf-view-mode-hook doc-view-mode-hook)
           #'auto-revert-mode)
(setq-hook! '(pdf-view-mode-hook doc-view-mode-hook)
  auto-revert-interval 0.4)

;;;; doc-view

(after! doc-view
  (map! :map doc-view-mode-map
        :nm "-" #'doc-view-shrink
        :nm "_" #'doc-view-shrink
        :nm "k" #'doc-view-previous-page
        :nm "j" #'doc-view-next-page)

  (add-hook! 'doc-view-mode-hook
             #'doc-view-fit-page-to-window)
  (setq-hook! 'doc-view-mode-hook
    doc-view-continuous t))

;;; python
(after! python
  (setopt python-fill-docstring-style 'django)

  ;; Share input history with the `python' REPL invoked from the command
  ;; line (which persists to `~/.python_history' via readline/site.py).
  ;; Mirrors what `ielm.el' does for `ielm-history-file-name'.
  (defvar-local akn/python-shell-history--exit nil)
  (add-hook! 'inferior-python-mode-hook
    (defun akn/python-shell-history-setup-h ()
      (setq-local comint-input-ring-file-name "~/.python_history")
      ;; Don't pollute history with the `__PYTHON_EL_eval(...)' /
      ;; `__PYTHON_EL_eval_file(...)' wrapper calls python.el sends
      ;; when running `python-shell-send-region'/`-buffer'/etc.
      (setq-local comint-input-filter
                  (lambda (str)
                    (and (not (string-match-p "\\`\\s *\\'" str))
                         (not (string-match-p "\\`__PYTHON_EL_eval" str)))))
      (setq akn/python-shell-history--exit
            (let ((buf (current-buffer)))
              (lambda () (with-current-buffer buf (comint-write-input-ring)))))
      (add-hook 'kill-buffer-hook
                (lambda ()
                  (funcall akn/python-shell-history--exit)
                  (remove-hook 'kill-emacs-hook akn/python-shell-history--exit))
                nil t)
      (unless noninteractive
        (add-hook 'kill-emacs-hook akn/python-shell-history--exit))
      (comint-read-input-ring t))))

(add-to-list 'interpreter-mode-alist
             (cons (rx bos "uv" eos) #'python-mode))

(setq-hook! 'python-base-mode-hook
  tab-width 4)

(use-package! pet
  :ghook ('python-base-mode-hook #'pet-mode -10)
  :config
  (defalias 'akn/python-verify-pet-vars-setup-info #'pet-verify-setup)
  (map! :after python
        :map python-base-mode-map
        :localleader
        "v" #'pet-verify-setup)
  (set-popup-rule! (rx bol "*pet info") :select nil :quit t)

  ;; PERF: cache project-root, config-file, and `executable-find' lookups for
  ;; remote/TRAMP files.
  (defvar akn/pet-remote-cache (make-hash-table :test #'equal))
  (defun akn/pet-remote-cache-clear (&rest _)
    (interactive)
    (clrhash akn/pet-remote-cache))
  (advice-add #'pet-cache-clear-project :after #'akn/pet-remote-cache-clear)
  (advice-add #'pet-cache-clear-all :after #'akn/pet-remote-cache-clear)
  (defun akn/pet-remote-memoize (key thunk)
    (let ((val (gethash key akn/pet-remote-cache 'akn--none)))
      (if (eq val 'akn--none)
          (puthash key (funcall thunk) akn/pet-remote-cache)
        val)))
  (defadvice! akn/pet-remote-cache-root-a (fn &rest args)
    :around #'pet-project-root
    (if (akn/file-remote-p default-directory)
        (akn/pet-remote-memoize (list :root default-directory)
                                (lambda () (apply fn args)))
      (apply fn args)))
  (defadvice! akn/pet-remote-cache-lookup-a (fn &rest args)
    :around '(pet-executable-find pet-find-file-from-project)
    (if-let* (((akn/file-remote-p default-directory))
              (root (pet-project-root)))
        (akn/pet-remote-memoize (list fn root args)
                                (lambda () (apply fn args)))
      (apply fn args))))

;;; racket
;; This has precedence over the file extension (#'auto-afadsfm) magic-fallback-mode-alist.
;; Also see `racket-hash-lang-mode'.
(add-to-list 'magic-mode-alist `(,(rx buffer-start "#lang ") . racket-mode))
;; (add-to-list 'magic-mode-alist
;;              (cons (rx buffer-start
;;                        (* (or (any " \t\r\n")         ;spaces
;;                               (: ";" (* not-newline)) ;line comments
;;                               (: "#|"                 ;block comments
;;                                  (* (or (not (any "|#"))
;;                                         (: (+ "#") (not "|"))
;;                                         (: (+ "|") (not "#"))))
;;                                  (* "|")
;;                                  "|#")))
;;                        (or "#lang "))
;;                            ;; (: "(module" (any " \t\r\n"))))
;;                    #'racket-mode))

(use-package! racket-mode
  :config
  (map! :map (racket-mode-map racket-hash-lang-mode-map)
        ;; "s-r" #'racket-run-and-switch-to-repl
        "s-e" #'akn/racket-toggle-repl
        "s-i" #'+format/region-or-buffer)
  (defun akn/racket-toggle-repl ()
    (interactive nil racket-mode racket-hash-lang-mode)
    (let ((w (akn/buffer-visible-p "*Racket REPL </>*")))
      (if w
          (delete-window w)
        (racket-repl))))
  (defun insert-lozenge ()
    (interactive nil racket-mode racket-hash-lang-mode)
    (insert "◊"))
  (map! :map (racket-mode-map racket-hash-lang-mode-map)
        "s-L" #'insert-lozenge)

  (add-hook! 'racket-xp-mode-hook
    (defun akn/racket-update-after-parinfer-h (&rest _)
      (if racket-xp-mode
          ;; right after `parinfer-rust-execute' (which is at depth 90)
          (add-hook!  'post-command-hook :local :depth 91 #'akn/racket-update-after-parinfer--post-command-h)
        (remove-hook! 'post-command-hook :local :depth 91 #'akn/racket-update-after-parinfer--post-command-h))))
  (defun akn/racket-update-after-parinfer--post-command-h (&rest _)
    (racket--xp-after-change-hook nil nil nil))

  (add-to-list '+lookup-provider-url-alist
               '("Racket Manuals" "https://docs.racket-lang.org/search/index.html?q=%s"))

  (add-hook 'racket-hash-lang-mode-hook (akn/mode-disabler #'smartparens-mode))

  ;; like in DrRacket
  (add-hook! '(racket-mode-hook racket-hash-lang-mode-hook) #'racket-smart-open-bracket-mode))

;; (defun akn/racket-docs-local (query)
;;   (message "%s" query)
;;   (call-process "raco" nil "*raco-docs*" nil
;;                 "docs" (or query "")))
;; (add-to-list '+lookup-provider-url-alist
;;              '("Racket Manuals (local)" akn/racket-docs-local)))

;;; raku
(add-hook 'raku-mode-hook (akn/mode-disabler #'auto-composition-mode))

;;; rocq/coq/proof-general
(after! (:or proof-config proof-useropts)
  (shut-up
    (setopt proof-electric-terminator-enable t
            proof-next-command-insert-space t
            proof-autosend-enable nil
            proof-autosend-delay 0.8
            proof-imenu-enable t
            proof-keep-response-history t
            proof-minibuffer-messages t
            proof-full-annotation t
            proof-output-tooltips t
            proof-query-file-save-when-activating-scripting t
            proof-sticky-errors t
            proof-script-fly-past-comments t)))

;;; ruby
(after! inf-ruby
  (when (modulep! :editor evil)
    (add-to-list 'evil-insert-state-modes 'inf-ruby-mode)))

(map! :after ruby-mode
      :map ruby-base-mode-map
      "C-c C-c" #'ruby-send-buffer)

;;; rust
;; https://github.com/doomemacs/doomemacs/issues/7588
;; https://github.com/radian-software/apheleia/issues/278
;; see `apheleia-formatters'
(set-formatter! 'rustfmt
  '("rustfmt"
    "--quiet"
    "--emit" "stdout"
    (ignore-errors
      (when-let* ((res
                   (with-temp-buffer
                     (and (equal (call-process "cargo" nil t nil "metadata" "--format-version=1" "--no-deps" "--frozen")
                                 0)
                          (progn (goto-char (point-min))
                                 (json-parse-buffer)))))
                  (packages (gethash "packages" res))
                  (first (seq-first packages))
                  (edition (gethash "edition" first))
                  ((string-match-p (rx bos digit digit digit digit eos) edition)))
        (list "--edition" edition)))))

(add-hook 'rust-mode-hook #'akn/format-on-save-mode)

;;;; rust eglot
(after! eglot
  (when (modulep! :tools lsp +eglot)
    (setf (alist-get 'rustic-mode eglot-server-programs)
          '(eglot-rust-analyzer "rust-analyzer"
            :initializationOptions
            (:check (:command "clippy")
             :rust-analyzer
             (:inlayHints
              (:bindingModeHints (:enable t))                     ;Whether to show inlay type hints for binding modes.
              (:chainingHints (:enable t))                        ;Whether to show inlay type hints for method chains.
              (:closingBraceHints (:enable t                      ;Whether to show inlay hints after a closing } to indicate what item it belongs to.
                                   :minLines 25))                 ;Minimum number of lines required before the } until the hint is shown (set to 0 or 1 to always show them).
              (:closureCaptureHints (:enable t))                  ;Whether to show inlay hints for closure captures.
              (:closureReturnTypeHints (:enable "always"))        ;Whether to show inlay type hints for return types of closures.
              (:closureStyle "impl_fn")                           ;Closure notation in type and chaining inlay hints.
              (:discriminantHints (:enable "always"))             ;Whether to show enum variant discriminant hints.
              (:expressionAdjustmentHints (:enable "always"       ;Whether to show inlay hints for type adjustments.
                                           :hideOutsideUnsafe nil ;Whether to hide inlay hints for type adjustments outside of unsafe blocks.
                                           :mode "prefix"))       ;Whether to show inlay hints as postfix ops (. instead of , etc).
              (:implicitDrops (:enable t))                        ;Whether to show implicit drop hints.
              (:lifetimeElisionHints (:enable "skip_trivial"      ;Whether to show inlay type hints for elided lifetimes in function signatures.
                                      :useParameterNames nil))    ;Whether to prefer using parameter names as the name for elided lifetime hints if possible.
              (:maxLength 25)                                     ;Maximum length for inlay hints. Set to null to have an unlimited length.
              (:parameterHints (:enable t))                       ;Whether to show function parameter name inlay hints at the call site.
              (:rangeExclusiveHints (:enable t))                  ;Whether to show exclusive range inlay hints.
              (:renderColons t)                                   ;Whether to render leading colons for type hints, and trailing colons for parameter hints.
              (:typeHints (:enable t                              ;Whether to show inlay type hints for variables.
                           :hideClosureInitialization nil         ;Whether to hide inlay type hints for let statements that initialize to a closure. Only applies to closures with blocks, same as rust-analyzer.inlayHints.closureReturnTypeHints.enable.
                           :hideNamedConstructor nil))))))))      ;Whether to hide inlay type hints for constructors.

;;; sh-mode
;; for oh-my-zsh
(add-to-list 'auto-mode-alist `(,(rx ".zsh-theme" eos) . sh-mode))

(after! sh-script
  (define-advice dtrt-indent-mode (:around (oldfun &rest args) akn/sh-fix-indentation-a)
    (if (and (derived-mode-p 'sh-mode) dtrt-indent-run-after-smie)
        (akn/letf! ((#'smie-config-guess #'ignore))
          (apply oldfun args))
      (apply oldfun args))))

(defvar akn/original-auto-mode-interpreter-regexp auto-mode-interpreter-regexp)
(setopt
 auto-mode-interpreter-regexp
 (rx (or (regexp akn/original-auto-mode-interpreter-regexp)
         ;; guess shell based on shellcheck directive at top of file
         (seq
          (* "\n") (* (* blank) "#" (* (not ?\n)) (+ "\n"))
          (* blank)
          "#" (* blank) "shellcheck" (+ blank) "shell=" (* blank)
          (group-n 2 (+ (not (any "\t\n "))))))))

(after! sh-script
  (cl-callf copy-alist sh-builtins) ; avoid mutating quoted literal
  (cl-callf copy-sequence (alist-get 'zsh sh-builtins)) ; avoid mutating quoted literal
  (akn/pushnew (cddr (alist-get 'zsh sh-builtins))
    "zstyle"
    ;; somem others from `man zshbuiltins':
    "cap" "clone" "command" "comparguments" "compcall" "compdescribe"
    "compfiles" "compgroups" "compquote" "comptags" "comptry"
    "compvalues" "echoti" "emulate" "float" "getcap" "job" "last"
    "nocorrect" "noglob" "printf" "pushln" "setcap" "stat" "test" "trap"
    "where" "zcompile" "zformat" "zftp" "zle" "zmodload" "zparseopts"
    "zprof" "zpty" "zregexparse" "zsocket" "ztcp")

  (setopt sh-basic-offset 2))

;;; terminals
;;;; General
(defun akn/recenter-top ()
  (interactive)
  (recenter 0))
(defun akn/recenter-bottom ()
  (interactive)
  (recenter -1))

(map! :map (comint-mode-map mistty-mode-map eat-mode-map)
      "C-l" #'akn/recenter-top)

(defalias 'akn/end-of-buffer-p #'eobp)

(defun akn/terminal-buffer-p (&optional buffer)
  (with-current-buffer (or buffer (current-buffer))
    (derived-mode-p 'term-mode 'shell-mode 'vterm-mode 'coterm-mode 'mistty-mode 'eshell-mode 'eat-mode)))

(use-package! boring-processes
  :defer-incrementally t
  :init
  (advice-add #'save-buffers-kill-emacs :around #'boring-processes-mark-safe-advice)
  (advice-add #'+workspace/kill :around #'boring-processes-mark-safe-advice)

  (defalias 'akn/kill-current-buffer #'boring-processes-kill-current-buffer)
  (map! [remap kill-current-buffer] #'boring-processes-kill-current-buffer))

;;;; ghostel

(use-package! ghostel
  :defer t
  :defer-incrementally t
  :config
  (defun +ghostel--kkp-app-p ()
    nil)
  (defun +ghostel--dumb-key (&rest args)
    `(menu-item "" nil :filter
      ,(lambda (&optional _)
         (if (+ghostel--kkp-app-p)
             #'ghostel--send-event
           (cmd! (cl-loop for (key mod &rest _) on args by #'cddr
                          do (funcall #'ghostel-send-key key mod)))))))
  (map! :map (ghostel-semi-char-mode-map ghostel-char-mode-map)
        :nviemorg "s-<left>"      (+ghostel--dumb-key "a" "ctrl")
        :nviemorg "s-<right>"     (+ghostel--dumb-key "e" "ctrl")
        :nviemorg "s-<backspace>" (+ghostel--dumb-key "u" "ctrl")
        :nviemorg "M-<left>"      (+ghostel--dumb-key "b" "meta")
        :nviemorg "M-<right>"     (+ghostel--dumb-key "f" "meta")
        [remap undo]              (+ghostel--dumb-key "/" "ctrl")
        [remap undo-fu-only-undo] (+ghostel--dumb-key "/" "ctrl")
        [remap undo-only]         (+ghostel--dumb-key "/" "ctrl")
        :nviemorg "s-z"           (+ghostel--dumb-key "/" "ctrl")
        [remap undo-redo]         (+ghostel--dumb-key "x" "ctrl" "y" "ctrl")
        [remap undo-fu-only-redo] (+ghostel--dumb-key "x" "ctrl" "y" "ctrl")
        :nviemorg "s-Z"           (+ghostel--dumb-key "x" "ctrl" "y" "ctrl")
        :nviemorg "M-<backspace>" #'ghostel--send-event)

  (setopt ghostel-enable-osc52 t
          ghostel-module-auto-install 'download)

  (add-hook! 'ghostel-mode-hook
    (defun +ghostel--set-field-every-command-h ()
      (add-hook! '(pre-command-hook post-command-hook) :local
        (defun +ghostel--set-field-h ()
          (when-let* ((start-pos (and (markerp ghostel--line-input-start) (marker-position ghostel--line-input-start)))
                      (end-pos (and (markerp ghostel--line-input-end) (marker-position ghostel--line-input-end)))
                      ((< start-pos end-pos))
                      (inhibit-read-only t))
            (put-text-property start-pos end-pos 'field 'ghostel-input)
            (put-text-property start-pos end-pos 'front-sticky t))
          (save-excursion
            (unless (get-text-property (point) 'ghostel-input)
              (ignore-errors
                (forward-char -1)))
            (when-let* (((get-text-property (point) 'ghostel-input))
                        (start-pos (previous-single-property-change (point) 'ghostel-input))
                        (start-pos (1+ start-pos))
                        (end-pos (next-single-property-change (point) 'ghostel-input)))
              (put-text-property start-pos end-pos 'field 'ghostel-input)
              (put-text-property start-pos end-pos 'front-sticky t))))))))

;; NOTE: disable xterm-color before enabling these:

;; (use-package! ghostel-compile
;;   :defer t
;;   :after-call compilation-start compile recompile
;;   :init
;;   (after! (:and compile ghostel) (require 'ghostel-compile))
;;   (define-advice compilation-start (:around (fn &rest args) +ghostel-compile-global-a -95)
;;     "Lazy load ghostel-compile when compilation-start is first called."
;;     (if (featurep 'ghostel-compile)
;;         (apply fn args)
;;       (require 'ghostel-compile)
;;       (apply #'compilation-start args)))
;;   (map! [remap compile]   #'ghostel-compile
;;         [remap recompile] #'ghostel-recompile)
;;   :config
;;   (advice-remove #'compilation-start 'compilation-start@+ghostel-compile-global-a)
;;   (ghostel-compile-global-mode)
;;   (when (modulep! :ui popup +defaults)
;;     (set-popup-rule! "^\\*ghostel-compil"
;;       :vslot -2 :size 0.3 :autosave t :quit t :ttl 0)))

;; (use-package! ghostel-eshell
;;   :when (modulep! :term eshell)
;;   :ghook ('eshell-load-hook #'ghostel-eshell-visual-command-mode))

;; (use-package! ghostel-comint
;;   :ghook 'shell-mode-hook

;;   :after-call comint-mode-hook
;;   :config
;;   (ghostel-comint-global-mode 1)

;;   (add-hook! '(shell-mode-hook ghostel-comint-mode-hook)
;;     (font-lock-mode -1)
;;     (setq-local font-lock-function #'ignore)))

;;;; vterm
(defadvice! akn/secret-paste-minibuffer-a (&rest _)
  :before #'comint-send-invisible
  :before #'read-passwd
  (add-transient-hook! 'minibuffer-setup-hook (akn/secret-paste-mode))
  (add-transient-hook! 'minibuffer-exit-hook (akn/secret-paste-mode -1)))
(define-minor-mode akn/secret-paste-mode
  "When pasting, don't add to the kill ring."
  :group 'akn
  :keymap (make-sparse-keymap)
  (akn/mode-set akn/secret-paste-mode
    save-interprogram-paste-before-kill nil))
(map! :map akn/secret-paste-mode-map
      [remap yank] #'akn/secret-paste)
(defun akn/clear-clipboard (&optional text)
  (akn/kill-ring-remove text)
  (let ((select-enable-clipboard t)
        (select-enable-primary t))
    (ignore-errors (funcall interprogram-cut-function ""))
    (ignore-errors (gui-select-text ""))))
(defun akn/kill-ring-remove (text)
  "Remove TEXT from `kill-ring'.

Copied from `embark-kill-ring-remove'."
  (when text
    (unless (eq minibuffer-history-variable t)
      (set minibuffer-history-variable
           (delete text (symbol-value minibuffer-history-variable))))
    (setq kill-ring (delete text kill-ring))))
(defun akn/secret-paste (&optional arg)
  "Like `yank', but then removes it from the clipboard and the kill ring."
  (interactive "*P")
  (setq yank-window-start (window-start))
  (setq this-command t)
  (push-mark)
  ;; CHANGED
  (let ((akn/current-kill (current-kill (cond
                                         ((listp arg) 0)
                                         ((eq arg '-) -2)
                                         (t (1- arg))))))
    (unwind-protect
        (insert-for-yank akn/current-kill)
      (akn/clear-clipboard akn/current-kill)))
  (if (consp arg)
      (goto-char (prog1 (mark t)
                   (set-marker (mark-marker) (point) (current-buffer)))))
  (if (eq this-command t)
      (setq this-command 'yank))
  nil)

(use-package! vterm
  :preface
  ;; COPIED FROM DOOM:
  ;; HACK Because vterm clusmily forces vterm-module.so's compilation on us when
  ;;      the package is loaded, this is necessary to prevent it when
  ;;      byte-compiling this file (`use-package' blocks eagerly loads packages
  ;;      when compiled).
  (when noninteractive
    (advice-add #'vterm-module-compile :override #'ignore)
    (provide 'vterm-module))
  :init
  (doom-load-packages-incrementally
   '(term/xterm subr-x find-func cl-lib term color compile face-remap tramp bookmark))
  :config
  (map!
   (:map vterm-mode-map
    ;; :gie "C-q" #'vterm-send-next-key
    :gie "C-q" #'vterm--self-insert
    :gie "M-\\" #'vterm-send-next-key
    (:when (modulep! :editor evil)
      :gie "C-g" #'evil-normal-state)
    :gien "C-d" #'vterm--self-insert
    :gien "S-<tab>" #'vterm--self-insert
    ;; :gien "C-c" #'vterm--self-insert
    :gie "M-<backspace>" #'vterm--self-insert
    :gie "S-<return>" #'vterm--self-insert
    :gie "C-j" #'vterm--self-insert
    :gien "M-:" #'eval-expression
    :gie "M-<right>"     (cmd! (vterm-send-key (kbd "C-f")))
    :gie "M-<left>"      (cmd! (vterm-send-key (kbd "C-b")))
    :gie "s-<backspace>" (cmd! (vterm-send-key (kbd "C-u")))
    :gie "s-<left>"      #'+vterm/beginning-of-line ;(cmd! (vterm-send-key (kbd "C-a")))
    :gie "s-<right>"     (cmd! (vterm-send-key (kbd "C-e"))) ;#'vterm-end-of-line
    :gie "<escape>"
    (akn/cmds! (not (bound-and-true-p evil-local-mode)) nil
               (bound-and-true-p evil-collection-vterm-send-escape-to-vterm-p)
               (cmd! (if (not akn/vterm-escape-mode)
                         (akn/vterm-escape-mode 1)
                       (akn/vterm-escape-mode -1)
                       (vterm-send-key "a")
                       (doom/escape)))
               (vterm--at-prompt-p) (cmd! (let ((evil-move-cursor-back nil)) (evil-normal-state)))
               t #'evil-normal-state)
    :gie "C-c C-z" #'evil-collection-vterm-toggle-send-escape
    [remap evil-collection-vterm-toggle-send-escape]
    (cmd! (setq-local evil-collection-vterm-send-escape-to-vterm-p
                      (not evil-collection-vterm-send-escape-to-vterm-p)))
    :gie "SPC"      (cmd! (if (not akn/vterm-escape-mode)
                              (vterm-send-key "SPC")
                            (vterm-send-key "a")
                            (akn/leader))))
   ;; https://github.com/akermu/emacs-libvterm/issues/518
   :gie "C-c p" (akn/defun akn/vterm-send-password ()
                  (interactive nil vterm-mode)
                  (comint-send-invisible "Enter password: ")
                  (vterm-send-string "\n")
                  (clear-this-command-keys)))

  (setopt evil-collection-vterm-send-escape-to-vterm-p nil
          evil-collection-vterm-move-cursor-back t)

  (setq-hook! 'vterm-mode-hook
    term-prompt-regexp
    (rx bol
        (* (not (any "#$%>»❯▶❮V" "\\n")))
        (+ (any "#$%>»❯▶❮V"))
        (? " ")))

  ;; disable ligatures
  (set-ligatures! 'vterm-mode nil)

  (defun akn/vterm-after-send-key (&rest _)
    (akn/vterm-escape-mode -1))

  (add-hook! 'vterm-mode-hook #'akn/vterm-strict-mouse-mode)

  (add-to-list 'vterm-eval-cmds '("find-file-other-window" find-file-other-window))
  (add-to-list 'vterm-eval-cmds '("update-pwd" (lambda (path) (setq default-directory path))))

  (when (modulep! :editor evil)
    (add-to-list 'evil-insert-state-modes 'vterm-mode))

  (defvar akn/vterm-escape-mode-map (make-sparse-keymap))
  (define-minor-mode akn/vterm-escape-mode
    "Use the space key as the Emacs leader instead of sending it to vterm."
    :group 'akn
    :init-value nil
    (cond (akn/vterm-escape-mode
           (vterm-send-key "<escape>")
           (advice-add 'vterm-send-key :before #'akn/vterm-after-send-key))
          (t
           (advice-remove 'vterm-send-key #'akn/vterm-after-send-key))))

  (define-minor-mode akn/vterm-strict-mouse-mode
    "When clicking on a vterm, immediately move the cursor back to where it
belongs according to the underlying terminal."
    :group 'akn
    :init-value nil
    ;; TODO: improve this to not use advice like I did with mistty
    (when akn/vterm-strict-mouse-mode
      (defadvice! akn/vterm-reset-cursor-point-a (&rest _args)
        :after 'mouse-set-point
        (when akn/vterm-strict-mouse-mode
          (when (not vterm-copy-mode)
            (call-interactively #'vterm-reset-cursor-point)))))))
;; (message (if (equal (selected-window) (get-buffer-window (current-buffer)))
;;              "in window"
;;            "not in window"))))

(defun noct-run-with-vterm (command)
  "Run COMMAND in a vterm buffer.
Open the vterm buffer reusing a window."
  (interactive
   (list
    (read-shell-command "vterm command: "
                        nil nil
                        (let ((filename
                               (cond
                                (buffer-file-name)
                                ((eq major-mode 'dired-mode)
                                 (dired-get-filename nil t)))))
                          (and filename (file-relative-name filename))))))
  (dlet ((vterm-buffer-name (format "*vterm command*"))) ;(car (split-string command))
    (vterm)
    (vterm-insert command)
    (with-current-buffer vterm-buffer-name
      (akn/popup-buffer (akn/this-buffer))
      (evil-insert 1))
    (vterm-send-return)))

(set-popup-rule! (rx "*Install vterm*")
  :vslot -5 :size 0.25 :select nil :modeline nil :quit t :ttl 120)

;;;; term
(after! tramp
  (setopt tramp-terminal-prompt-regexp
          (rx (| (: "TERM = (" (* nonl) ")")
                 (: "Terminal type? [" (* nonl) "]"))
              (* blank))))
(map! :after term
      :mode term-mode
      :nie "C-d" #'term-send-eof)
(after! term
  (defvar-local akn/term-command nil)
  (defadvice! akn/set-term-command-a (buffer _name command &rest _)
    :after #'term-exec
    (akn/after-timer! (0)
      (when (buffer-live-p buffer)
        (with-current-buffer buffer
          (setq-local akn/term-command command)
          (when (string-match-p (rx "/" (or "zsh" "bash" "fish" "sh" "dash" "tcsh") eos) akn/term-command)
            (setq-local term-prompt-regexp
                        (rx bol
                            (* (not (any "#$%>»❯▶❮V" "\\n")))
                            (+ (any "#$%>»❯▶❮V"))
                            (? " ")))))))))
;; (add-hook 'term-mode-hook #'term-line-mode)
;; (defadvice! akn/term-no-insert-char-mode-a (&rest _)
;;   :override #'evil-collection-term-switch-to-char-mode-on-insert
;;   :override #'evil-collection-term-char-mode-entry-function
;;   :override #'evil-collection-term-sync-state-and-mode
;;   :override #'evil-collection-term-char-mode-insert
;;   nil))
;; (undefadvice! akn/emacs-state-a (fn &rest args)
;;   :around #'term-previous-prompt
;;   :around #'term-next-prompt
;;   :around #'term-bol
;;   :around #'term-kill-input
;;   :around #'term-next-input
;;   :around #'term-previous-input
;;   (evil-execute-in-emacs-state))
;; (defun akn/emacs-state-runner (fn)
;;   (lambda () (interactive) (evil-with-state 'emacs (call-interactively fn))))
;; (defalias 'akn/term-previous-prompt (akn/emacs-state-runner #'term-previous-prompt))
;; (defalias 'akn/term-next-prompt (akn/emacs-state-runner #'term-next-prompt))
;; (defalias 'akn/term-bol (akn/emacs-state-runner #'term-bol))
;; (defalias 'akn/term-kill-input (akn/emacs-state-runner #'term-kill-input))
;; (defalias 'akn/term-next-input (akn/emacs-state-runner #'term-next-input))
;; (defalias 'akn/term-previous-input (akn/emacs-state-runner #'term-previous-input)))
;;;; comint (including shell-mode)
;; NOTE: In shell mode, use comint-previous-prompt (C-c C-p), not term-previous-prompt

(after! comint
  (setopt comint-input-ring-size 3000
          comint-input-ignoredups t
          comint-pager "cat"
          comint-input-autoexpand t
          comint-scroll-to-bottom-on-input t
          comint-insert-previous-argument-from-end t)

  ;; https://www.gnu.org/software/emacs/manual/html_node/efaq-w32/Shell-echo.html
  (setq-hook! 'shell-mode-hook
    comint-process-echoes t)

  (map! :map comint-mode-map
        :nie "C-d" #'comint-send-eof
        :n "RET" #'comint-send-input
        :i "<up>"   (akn/cmds! (and-let* (((comint-after-pmark-p))
                                          (process (get-buffer-process (current-buffer)))
                                          (pmark (process-mark process))
                                          (pmark-pos (marker-position pmark))
                                          ((>= (point) pmark-pos))
                                          (pmark-bol (save-excursion (goto-char pmark-pos) (pos-bol)))
                                          ((equal (pos-bol) pmark-bol)))
                                #'comint-previous-input))
        :i "<down>" (akn/cmds! (and-let* (((comint-after-pmark-p))
                                          (eob-bol (save-excursion (goto-char (point-max)) (pos-bol)))
                                          ((eq (pos-bol) eob-bol))))
                               #'comint-next-input)
        :v "d" #'comint-kill-region
        :gie "DEL" (cmds! (use-region-p) #'comint-kill-region)
        "M-." #'comint-insert-previous-argument
        :gie "C-r" #'consult-history))

;;;;; coterm
;; This is a global mode that applies to all comint buffers.
;; (coterm-mode)

;;;; eshell

(map! :after eshell
      :map eshell-mode-map
      :nvieomrg "C-d" (akn/cmds! (get-buffer-process (akn/this-buffer)) #'eshell-send-eof-to-process
                                 #'+eshell/kill-and-close))

(use-package! eshell-vterm
  :after eshell
  :config
  (eshell-vterm-mode))

(after! eshell
  (akn/pushnew eshell-modules-list
    'eshell-elecslash
    'eshell-rebind
    ;; 'eshell-smart
    'eshell-xtra)

  ;; Now we can type "v irb" to run irb in visual mode, for example.
  ;; (And we've set up visual mode to use vterm.)
  (defalias 'eshell/vterm #'eshell-exec-visual)
  (defalias 'eshell/v #'eshell-exec-visual)
  (defadvice! akn/+eshell/kill-and-close-a (fn &rest args)
    :around #'+eshell/kill-and-close
    (let ((is-popup (+popup-window-p)))
      (set-buffer-modified-p nil)
      (with-window-non-dedicated (akn/this-window)
        (apply fn args))
      (when is-popup
        (delete-window))))

  (setq eshell-history-append t))

;; https://www.emacswiki.org/emacs/EshellAlias
(add-hook! 'eshell-alias-load-hook
  (defun akn/eshell-load-aliases ()
    "Read zsh/bash aliases and add them to the list of eshell aliases."
    (interactive)
    (with-timeout (3)
      (let ((default-directory "~/"))
        (with-temp-buffer
          (if (executable-find "zsh")
              (call-process "zsh" nil '(t nil) nil "-ci" "alias -L")
            (call-process "bash" nil '(t nil) nil "-ci" "alias"))
          (goto-char (point-min))
          (while (re-search-forward (rx bol
                                        "alias "
                                        (or (seq "'" (group-n 1 (+ (not (any "'\n")))) "'")
                                            (group-n 1 (+ (not (any "' \n")))))
                                        "="
                                        (seq "'" (group-n 2 (+ (not (any "'\n")))) "'")
                                        eol)
                                    nil t)
            (eshell/alias (match-string-no-properties 1) (match-string-no-properties 2))))))))

;;; thread-list-mode
(put 'list-threads 'disabled nil)
(after! threads
  (set-popup-rule! (rx "*Threads*"))
  (akn/advise-letf! list-threads (akn/obey-display-action-a)
    (switch-to-buffer-obey-display-actions t))
  (define-advice thread-list-send-quit-signal (:before-while (&rest _) akn/confirm-a)
    (or (not (called-interactively-p 'any))
        (y-or-n-p "Manually canceling threads can ruin your Emacs session. Are you sure you want to send a quit signal? ")))
  (define-advice thread-list-send-error-signal (:before-while (&rest _) akn/confirm-a)
    (or (not (called-interactively-p 'any))
        (y-or-n-p "Manually canceling threads can ruin your Emacs session. Are you sure you want to send an error signal? "))))

;;; vdiff
(use-package! vdiff
  :config
  (map! (:map vdiff-mode-map
              "C-c" vdiff-mode-prefix-map
              "s-?" #'vdiff-hydra/body))
  (add-hook! '(vdiff-mode-on-hook vdiff-3way-mode-on-hook)
             #'vdiff-hydra/body))

;; also see https://github.com/justbur/emacs-vdiff-magit

;;; web
(after! web-mode
  (setopt web-mode-auto-close-style 2)

  (map! :map web-mode-map
        ;; also see https://blog.binchen.org/posts/navigateselect-html-tags-in-emacs.html
        :nvieomrg "C-t" #'web-mode-tag-match
        (:localleader
         "%" #'web-mode-tag-match
         "5" #'web-mode-tag-match))

  ;; (set-eglot-client! '((typescript-tsx-mode :language-id "typescriptreact")) '("typescript-language-server" "--stdio"))
  (derived-mode-add-parents 'typescript-tsx-mode '(tsx-ts-mode))

  (after! dtrt-indent
    (add-to-list 'dtrt-indent-hook-mapping-list
                 '(typescript-tsx-mode
                   javascript
                   (typescript-indent-level
                    web-mode-css-indent-offset
                    web-mode-sql-indent-offset
                    web-mode-attr-indent-offset
                    web-mode-code-indent-offset
                    web-mode-markup-indent-offset
                    web-mode-attr-value-indent-offset
                    web-mode-markup-comment-indent-offset)))))

;;; file-local variables

;; Local Variables:
;; byte-compile-warnings: (not free-vars noruntime unresolved make-local)
;; End:
