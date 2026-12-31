;;; +completion.el -*- lexical-binding: t; -*-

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

(eval-and-compile
  (require 'akn))

;;; Completion

(akn/pushnew completion-ignored-extensions
  "__pycache__/"
  ".mypy_cache/"
  ".ruff_cache/"
  ".pytest_cache/"
  ".zwc"                        ; zsh word code
  ".DS_Store"                   ; macOS
  ".jj/")                       ; https://github.com/jj-vcs/jj
(after! dired-x
  (setq dired-omit-files (rx (| (regexp dired-omit-files)
                                (: bos
                                   (| ".svn" ".git" ".jj"
                                      "__pycache__"
                                      ".mypy_cache" ".pytest_cache" ".ruff_cache"
                                      (: (| "flycheck_" "flymake_") (* nonl)))
                                   eos)))))

;; https://www.gnu.org/software/emacs/manual/html_node/emacs/Completion-Styles.html
;; also see `completion-category-defaults' and `completion-category-overrides'
(akn/after-each! (emacs orderless vertico)
  (cond
   ((and (modulep! :completion vertico)
         (assoc 'orderless completion-styles-alist))
    ;; if orderless doesn't find anything, fall back to fuzzy search
    (let ((maybe-fussy (when (modulep! :completion fuzzy) '(fussy))))
      (setq completion-styles `(orderless ,@maybe-fussy basic)) ;akn/emacs22-if-not-minibuffer))
      (setf (alist-get `imenu completion-category-overrides) `((styles akn/orderless-without-initialism orderless ,@maybe-fussy basic)))
      (setf (alist-get `consult-grep completion-category-overrides) `((styles akn/orderless-without-initialism basic)))
      (setf (alist-get `consult-location completion-category-overrides) `((styles akn/orderless-without-initialism basic)))
      (akn/pushnew completion-category-overrides
        ;; `(lsp-capf         (styles orderless ,@maybe-fussy basic)) ;doom`s default
        `(imenu             (styles akn/orderless-without-initialism orderless ,@maybe-fussy basic))
        `(file              (styles +vertico-basic-remote akn/orderless-without-prefix-dispatcher-or-initialism ,@maybe-fussy partial-completion))
        `(bookmark          (styles +vertico-basic-remote akn/orderless-without-prefix-dispatcher ,@maybe-fussy partial-completion))
        `(consult-location  (styles akn/orderless-without-initialism ,@maybe-fussy basic))
        `(consult-grep      (styles akn/orderless-without-initialism ,@maybe-fussy basic))
        ;; Override the defaults in completion-category-defaults
        `(racket-identifier (styles ,@completion-styles))
        `(racket-module     (styles ,@completion-styles))
        `(email             (styles ,@completion-styles)))))
   ((modulep! :completion fussy)
    (setq completion-styles '(fussy basic)))
   (t
    (setq completion-styles '(basic substring partial-completion initials flex)))))

(add-to-list 'completion-styles-alist
             `(akn/emacs22-if-not-minibuffer
               ,(akn/defun akn/emacs22-if-not-minibuffer-try-completion (&rest args)
                  (unless (derived-mode-p 'minibuffer-mode)
                    (apply #'completion-emacs22-try-completion args)))
               ,(akn/defun akn/emacs22-if-not-minibuffer-all-completions (&rest args)
                  (unless (derived-mode-p 'minibuffer-mode)
                    (apply #'completion-emacs22-all-completions args)))
               "Like emacs22, except only applies if we're not in the minibuffer."))
(when (modulep! :completion vertico)
  (add-to-list
   'completion-styles-alist
   '(+vertico-basic-remote
     +vertico-basic-remote-try-completion
     +vertico-basic-remote-all-completions
     "Use basic completion on remote files only")))

;;; orderless

(use-package! orderless
  :init
  (let ((styles '((akn/orderless-without-initialism        (orderless-matching-styles '(orderless-literal orderless-regexp)))
                  ;; (akn/orderless-with-annotation          (orderless-matching-styles '(orderless-literal orderless-regexp orderless-initialism orderless-annotation)))
                  ;; (akn/orderless-with-flex                (orderless-matching-styles '(orderless-literal orderless-regexp orderless-initialism orderless-flex)))
                  ;; (akn/orderless-with-flex-and-annotation (orderless-matching-styles '(orderless-literal orderless-regexp orderless-initialism orderless-flex orderless-annotation)))
                  ;; (akn/orderless-just-annotation          (orderless-matching-styles '(orderless-annotation)))
                  (akn/orderless-without-prefix-dispatcher (orderless-style-dispatchers (remq #'akn/prefixes-for-separators orderless-style-dispatchers)))
                  (akn/orderless-without-prefix-dispatcher-or-initialism
                   (orderless-style-dispatchers (remq #'akn/prefixes-for-separators orderless-style-dispatchers))
                   (orderless-matching-styles '(orderless-literal orderless-regexp))))))
    (dolist (style styles)
      (let* ((style-name (car style))
             (style-try-completion  (akn/symbol-format "%s-try-completion"  style-name))
             (style-all-completions (akn/symbol-format "%s-all-completions" style-name)))
        ;; register the completion style
        (add-to-list 'completion-styles-alist (list style-name style-try-completion style-all-completions nil))
        ;; autoload the completion style
        (when (not (fboundp style-try-completion))  (autoload style-try-completion  "orderless"))
        (when (not (fboundp style-all-completions)) (autoload style-all-completions "orderless"))))
    (after! orderless
      (dolist (style styles)
        ;; actually define the completion style
        (eval `(orderless-define-completion-style ,(car style)
                 ,@(cdr style))
              t))))

  :config
  ;; https://github.com/oantolin/orderless#component-matching-styles
  (setopt orderless-matching-styles (list #'orderless-literal
                                          #'orderless-regexp
                                          #'orderless-initialism))

  ;; add a space after point (to mimic substring completion style)
  (defadvice! akn/completion-add-space-after-point-a (args)
    :filter-args #'orderless-try-completion
    :filter-args #'orderless-all-completions
    (cl-destructuring-bind (string table pred point) args
      (list (if (and (stringp string)
                     (numberp point)
                     (< 1 point (length string))
                     (not (memq (aref string (- point 1))
                                '(?^)))
                     (not (string-match-p (rx (or (seq (any "!%`=~") (* (not space)) eos)
                                                  (seq (any "^") eos)
                                                  (seq "\\" (any "(" "|"))
                                                  (seq "[" (* (not "]")) eos)))
                                          (substring string 0 point))))
                (concat (substring string 0 point)
                        " "
                        (substring string point))
              string)
            table
            pred
            point)))

  ;; https://old.reddit.com/r/emacs/comments/11lyg9k/have_an_emacs_completion_setup_that_works_really/jbf5mqw/
  ;; "For `propertized-buffer-identification', I'd definitely type something
  ;; like `pr-b-id'. That will match with either the `partial-completion'
  ;; completion style or the `orderless-prefixes' matching style in orderless.
  ;; In my personal orderless configuration I have a style dispatcher that will
  ;; use `orderless-prefixes' automatically if a component has hyphens."
  ;; https://github.com/oantolin/emacs-config/blob/a80c3b6a4c7e0fa87254a0c148fe7f9b2976edd1/init.el#L405-L415
  (defun akn/prefixes-for-separators (pattern _index _total)
    (when (string-match-p (rx bol
                              (* (not (any "*+[\\]^"))) ; try to exclude regexps (https://old.reddit.com/r/emacs/comments/11lyg9k/have_an_emacs_completion_setup_that_works_really/jca4e53/)
                              (any "-_") ; /.
                              (* (not (any "$*+[\\]")))
                              eol)
                          pattern)
      (cons (list #'orderless-prefixes #'orderless-regexp) pattern)))
  (add-to-list 'orderless-style-dispatchers #'akn/prefixes-for-separators t)

  (add-to-list 'orderless-style-dispatchers #'orderless-kwd-dispatch))

(defun akn/should-tab-definitely-indent-p ()
  (and (not (use-region-p))
       (string-match-p (rx bol (* blank) eos)
                       (buffer-substring (pos-bol) (point)))))

(let ((tab-cmd (akn/cmds! (akn/should-tab-definitely-indent-p)
                          (akn/cmds! (derived-mode-p 'org-mode) #'org-metaright #'evil-shift-right-line)))
      (stab-cmd (akn/cmds! (derived-mode-p 'org-mode) #'org-metaleft #'evil-shift-left-line)))
  (map! :i "TAB"       tab-cmd
        :i "<tab>"     tab-cmd
        :i "<backtab>" stab-cmd
        :i "S-<tab>"   stab-cmd
        :i "S-TAB"     stab-cmd))

;;; corfu

(after! corfu
  (setopt +corfu-want-ret-to-confirm t ;akn/should-tab-cycle-candidates
          corfu-preselect (if akn/should-tab-cycle-candidates 'prompt t))

  ;; (when (not akn/should-tab-cycle-candidates)
  ;;   (setq-hook! 'minibuffer-mode-hook
  ;;     +corfu-want-ret-to-confirm nil))

  (map! (:map corfu-map
         ;; when inside popup
         :gie "<tab>"     (akn/cmds! akn/should-tab-cycle-candidates #'corfu-next     #'corfu-complete)
         :gie "TAB"       (akn/cmds! akn/should-tab-cycle-candidates #'corfu-next     #'corfu-complete)
         :gie "<backtab>" (akn/cmds! akn/should-tab-cycle-candidates #'corfu-previous)
         :gie "S-TAB"     (akn/cmds! akn/should-tab-cycle-candidates #'corfu-previous)
         :gie "S-<tab>"   (akn/cmds! akn/should-tab-cycle-candidates #'corfu-previous)
         :i "C-SPC" #'corfu-insert-separator
         :gie "<down>" #'corfu-next
         :gie "<up>" #'corfu-previous
         :gie "C-j" #'corfu-next
         :gie "C-k" #'corfu-previous
         :gie "C-n" #'corfu-next
         :gie "C-p" #'corfu-previous)
        (:map corfu-mode-map
         ;; when corfu-mode is on
         :nv "C-SPC" nil)
        :i "C-S-SPC" #'set-mark-command
        :i "C-@"     #'set-mark-command))
(setq-default tab-always-indent t)
(add-hook 'corfu-mode-hook #'akn/corfu-tab-stuff-h)
(defun akn/corfu-tab-stuff-h ()
  (if corfu-mode
      (unless (derived-mode-p 'org-mode)
        (setq-local tab-always-indent 'complete))
    (when (eq tab-always-indent 'complete)
      (kill-local-variable 'tab-always-indent))))

;; (use-package! corfu-mouse
;;   :ghook 'corfu-mode-hook)

;;;; disabling corfu

;; TODO: PR/issue: +corfu-inhibit-auto-functions doesn't work?
(after! corfu
  (define-advice corfu-auto--complete-deferred (:before-while (&rest _) akn/+corfu-inhibit-auto-functions-a)
    (not (run-hook-with-args-until-success '+corfu-inhibit-auto-functions))))

(define-minor-mode akn/corfu-auto-disabled-mode
  "Disable corfu-auto."
  :group 'akn
  (if akn/corfu-auto-disabled-mode
      (remove-hook 'post-command-hook #'corfu-auto--post-command 'local)
    (when (bound-and-true-p corfu-auto)
      (add-hook 'post-command-hook #'corfu-auto--post-command nil 'local))))
(when (modulep! :completion corfu)
  (akn/pushnew +corfu-inhibit-auto-functions
    (lambda () akn/corfu-auto-disabled-mode)
    (lambda () (and (derived-mode-p 'org-mode) (org-at-table-p)))
    (lambda () (and (fboundp 'yas-active-snippets) (yas-active-snippets)))))
(add-hook! 'corfu-mode-hook :depth 95
  (defun akn/corfu--check-auto-disabled-h ()
    (if akn/corfu-auto-disabled-mode
        (remove-hook 'post-command-hook #'corfu-auto--post-command 'local))))

(add-hook! '(text-mode-hook org-mode-hook markdown-mode-hook mediawiki-mode-hook)
           #'akn/corfu-auto-disabled-mode)

;;; sorting

(map! :map vertico-map
      "M-S" #'akn/cycle-between-sort-functions)

;; https://github.com/minad/vertico/wiki#toggle-sorting-functions
(defun akn/cycle-between-sort-functions ()
  (interactive)
  (let* ((category (compat-call completion-metadata-get
                                (completion-metadata (buffer-substring-no-properties
                                                      (minibuffer-prompt-end)
                                                      (max (minibuffer-prompt-end) (point)))
                                                     minibuffer-completion-table
                                                     minibuffer-completion-predicate)
                                'category))
         (funcs-cycle (if (eq category 'file)
                          (list #'akn/vertico-sort-directories-first-alpha
                                #'vertico-sort-length-alpha
                                #'vertico-sort-history-length-alpha)
                        (list #'vertico-sort-alpha
                              #'vertico-sort-length-alpha
                              #'vertico-sort-history-length-alpha
                              vertico-sort-function)))
         (funcs-cycle (akn/-> funcs-cycle nreverse seq-uniq nreverse))
         (current-func (or vertico-sort-override-function vertico-sort-function))
         (current-pos (or (seq-position funcs-cycle current-func) -1))
         (new-pos (mod (1+ current-pos) (length funcs-cycle)))
         (new-func (seq-elt funcs-cycle new-pos)))
    (message "%s" new-func)
    (setq-local vertico-sort-override-function new-func))
  (setq vertico--input t)
  (vertico--update))

;; https://github.com/minad/vertico/wiki#customize-sorting-based-on-completion-category
(after! vertico-multiform
  (dolist (cmd (list
                #'find-file))
                ;; #'find-file-read-only
                ;; #'find-file-other-tab #'find-file-read-only-other-tab
                ;; #'find-file-other-frame #'find-file-read-only-other-frame
                ;; #'find-file-other-window #'find-file-read-only-other-window
                ;; #'find-file-existing #'find-file-literally))
    (setf (alist-get cmd vertico-multiform-commands)
          `((vertico-sort-override-function . ,#'akn/vertico-sort-directories-first-alpha)))))

(defun akn/vertico-sort-directories-first-alpha (list)
  "Sort directories before files in LIST."
  (setq list (vertico-sort-alpha list))
  (nconc (cl-loop for x in list if (string-suffix-p "/" x) collect x)
         (cl-loop for x in list if (not (string-suffix-p "/" x)) collect x)))

;;; abbrev-mode
;; mainly for tempel-abbrev-mode
(add-hook! '(java-mode-hook java-ts-mode-hook
             sh-base-mode-hook)
             ;; mediawiki-mode-hook)
           #'abbrev-mode)


(define-advice self-insert-command (:around (fn &rest args) akn/no-abbrev-sometimes-a)
  "Only allow abbrev expansion if the last command was `self-insert-command'.

Also disable abbrev expansions temporarily after undo or when shift-translated.
If I just undid an abbrev expansion, then I press the key again, I
probably don't want the abbrev expansion to be done this time. Also,
if I press shift-SPC, I don't want the abbrev to expand."
  (if (and abbrev-mode
           (or
            this-command-keys-shift-translated
            ;; Experimental: only expand abbrevs if the last command was self-insert-command
            (not (eq last-command #'self-insert-command))))
                     ;; (eq last-command (command-remapping 'self-insert-command))))))
            ;; (and (fboundp 'undo--last-change-was-undo-p)
            ;;      (undo--last-change-was-undo-p buffer-undo-list))))
      (let (abbrev-mode)
        (apply fn args))
    (apply fn args)))
;; Another possible way to do the same thing:
;; (map! [remap self-insert-command]
;;       (akn/cmds! (and abbrev-mode
;;                       (or this-command-keys-shift-translated
;;                           (and (fboundp 'undo--last-change-was-undo-p)
;;                                (undo--last-change-was-undo-p buffer-undo-list))))
;;                  #'akn/self-insert-command-no-abbrev))
;; (defun akn/self-insert-command-no-abbrev ()
;;   (interactive)
;;   (let (abbrev-mode)
;;     (unwind-protect
;;         (call-interactively #'self-insert-command)
;;       (setq this-command #'self-insert-command))))

;;; file-local variables

;; Local Variables:
;; byte-compile-warnings: (not free-vars noruntime unresolved make-local)
;; End:
