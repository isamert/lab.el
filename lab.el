;;; lab.el --- An interface for GitLab -*- lexical-binding: t; -*-

;; Copyright (C) 2023-2025 Isa Mert Gurbuz

;; Author: Isa Mert Gurbuz <isamertgurbuz@gmail.com>
;; Version: 3.10.0
;; Homepage: https://github.com/isamert/lab.el
;; License: GPL-3.0-or-later
;; Package-Requires: ((emacs "27.1") (request "0.3.2") (s "1.10.0") (f "0.20.0") (compat "29.1.4.4") (promise "1.1") (async-await "1.1"))

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; lab.el is an Emacs package that provides a simple integration with
;; GitLab (managed or self-hosted).
;;
;; Provides you easier access to some GitLab functionality regarding to:
;; - Projects :: search, list, open, clone, list MRs...
;; - Merge Requests :: list, open, create, rebase, list pipelines...
;; - Pipelines :: list, open, retry, cancel, delete, watch status...
;; - Jobs :: list, open, retry, cancel, delete, show logs/traces...
;;
;; lab.el also provides you `lab-request' function which you can use
;; to do GitLab API calls easily.

;;; Code:

(require 'compat)
(require 's)
(require 'pp)
(require 'vc)
(require 'f)
(require 'vc-git)
(require 'request)
(require 'url-util)
(require 'ansi-color)
(require 'async-await)
(require 'promise)
(require 'auth-source)
(require 'vtable)
(require 'cl-seq)

;;;; Customization:

(defgroup lab nil
  "An interface for GitLab."
  :group 'tools
  :prefix "lab-")

(declare-function markdown-mode "markdown-mode")
(declare-function markdown-ts-mode "markdown-ts-mode")

(defcustom lab-input-mode
  (cond
   ((>= emacs-major-version 31) #'markdown-ts-mode)
   ((require 'markdown-mode nil t) #'markdown-mode)
   (t #'text-mode))
  "Major mode used for Markdown text entered through Lab prompts and
shown in merge-request overview source blocks.

By default, use `markdown-ts-mode' in Emacs 31 and later.  On earlier
Emacs versions, use `markdown-mode' when available and `text-mode'
otherwise."
  :type 'function
  :group 'lab)

(defun lab--input-mode-src-block-language ()
  "Return the Org source-block language for `lab-input-mode'."
  (string-remove-suffix "-mode" (symbol-name lab-input-mode)))

(defcustom lab-token
  nil
  "GitLab API authentication token.

If nil, the token is retrieved from `auth-sources' using `lab-host'
as the lookup key.  Otherwise, this value is used directly as the
authentication token.  See the README for more details.

Also see `lab-config' for working with multiple GitLab instances.
This variable need not be set if you intend to use multiple hosts."
  :type 'string
  :group 'lab)

(defcustom lab-host
  "https://gitlab.com"
  "GitLab host, like `https://gitlab.mycompany.com'.

Also see `lab-config' for working with multiple GitLab instances.
This variable need not be set if you intend to use multiple hosts."
  :type 'string
  :group 'lab)

(defcustom lab-config
  nil
  "List of GitLab host configurations for multiple hosts support.

Each item is a plist in the form of:
  (:host \"https://gitlab.com\" :token \"...\" :group \"my\")

:token is optional; if omitted, token is looked up via auth-source.
:group is also optional, see `lab-group' for details.

Example:
  (setq lab-config
        \\='((:host \"https://gitlab.com\"
           :token \"...\")
          (:host \"https://gitlab.mycompany.com\"
           :group \"mytribe\")))

Also see `lab-host', `lab-token', `lab-group' if you are not interested
in using multiple hosts.

If :token is not provided, the authentication token is looked up
from `auth-sources' using the value of :host as the key.
Otherwise, the given value is used directly as the token.
See the README for more details."
  :type 'string
  :group 'lab)

(defcustom lab-group
  nil
  "The GitLab group you mostly work on.
Required only for functions containing `-group-' phrase.

Also see `lab-config' for working with multiple GitLab instances.
This variable need not be set if you intend to use multiple hosts."
  :type 'string
  :group 'lab)

(defcustom lab-after-merge-requests-create-functions
  '()
  "Functions to run after an MR is created."
  :type 'hook
  :group 'lab)

(defcustom lab-after-merge-request-mark-ready-functions
  '()
  "Functions to run after an MR is marked ready."
  :type 'hook
  :group 'lab)

(defcustom lab-after-git-clone-functions
  '()
  "Functions to run after a repository is cloned.
The `default-directory' will be the project's directory while calling
these functions.  These functions are not called after cloning projects
with `lab-clone-bulk', see `lab-after-clone-bulk-functions' for that."
  :type 'hook
  :group 'lab)

(defcustom lab-after-clone-bulk-functions '()
  "Functions to run after `lab-clone-bulk' finishes.
For example, this might be a good place to re-scan your project list.
Functions are called without any arguments.  Also see:
`lab-after-git-clone-functions'."
  :group 'lab
  :type 'hook)

(defcustom lab-browse-url-fn
  #'browse-url
  "Function to open external links."
  :type 'function
  :group 'lab)

(defcustom lab-projects-directory
  (expand-file-name "~")
  "Default place where local projects are stored."
  :type 'directory
  :group 'lab)

(defcustom lab-result-count
  20
  "Total result count for `lab-list-X' functions.
Can't be higher than `lab--max-per-page-result-count'."
  :type 'integer
  :group 'lab)

(defcustom lab-should-open-pipeline-on-manual-action?
  nil
  "Should pipeline web page automatically be opened if it requires a manual action?"
  :type 'boolean
  :group 'lab)

(defcustom lab-clone-method
  'ssh
  "Prefered for cloning repositories into your local."
  :type '(choice (const :tag "SSH" ssh)
                 (const :tag "HTTPS" https))
  :group 'lab)

(defcustom lab-action-handler
  'read-multiple-choice
  "Default action handler.
`lab' uses the given function for listing possible actions on a
selection."
  :type '(choice (const :tag "completing-read" completing-read)
                 (const :tag "read-multiple-choice" read-multiple-choice))
  :group 'lab)

(defcustom lab-main-branch-name
  '("main" "master")
  "Default main branch name used in your projects, like \"main\", \"master\" etc.
It also can be a list, like \\='(\"main\" \"master\") (which is the default).
 Mostly used for convenience-related stuff."
  :type 'string
  :group 'lab)

(defcustom lab-default-merge-request-create-options
  (list
   ;; Premium feature:
   ;; :approvals_before_merge t
   ;; My broke-ass yaml parser does not support arrays right now, so:
   ;; :labels '()
   :squash "false"
   :allow_collaboration t
   :remove_source_branch t)
  "Default options used while creating a merge request."
  :group 'lab
  :type 'sexp)

(defcustom lab-pipeline-watcher-initial-delay
  30
  "Initial delay before starting to watch pipelines.
Pipelines do not start immediately after a push, it may take a
while for them to come online.  This delay is used in functions
`lab-watch-pipeline-for-*' so that you can use these functions as
hooks without worrying about lags.  Value is in seconds."
  :type 'number
  :group 'lab)

(defcustom lab-pipeline-watcher-debounce-time 30
  "Pipeline status is checked by polling.
This is the duration between calls, in seconds."
  :type 'number
  :group 'lab)

(defcustom lab-pipeline-automatically-watch-after-retry t
  "Whether to start watching pipeline after retrying a pipeline job."
  :type 'number
  :group 'lab)

(defcustom lab-pull-bulk-switch-to-main nil
  "Whether to switch to main branch before pulling in `lab-pull-bulk'.
If set to a non-nil value, then switch to the main branch of the
repository and then pull project.  See `lab-main-branch-name' to
learn how the \"main\" branch is determined."
  :group 'lab
  :type 'boolean)

(defcustom lab-use-consult-if-possible t
  "Use `consult' for some flows, like project search.
Setting this variable to t does not affect anything if you
haven't installed consult."
  :group 'lab
  :type 'boolean)

(defcustom lab-add-comment-hook '(lab-merge-request-diff-mode-update-header)
  "Hooks to run after adding a comment.
Called with the comment object, `lab--comment', might be nil in certain cases."
  :group 'lab
  :type 'hook)

(defcustom lab-delete-comment-hook '(lab-merge-request-diff-mode-update-header)
  "Hooks to run after deleting a comment.
Called with the comment object, `lab--comment', might be nil in certain cases."
  :group 'lab
  :type 'hook)

(defcustom lab-delete-thread-hook '(lab-merge-request-diff-mode-update-header)
  "Hooks to run after removing a comment.
Called with the comment overlay, might be nil in certain cases."
  :group 'lab
  :type 'hook)

(defcustom lab-send-review-hook '(lab-merge-request-diff-mode-update-header)
  "Hooks to run after sending the review."
  :group 'lab
  :type 'hook)

(defcustom lab-open-merge-request-diff-hook '(lab-merge-request-diff-mode-update-header)
  "Hooks to run after opening the merge request diff.
The hook is called on the diff buffer, while it's empty with the following:

  (funcall fn :mr mr :diffs diffs :threads threads :versions versions)

For example, to switch to a project before opening the diff—ensuring
that jumping to files from the diff buffer works—you can do the
following:

  (add-hook
   \\='lab-open-merge-request-diff-hook
   (lambda (&rest _)
     (cd (funcall project-prompter))))

This lets you manually select a project using project.el and changes the
`default-directory' of the diff buffer to the selected project's
directory."
  :group 'lab
  :type 'hook)

(defcustom lab-jump-to-thread-hook '(lab--reveal-thread)
  "Hooks that runs after jumping to a thread programatically.
In practice, this means they are called after calling
`lab-forward-merge-request-thread' or
`lab-backward-merge-request-thread' functions.

For example, if you want to automatically center the screen to the
thread, you can do the following:

  (add-hook \\='lab-jump-to-thread-hook (lambda () (recenter)))"
  :group 'lab
  :type 'hook)

(defcustom lab-merge-request-diff-autofill-comments t
  "Non-nil means automatically autofill comments in merge request diffs.
When enabled, comments in diffs of merge requests are automatically
wrapped at `lab-merge-request-diff-spacer-length' (instead of
`fill-column') while displaying.  This prevents awkward formatting in
very long comments."
  :type 'boolean
  :group 'lab)

(defcustom lab-merge-request-diff-spacer-length (+ 15 fill-column)
  "The length of the spacer used in the lab merge request diff.
This value determines how many characters wide the spacer is in the
diff display."
  :type 'number
  :group 'lab)

(defface lab-mention-face
  '((t :inherit font-lock-constant-face :weight bold))
  "Face for known GitLab project member `@username' mentions."
  :group 'lab)

(defface lab-mention-unknown-face
  '((t :inherit shadow :underline t))
  "Face for `@username' mentions not matching a known GitLab project member."
  :group 'lab)

;;;; Internal variables/constants:

(defvar lab--inspect-buffer-name "*lab inspect*"
  "Buffer name for showing pretty printed results.")

(defvar lab--action-selection-title "Action: "
  "The text displayed on action selection menus.")

(defconst lab--max-per-page-result-count 100
  "This is the hard limit set by GitLab.")

(defconst lab--regex-yaml-metadata-border
  "\\(-\\{3\\}\\)$"
  "Regular expression for matching YAML metadata.")

(defconst lab--diff-buffer-name "*lab-diff*")

(defconst lab--git-clone-buffer-name "*lab-clone*")

(defconst lab--pull-bulk-buffer "*lab-pull-bulk*")

(defvar lab--interrupt nil)

(defconst lab--trigger-pipeline-user-input-helper-text
  "# Specify variable values to be used in this run.
# Each line should contain a variable assignment like:
#   SOME_VAR=true
#
# Comments lines like this are skipped.
")

(defconst lab--promise-timeout 10)

(defvar lab--user-input-history (make-hash-table :test #'equal)
  "History for user inputs.")

(defvar lab--current-config nil)

(defvar lab--watched-pipelines (make-hash-table :test #'equal))

;; Merge request related variables

(defvar lab-merge-request-history nil)
(defvar-local lab--merge-request-versions nil)
(defvar-local lab--merge-request-threads nil)
(defvar-local lab--merge-request nil)
(defvar-local lab--merge-request-diffs nil)
(defvar-local lab--pending-comment-count 0)
(defvar-local lab--sent-comment-count 0)
(defvar-local lab--current-user nil)
(defvar-local lab--merge-request-url nil)

;;;; Public variables & utilities

;;;###autoload
(defvar lab-map
  (let ((map (make-sparse-keymap)))
    (define-key map "c" #'lab-git-clone)

    (define-key map "pl" #'lab-act-on-last-failed-pipeline-job)
    (define-key map "pp" #'lab-list-project-pipelines)
    (define-key map "pg" #'lab-list-all-group-projects)
    (define-key map "po" #'lab-list-all-owned-projects)

    (define-key map "wp" #'lab-watch-pipeline)
    (define-key map "wc" #'lab-watch-pipeline-for-last-commit)

    (define-key map "mc" #'lab-create-merge-request)
    (define-key map "mm" #'lab-list-my-merge-requests)
    (define-key map "mr" #'lab-list-review-merge-requests)
    (define-key map "mg" #'lab-list-group-merge-requests)
    (define-key map "mb" #'lab-list-branch-merge-requests)
    (define-key map "mp" #'lab-list-project-merge-requests)
    map)
  "Keymap for commonly used interactive lab functions.
It is not bound to any key by default.  You can bind this keymap
to a key, like following:

  (bind-key \"C-x l\" lab-map)

...and now you can do `C-x l m m' to list your open merge requests,
for example.  Do \\[execute-extended-command] `describe-keymap'
lab-map to list all actions in this keymap.")

(defun lab-interrupt ()
  "Interrupt currently long-running `lab' process."
  (interactive)
  (setq lab--interrupt t))

;;;; Elisp helpers:

(defun lab-last-item (list)
  "Return the last item of LIST."
  (car (last list)))

;; Taken from transient.el
(defun lab--plist-to-alist (plist)
  (let (alist)
    (while plist
      (push (cons (let* ((symbol (pop plist))
                         (name (symbol-name symbol)))
                    (if (eq (aref name 0) ?:)
                        (intern (substring name 1))
                      symbol))
                  (pop plist))
            alist))
    (nreverse alist)))

(defun lab--inspect-obj (obj)
  "Inspect the given elisp OBJ."
  (get-buffer-create lab--inspect-buffer-name)
  (let ((print-length nil)
        (print-level nil))
    (pp-display-expression obj lab--inspect-buffer-name))
  (unless (get-buffer-window lab--inspect-buffer-name)
    (switch-to-buffer-other-window lab--inspect-buffer-name)))

(defun lab--length= (lst it)
  (= (length lst) it))

(defun lab--alist-path-get (path alist)
  "Get the value associated with a specific PATH in ALIST.

>> (let ((alist `((a . ((b . ((c . d)))))))
         (path `(a b c)))
    (lab--alist-path-get path alist))
=> d"
  (if (eq (length path) 1)
      (alist-get (car path) alist)
    (lab--alist-path-get (seq-drop path 1) (alist-get (car path) alist))))

;;;; Utilities:

;; The discussion made here[1] was quite helpful for implementing the following functionality.
;; [1]: https://github.com/oantolin/embark/issues/495

(cl-defun lab--completing-read-object (prompt objects &key (formatter #'identity) category predicate require-match initial-input hist def inherit-input-method (sort? t))
  "`completing-read' with formatter and sort control.
Applies FORMATTER to every object in OBJECTS and propertizes
candidates with the actual object so that they can be retrieved
later by embark actions.  Also adds category metadata to each
candidate, if given.  PROMPT passed to `completing-read' as is."
  (let* ((object-table
          (make-hash-table :test 'equal :size (length objects)))
         (object-strings
          (mapcar
           (lambda (object)
             (let ((formatted-object (funcall formatter object)))
               (puthash formatted-object object object-table)
               (propertize formatted-object 'lab--completing-read-object object)))
           objects))
         (selected
          (completing-read
           prompt
           (lambda (string predicate action)
             (if (eq action 'metadata)
                 `(metadata
                   ,(when category (cons 'category category))
                   ,@(unless sort?
                       '((display-sort-function . identity)
                         (cycle-sort-function . identity))))
               (complete-with-action
                action object-strings string predicate)))
           predicate require-match initial-input hist def inherit-input-method)))
    (gethash selected object-table selected)))

(cl-defun lab--user-input
    (&key
     (mode #'fundemental-mode)
     (init "")
     (buffer-name "*lab-input*")
     (on-start #'ignore)
     on-accept
     (on-reject  #'ignore)
     history-key
     parser)
  "Prompt the user for input in a new buffer with customizable options.
Keyword arguments:
- MODE - the major mode to use for the new buffer.
- INIT - initial text to display in the buffer.
- BUFFER-NAME - name of the new buffer to create.
- ON-START - no-arg function to run before the user input prompt is displayed.
- ON-ACCEPT - function to run when the user accepts the input.
- ON-REJECT - no-arg function to run when the user rejects the input
- PARSER - an function to parse user input before passing to on-accept function
- HISTORY-KEY - key used to store and retrieve input history in the variable
  `lab--user-input-history'

The prompt provides instructions for the user to accept or reject
input.  When the user accepts the input, the on-accept function
is called with the input and parser result if given, and the
buffer is killed.  When the user rejects the input, the on-reject
function is called if given and the buffer is simply killed."
  (let* ((source-buffer (current-buffer))
         (project-id (lab--mention-project-id))
         (config (ignore-errors (lab--current-config)))
         (buffer (get-buffer-create buffer-name))
         (success-handler (lambda ()
                            (interactive)
                            (let ((parser-result (when parser
                                                   (with-current-buffer buffer
                                                     (funcall parser))))
                                  (result (substring-no-properties (buffer-string))))
                              (kill-buffer buffer)
                              (when history-key
                                (puthash history-key result lab--user-input-history))
                              (with-current-buffer source-buffer
                                (if parser
                                    (funcall on-accept result parser-result)
                                  (funcall on-accept result))))))
         (reject-handler (lambda ()
                           (interactive)
                           (kill-buffer buffer)
                           (when on-reject
                             (funcall on-reject)))))
    (with-current-buffer buffer
      (funcall mode)
      (use-local-map (copy-keymap (current-local-map)))
      (local-set-key (kbd "C-c C-c") success-handler)
      (local-set-key (kbd "C-c C-k") reject-handler)
      (setq header-line-format "Hit `C-c C-c' to save `C-c C-k' to reject.")
      (if history-key
          (insert (gethash history-key lab--user-input-history init))
        (insert init))
      (funcall on-start)
      (when (and project-id (eq mode lab-input-mode))
        (lab--enable-mentions project-id 'capf config))
      (switch-to-buffer-other-window buffer))))

(defun lab--extract-object-from-target (type target)
  (cons type (or (get-text-property 0 'lab--completing-read-object target) target)))

(defvar embark-keymap-alist)
(defvar embark-transformer-alist)
(defvar embark-general-map)
(cl-defmacro lab--define-actions-for (category &key formatter keymap sort?)
  (declare (indent 1))
  (let ((lab--generate-action-name
         (lambda (category name &optional public?)
           (intern (format "lab%s%s-%s" (if public? "-" "--") category (s-replace " " "-" (downcase name))))))
        (lab-keymap-full-name (intern (format "lab--embark-keymap-for-%s" category)))
        (lab-category-full-name (intern (format "lab-%s" category))))
    `(progn
       ;; Generate non-interactive action definitions for this
       ;; category (simple defuns). When user selects an action, one
       ;; of these functions are dispatched. These are non-interactive
       ;; because embark does not support passing objects to actions
       ;; if they are interactive.
       ,@(mapcar
          (lambda (keydef)
            (let ((action (seq-subseq keydef 2))
                  (name (nth 1 keydef)))
              (when (listp action)
                `(defun ,(funcall lab--generate-action-name category name) (it)
                   (let-alist it
                     ,@action)))))
          keymap)

       ;; Define embark keymap and add it to `embark-keymap-alist.'
       ;; This uses the functions generated above.
       (with-eval-after-load 'embark
         (defvar-keymap ,lab-keymap-full-name
           :doc ,(format "Actions for %s" lab-category-full-name)
           :parent embark-general-map
           ;; Define the first binding as the default action
           "RET" #',(funcall lab--generate-action-name category (nth 1 (car keymap)))
           ,@(apply
              #'append
              (mapcar
               (lambda (keydef)
                 `(,(char-to-string (nth 0 keydef)) #',(funcall lab--generate-action-name category (nth 1 keydef))))
               keymap)))

         (add-to-list 'embark-keymap-alist '(,lab-category-full-name . ,lab-keymap-full-name))

         ;; Also define a embark transformer for these actions. That's
         ;; because we want to pass full objects to the actions instead
         ;; of passing selected string. Objects are attached to the
         ;; text-properties by `lab--completing-read-object'
         ;; function. This extractor simply extracts it.
         (setf
          (alist-get ',lab-category-full-name embark-transformer-alist)
          #'lab--extract-object-from-target))

       ;; Generate the `...-act' function which let's user select one
       ;; of the inputs and act on them
       ;; TODO make interactive?
       (cl-defun ,(funcall lab--generate-action-name category "act-on" t) (item)
         (let* ((action (pcase lab-action-handler
                          ('read-multiple-choice
                           (nth 1 (read-multiple-choice
                                   lab--action-selection-title
                                   ',(mapcar
                                      (lambda (keydef)
                                        (let ((name (downcase (nth 1 keydef))))
                                          (list (nth 0 keydef) name)))
                                      keymap))))
                          ('completing-read
                           (completing-read
                            lab--action-selection-title
                            ',(mapcar (lambda (keydef) (nth 1 keydef)) keymap)))))
                (action-fn (funcall ,lab--generate-action-name ',category action)))
           (funcall action-fn item)))

       (cl-defun ,(funcall lab--generate-action-name category "select-and-act-on" t) (items)
         (ignore-error (quit minibuffer-quit)
           (let* ((result (if (eq (length items) 1)
                              (car items)
                            (lab--completing-read-object
                             (format "%s: " (s-titleize (format "%s" ',category)))
                             items
                             :formatter ,formatter
                             :category ',lab-category-full-name
                             :sort? ,sort?))))
             (funcall #',(funcall lab--generate-action-name category "act-on" t) result)))))))

(defvar project-current-inhibit-prompt)
(defvar project-current-directory-override)
(defmacro lab--within-current-project (&rest forms)
  "Let you run FORMS in current projects directory."
  `(let ((default-directory
           (or
            (when (boundp 'project-current-inhibit-prompt)
              project-current-inhibit-prompt)
            (when (boundp 'project-current-directory-override)
              project-current-directory-override)
            default-directory)))
     ,@forms))

(defun lab--path-join (p1 &rest rest)
  "Join P1 and REST into a single path.

>> (lab--path-join \"/home/isa\" \"x/y\" \"z.json\")
=> \"/home/isa/x/y/z.json\"
>> (lab--path-join \"/home/isa/\" \"x/y/\" \"z.json\")
=> \"/home/isa/x/y/z.json\""
  (seq-reduce (lambda (acc it) (concat acc "/" (string-remove-suffix "/" it))) rest (string-remove-suffix "/" p1)))

(defun lab--listify (obj)
  (if (listp obj)
      obj
    (list obj)))

(defvar project-prompter)

;; TODO: Maybe let users customize this? Right now users can only
;; select a project through `project-prompter' but maybe they want to
;; select a project that is not on their local.
(defun lab--read-project-id ()
  "Select a project interactively and return it's project id."
  (let ((default-directory (funcall project-prompter)))
    (lab--project-path)))

(defun lab--read-project-id-interactive-helper ()
  "Return current project id or let user select a project and return its id.
If `current-prefix-arg' is non-nil, force select a project first without
checking current project.  Otherwise check if current project is a real
GitLab project and then if so, return it's project id, else, ask user to
select a project first."
  (if current-prefix-arg
      (lab--read-project-id)
    (if-let* ((project-id (lab--project-path t)))
        project-id
      (lab--read-project-id))))

(defconst lab--text-property-prefix "lab-")

(defun lab--with-text-properties (str &rest props)
  (let ((str-copy (copy-sequence str)))
    (add-text-properties
     0 1
     (seq-mapcat
      #'identity
      (seq-map
       (lambda (prop)
         (cons (intern (concat lab--text-property-prefix
                               (string-trim-left (symbol-name (car prop)) ":")))
               (cdr prop)))
       (seq-partition props 2)))
     str-copy)
    str-copy))

(defun lab--get-text-property (str prop)
  (get-text-property
   0
   (intern (concat lab--text-property-prefix
                   (string-trim-left (symbol-name prop) ":")))
   str))

;;;; Consult integration

(declare-function consult--read "consult")
(declare-function consult--async-pipeline "consult")
(declare-function consult--async-refresh "consult")
(declare-function consult--async-indicator "consult")
(declare-function consult--async-throttle "consult")
(declare-function consult--async-split "consult")

(defun lab--consult-async-generator (request mapper)
  (lambda (next)
    (lambda (action)
      (pcase action
        ((pred stringp)
         (when (not (string-empty-p (string-trim action)))
           (funcall
            request
            action
            (lambda (result)
              (funcall next 'flush)
              (funcall next (funcall mapper result))))))
        (_ (funcall next action))))))

(defun lab--consult-async-wrapper (async)
  (consult--async-pipeline
   (consult--async-split)
   (consult--async-throttle)
   async
   (consult--async-indicator)
   (consult--async-refresh)))

(defun lab--use-consult? ()
  (and lab-use-consult-if-possible (require 'consult nil t)))

;;;; Private git utilities

(defun lab--git (cmd &rest options)
  "Run git CMD with OPTIONS.
This returns a promise.  When the git CMD fails, the promise is
rejected otherwise resolved value contains the output of the git
CMD."
  (promise-new
   (lambda (resolve reject)
     (let* ((pname (format "*lab-git-%s*" cmd))
            (proc (apply #'start-process pname nil "git" "--no-pager" cmd options))
            (output ""))
       (set-process-filter
        proc
        (lambda (_process out)
          (setq output (concat output out))))
       (set-process-sentinel
        proc
        (lambda (p _e)
          (if (= 0 (process-exit-status p))
              (funcall resolve (string-trim output))
            (funcall reject (string-trim output)))))))))

(async-defun lab--pull-bulk-single (repository)
  "Do a git pull in the REPOSITORY.
This is specifically designed for `lab-pull-bulk' and have no
other uses."
  (condition-case reason
      (let* ((default-directory repository)
             (current-branch (await (lab-git-current-branch-async)))
             (main-branch (await (lab--find-main-branch-async)))
             (needs-checkout? (not (equal current-branch main-branch))))
        (await (lab--git "stash"))
        (when (and lab-pull-bulk-switch-to-main needs-checkout?)
          (await (lab--git "checkout" main-branch)))
        (list 'success (await (lab--git "pull"))))
    (error
     (list 'error (cadr reason)))))

;;;; Project helpers:

;;;###autoload
(defun lab-all-project-roots (&optional dir)
  "Find every project dir under DIR.
DIR is `lab-projects-directory' by default.

This function simply checks for folders with `.git' under them."
  (thread-last
    (expand-file-name (or dir lab-projects-directory))
    (funcall (lambda (d) (process-lines "fd" "." d "--type" "directory" "--maxdepth" "6" "--absolute-path")))
    (seq-filter #'lab-git-dir?)
    (seq-map #'expand-file-name)))

;;;; Git helpers:

;;;###autoload
(defun lab-git-current-branch ()
  "Return current branch's name."
  (car (process-lines "git" "rev-parse" "--abbrev-ref" "HEAD")))

;;;###autoload
(defun lab-git-current-branch-async ()
  "Return current branch's name."
  (lab--git "rev-parse" "--abbrev-ref" "HEAD"))

;;;###autoload
(defun lab-git-branches ()
  "Return local branch names for the current repository."
  (process-lines "git" "branch" "--format=%(refname:short)"))

;;;###autoload (autoload 'lab-git-branches-async "lab")
(async-defun lab-git-branches-async ()
  "Return local branch names for the current repository."
  (s-split "\n" (await (lab--git "branch" "--format=%(refname:short)")) t))

;;;###autoload
(defun lab-git-default-branch ()
  "Return the default branch name of the origin remote, or nil."
  (when-let* ((head (car (ignore-errors
                           (process-lines "git" "rev-parse" "--abbrev-ref" "origin/HEAD")))))
    (s-chop-prefix "origin/" head)))

;;;###autoload (autoload 'lab-git-default-branch-async "lab")
(async-defun lab-git-default-branch-async ()
  "Return the default branch name of the origin remote, or nil."
  (when-let* ((head (ignore-errors (await (lab--git "rev-parse" "--abbrev-ref" "origin/HEAD")))))
    (s-chop-prefix "origin/" head)))

;;;###autoload
(defun lab-git-last-commit-sha ()
  "Return last commits SHA for current project."
  (car (process-lines "git" "rev-parse" "HEAD")))

;;;###autoload
(defun lab-git-get-config (conf)
  "`git config --get CONF' wrapper."
  (s-trim
   (with-temp-buffer
     (call-process "git" nil t nil "config" "--get" conf)
     (buffer-string))))

;;;###autoload
(defun lab-git-remote-homepage ()
  "Generate API base homepage from repository origin remote URL."
  (let ((remote-url (lab-git-get-config "remote.origin.url")))
    (cond
     ((s-contains? "@" remote-url)
      (thread-last
        remote-url
        (s-split "@")
        (nth 1)
        (s-replace-regexp ":[0-9]\*/\*" "/")
        (s-chop-suffix ".git")
        (s-prepend "https://")))
     (t (s-chop-suffix ".git" remote-url)))))

;;;###autoload
(defun lab-git-dir? (dir)
  "Check if DIR is git version controlled directory."
  (file-directory-p (concat dir "/.git")))

;;;; Git helpers (interactive):

;;;###autoload
(defun lab-git-origin-switch-to-ssh ()
  "Switch remote origin address to SSH from HTTPS."
  (interactive)
  (if-let* ((https-origin (lab-git-get-config "remote.origin.url"))
            (it (s-match "https://\\(.*\\)\\.\\(com\\|net\\|org\\)/\\(.*\\)" https-origin))
            (ssh-origin (format "git@%s.%s:%s" (nth 1 it) (nth 2 it) (nth 3 it))))
      (progn
        (call-process "git" nil nil nil "remote" "set-url" "origin" ssh-origin)
        (message "Switched to SSH!"))
    (user-error "Already using SSH method or something is wrong with the current upstream address!")))

;;;###autoload
(cl-defun lab-git-clone (url dir &key shallow callback)
  "Clone URL to DIR.
DIR will be the parent directory of the repo you've just cloned.
You can think this as simple \"git clone URL\" call in DIR.

CALLBACK is called with either t or nil, indicating success
status.

Also see `lab-after-git-clone-functions'."
  (interactive
   (list
    (read-string "URL: ")
    (read-directory-name "Directory to clone in: " lab-projects-directory)))
  (make-directory dir t)
  (let* ((default-directory dir)
         (proc (let ((args (append '("git" "clone" "--quiet")
                                   (when shallow '("--depth=1"))
                                   (list url))))
                 (apply #'start-process
                        "*lab-clone*" lab--git-clone-buffer-name args))))
    (with-current-buffer lab--git-clone-buffer-name
      (goto-char (point-max))
      (insert (format ">> Cloning %s to %s...\n" url dir)))
    (set-process-sentinel
     proc
     (lambda (p _e)
       (if (= 0 (process-exit-status p))
           (let* ((repo-name (file-name-nondirectory (string-trim-right url "\\.git")))
                  (default-directory (concat (string-trim-right dir "/") "/" repo-name)))
             (when callback
               (funcall callback t)
               (with-current-buffer lab--git-clone-buffer-name
                 (goto-char (point-max))
                 (insert (format ">> Cloning %s to %s...Done\n" url dir))))
             (unless callback
               (message "%s is cloned." repo-name)
               (when (and (not (file-exists-p default-directory))
                          (not (eq lab-after-git-clone-functions nil)))
                 (error "Can't find the cloned repository at %s, unable to run hooks" default-directory))
               (seq-each #'funcall lab-after-git-clone-functions)))
         (if callback
             (progn
               (with-current-buffer lab--git-clone-buffer-name
                 (goto-char (point-max))
                 (insert (format ">> Cloning %s to %s...Failed!\n" url dir)))
               (funcall callback nil))
           (message "Cloning %s is failed." url)))))))

(async-defun lab-clone-bulk (gitlab-group root)
  "Clone all repositories of GITLAB-GROUP into ROOT."
  (interactive (list
      (read-string "Enter GitLab group path to clone all projects from: " (lab--current-group))
      (read-directory-name "Path to clone projects in: " lab-projects-directory)))
  (let* ((projects (prog2 (message "Please wait, getting project list...")
                       (await (promise-new
                               (lambda (resolve reject)
                                 (lab-get-all-group-projects
                                  gitlab-group
                                  :on-success (lambda (data) (funcall resolve data))
                                  :on-error (lambda (data) (funcall reject data))))))
                     (message "Please wait, getting project list...Done")))
         (groupped (seq-group-by
                    (lambda (it)
                      (file-exists-p (lab--path-join root (alist-get 'path_with_namespace it))))
                    projects))
         ;; (existing (alist-get t groupped))
         (new (alist-get nil groupped)))
    (message "Found %s projects in total, %s are new." (length projects) (length new))
    (lab--clone-bulk-helper root new)))

(defun lab--clone-bulk-helper (root repositories)
  "Clone all REPOSITORIES to ROOT directory.
REPOSITORIES is a list containing repository alists in the form of

  \\='((path_with_namespace . \"group/subgroup/.../project_name\")
    (ssh_url_to_repo . \"ssh://...\")
    (https_url_to_repo . \"ssh://...\"))

This is typically returned by GitLab API.  Each project is cloned
under \"ROOT/path_with_namespace\", so it replicates the same
project hierarchy in GitLab in your local path ROOT.

If the inferred path for a project already exist in the
filesystem, that project will be simply skipped.

When called interactively, it asks for a path to clone projects
in (also see `lab-projects-directory') and also asks for a GitLab
group path to fetch all projects of (also see `lab-group').

You can interrupt the process by calling \\[lab-interrupt]."
  (if-let* ((current (car repositories)))
      (let* ((path (lab--path-join root (alist-get 'path_with_namespace current)))
             (project-parent (f-dirname path)))
        (when lab--interrupt
          (setq lab--interrupt nil)
          (user-error "Pulling interrupted by user"))
        (if (file-exists-p path)
            (progn
              (message "lab :: Skipping %s as it already exists." path)
              (lab--clone-bulk-helper root (seq-drop repositories 1)))
          (mkdir project-parent t)
          (message "lab :: Cloning %s..." path)
          (lab-git-clone
           (alist-get (lab--clone-url-path-selector) current)
           project-parent
           :callback
           (lambda (success?)
             (message "lab :: Cloning %s...%s" path (if success? "Done" "Failed!"))
             (lab--clone-bulk-helper root (seq-drop repositories 1))))))
    (seq-each #'funcall lab-after-clone-bulk-functions)
    (message "lab :: Cloned all repositories. Check buffer %s for details." lab--git-clone-buffer-name)))

(async-defun lab-pull-bulk (&optional repositories interactive?)
  "Pull all REPOSITORIES.
REPOSITORIES is a list of paths to different repositories.  When
called interactively, it asks you for a path (also see
`lab-projects-directory'), finds all git repositories under that
directory and pulls them using `lab-git-pull'.

See the following variables to control the behavior of pulling:
`lab-pull-bulk-switch-to-main', `lab-main-branch-name'.

You can interrupt the process by calling \\[lab-interrupt]."
  (interactive (list (lab-all-project-roots (read-directory-name "Path: " lab-projects-directory)) t))
  (with-current-buffer (get-buffer-create lab--pull-bulk-buffer)
    (condition-case reason
        (let ((failed '())
              (index 0))
          (erase-buffer)
          (when interactive?
            (switch-to-buffer-other-window (current-buffer)))
          (dolist (repository repositories)
            (insert (format ">> (%s/%s) Pulling %s...\n"
                            (1+ index)
                            (length repositories)
                            (abbreviate-file-name repository)))
            (when lab--interrupt
              (setq lab--interrupt nil)
              (user-error "Pulling interrupted by user"))
            (pcase-let ((`(,status ,output) (await (lab--pull-bulk-single repository))))
              (goto-char (point-max))
              (insert (format "%s\n" (string-trim (or output ""))))
              (insert
               (format
                ">> Exited with %s\n\n"
                (propertize (format "%s" status) 'face
                            `(:weight bold :foreground ,(pcase status
                                                          ('success "green")
                                                          (_ "red"))))))
              (unless (eq status 'success)
                (push repository failed)))
            (setq index (1+ index)))
          (if (seq-empty-p failed)
              (insert ">> Pulled all repositories successfully!")
            (insert "lab was unable to pull the following repositories:\n")
            (dolist (it failed)
              (goto-char (point-max))
              (insert (format "- %s\n" (abbreviate-file-name it))))))
      (error
       (let ((msg (format "Pulling %s with reason: %s"
                          (propertize "failed" 'face '(:foreground "red"))
                          reason)))
         (insert "\n" msg "\n")
         (message msg))))))

;;;; Core:

(defun lab--extract-project-path (remote-url)
  "Extract and hexify the project path from a git REMOTE-URL.

>> (lab--extract-project-path \"https://gitlab.com/user/repo.git\")
=> \"user%2Frepo\"

>> (lab--extract-project-path \"https://gitlab.com/user/repo\")
=> \"user%2Frepo\"

>> (lab--extract-project-path \"https://gitlab.com/group/subgroup/repo.git\")
=> \"group%2Fsubgroup%2Frepo\"

>> (lab--extract-project-path \"http://gitlab.com/user/repo.git\")
=> \"user%2Frepo\"

>> (lab--extract-project-path \"https://user@gitlab.com:8443/user/repo.git\")
=> \"user%2Frepo\"

>> (lab--extract-project-path \"https://gitlab.com/user/repo.git/\")
=> \"user%2Frepo\"

>> (lab--extract-project-path \"git@github.com:user/repo.git\")
=> \"user%2Frepo\"

>> (lab--extract-project-path \"git@github.com:user/repo\")
=> \"user%2Frepo\"

>> (lab--extract-project-path \"git@github.com:group/subgroup/repo.git\")
=> \"group%2Fsubgroup%2Frepo\"

>> (lab--extract-project-path \"ssh://git@git.example.com:30022/xxx-developers/myxxx/repo.git\")
=> \"xxx-developers%2Fmyxxx%2Frepo\"

>> (lab--extract-project-path \"ssh://git@git.example.com/user/repo.git\")
=> \"user%2Frepo\"

>> (lab--extract-project-path \"git://github.com/user/repo.git\")
=> \"user%2Frepo\""
  (thread-last
    (if (s-contains? "://" remote-url)
        ;; with url scheme: http, https, ssh, git, file
        (thread-last
          remote-url
          (url-generic-parse-url)
          (url-filename)
          (s-chop-prefix "/"))
      ;; SCP notation: user@host:path
      (cadr (s-split-up-to ":" remote-url 1)))
    (s-chop-suffix "/")
    (s-chop-suffix ".git")
    (s-trim)
    (url-hexify-string)))

(defun lab--project-path (&optional safe?)
  "Return hexified project path for current git project.
This is mostly used while doing an api call for the current
project.

If SAFE? is non-nil, then check if the extracted project id really
matches with the `lab-host' and return nil if it does not.  Normally
non-safe checks are used because the host and the ssh address of the
host address may differ (see issue #5) but for some functions making
this check makes sense without any significant loss of functionality."
  (let ((remote-url (lab-git-get-config "remote.origin.url")))
    (when (or (not safe?)
              (and safe? (s-contains? (url-host (url-generic-parse-url (lab--current-host)))
                                      remote-url)))
      (lab--extract-project-path remote-url))))

(defun lab--current-config ()
  (cond
   (lab--current-config
    lab--current-config)
   ((and (null lab-config) lab-host)
    (list :host lab-host :token lab-token :group lab-group))
   ((and lab-config (length= lab-config 1))
    (car lab-config))
   ((and lab-config lab--merge-request-url) ; we are in a merge request diff/overview etc. buffer
    (lab--config-for-url lab--merge-request-url))
   ((and lab-config (locate-dominating-file "." ".git")) ; we are in a repo
    (or (when-let* ((base (lab-git-remote-homepage)))
          (lab--config-for-url base))
        (car lab-config)))
   (lab-config
    (car lab-config))
   (t
    (user-error "lab.el :: Either configure `lab-host' or `lab-config'"))))

(defun lab--current-host (&optional config)
  (plist-get (or config (lab--current-config)) :host))

(defun lab--current-group (&optional config)
  (let ((config (or config (lab--current-config))))
    ;; TODO: We can be smart about this and if there is no group for
    ;; the current host then we can try the host and see if it has a
    ;; group? Might be too much magic tho
    (if-let* ((group (plist-get config :group)))
        group
      (user-error "lab :: `lab-group' is not defined for %s.  See `lab-group'" (plist-get config :host)))))

(defun lab--current-token (&optional config)
  "Retrieve the GitLab API token to use."
  (or (plist-get (or config (lab--current-config)) :token)
      (when-let* ((entry (car (auth-source-search :host (lab--current-host config) :max 1)))
                  (secret-fn (plist-get entry :secret)))
        (funcall secret-fn))))

(defun lab--config-for-url (url)
  (seq-find
   (lambda (it) (s-prefix? (plist-get it :host) url))
   lab-config))

;;;###autoload
(cl-defun lab-request
    (endpoint
     &rest params
     &key (%type "GET") %headers %params %data %collect-all? %raw? %success %error %config
     &allow-other-keys)
  "Make a sync or async GitLab API request to ENDPOINT with PARAMS.

Keywords beginning with :% are reserved for request options.  Unknown
options signal an error.  Other keyword arguments become URL query
parameters.

- :%type         HTTP method (default \"GET\").
- :%headers      Additional HTTP headers (alist).
- :%params       Additional URL query parameters (alist).
- :%data         Request body (alist, plist, or pre-encoded string).
- :%collect-all? Fetch all pages of a list endpoint and combine the results.
- :%raw?         Return the response body as a string instead of parsing JSON.
- :%config       GitLab configuration plist to use instead of the current one.
- :%success      Callback called with DATA on success.  Enables async mode.
- :%error        Callback called with DATA and RESPONSE on failure.

Without :%success, return the result synchronously.  With :%success,
use the callback for the result; do not rely on the asynchronous return
value.

In ENDPOINT, #{project} and #{group} are replaced using the current
project and group context.

Example:
  (lab-request
   \"projects/#{project}/pipelines\"
   :scope \"running\"
   :ref \"master\"
   :%collect-all? t)"
  (let* ((query-params
          (cl-loop for (key value) on params by #'cddr
                   if (s-prefix? ":%" (symbol-name key))
                   do (unless (memq key '(:%type :%headers :%params :%data
                                          :%collect-all? :%raw? :%success
                                          :%error :%config))
                        (error "Unknown lab-request option: %S" key))
                   else append (list key value)))
         (body (cond
                ((stringp %data) %data)
                ((and (listp %data) (seq-every-p #'consp %data)) %data)
                ((plistp %data) (lab--plist-to-alist %data))
                (t (error "lab-request :%%data must be an alist, plist, or string"))))
         (token (lab--current-token %config))
         (base-url
          (thread-last
            (if (s-prefix? "http" endpoint)
                endpoint
              (format "%s/api/v4/%s" (lab--current-host %config) endpoint))
            (s-replace-regexp "#{group}" (lambda (&rest _)
                                           (save-match-data
                                             (url-hexify-string (lab--current-group %config)))))
            (s-replace-regexp "#{project}" (lambda (&rest _)
                                             (save-match-data
                                               (or (ignore-errors (lab--project-path))
                                                   (user-error "You are not in a valid git project")))))))
         (initial-params
          `(,@(when %collect-all?
                `(("per_page" . ,lab--max-per-page-result-count)
                  ("pagination" . "offset")))
            ,@(unless %collect-all?
                `(("per_page" . ,lab-result-count)))
            ,@(lab--plist-to-alist query-params)
            ,@%params))
         (initial-url
          (concat base-url
                  (when initial-params
                    (concat "?"
                            (url-build-query-string
                             (cl-loop for (k . v) in initial-params
                                      when v
                                      collect (list k v)))))))
         (make-request
          (lambda (url on-success)
            (request
              url
              :type %type
              :headers `((Authorization . ,(format "Bearer %s" token)) ,@%headers)
              :parser (if %raw?
                          #'buffer-string
                        (apply-partially
                         #'json-parse-buffer
                         :object-type 'alist
                         :array-type 'list
                         :null-object nil
                         :false-object nil))
              :success
              (cl-function
               (lambda (&key data response &allow-other-keys)
                 (funcall on-success data response)))
              :error
              (cl-function
               (lambda (&rest rest &key data response &allow-other-keys)
                 (message ">> lab-request failed with %s, for url=%s detailed info: %s"
                          data url rest)
                 (if %error
                     (funcall %error data response)
                   (error ">> lab-request failed with %s, detailed info: %s"
                          data rest))))
              :sync (not %success)
              :data body))))

    (cond
     ;; async + collect-all
     ((and %success %collect-all?)
      (let (acc)
        (cl-labels
            ((step (url)
                   (funcall make-request url
                            (lambda (data response)
                              (setq acc (append acc data))
                              (let ((next-url (lab--link-next
                                               (request-response-header response "link"))))
                                (if next-url
                                    (step next-url)
                                  (funcall %success acc)))))))
          (step initial-url))))
     ;; sync + collect-all
     ((and (not %success) %collect-all?)
      (let ((all-items '())
            (next-url initial-url))
        (while next-url
          (funcall make-request next-url
                   (lambda (data response)
                     (setq all-items (append all-items data))
                     (setq next-url
                           (lab--link-next
                            (request-response-header response "link"))))))
        all-items))
     ;; non-collect-all
     (t
      (let ((json nil))
        (funcall make-request initial-url
                 (lambda (data _response)
                   (setq json data)
                   (when %success
                     (funcall %success data))))
        json)))))

;;;###autoload
(defun lab-request-promise (&rest params)
  "Promise version of `lab-request'."
  (promise-new
   (lambda (resolve reject)
     (apply
      #'lab-request
      (append
       params
       (list
        :%success (lambda (data) (funcall resolve data))
        :%error (lambda (data _) (funcall reject data))))))))

;;;###autoload
(defalias 'lab--request #'lab-request)
(defalias 'lab--request-promise #'lab-request-promise)

(defun lab--link-next (link-header)
  "Return URL with rel=\"next\" from LINK-HEADER, or nil."
  (when (and link-header
             (string-match "<\\([^>]+\\)>;[[:space:]]*rel=\"next\"" link-header))
    (match-string 1 link-header)))

(defun lab--open-web-url (url)
  (kill-new url)
  (funcall lab-browse-url-fn url))

(defun lab-user ()
  "Get the currently authenticated user."
  (lab-request "user"))

(defun lab-user-promise ()
  "Promise version of `lab-user'."
  (lab-request-promise "user"))


;;;; Projects:

(lab--define-actions-for project
  :formatter #'lab--format-project-title
  :keymap
  ((?o "Open"
       (lab--open-web-url .web_url))
   (?c "Clone"
       (lab-git-clone
        (alist-get (lab--clone-url-path-selector) it)
        (read-directory-name "Directory to clone in: " lab-projects-directory)))
   (?m "List merge requests"
       (lab-list-project-merge-requests .id))
   (?p "List pipelines"
       (lab-list-project-pipelines .id))
   (?t "Trigger pipeline"
       (lab-trigger-pipeline-manually .id .default_branch))
   (?i "Inspect"
       (lab--inspect-obj it))))

(cl-defun lab-get-all-group-projects (&optional group &key on-success on-error)
  "Return all groups belonging to GROUP.
If ON-SUCCESS is non-nil, call it asynchronously with the result;
ON-ERROR, if provided, handles errors."
  (lab-request
   (format "groups/%s/projects" (or (when group (url-hexify-string group)) "#{group}"))
   :with_shared 'false
   :include_subgroups 'true
   :%collect-all? t
   :%success on-success
   :%error (lambda (data _) (funcall on-error data))))

;;;###autoload
(defun lab-list-all-group-projects (&optional group)
  "List all GROUP projects and act on them.
See `lab-group'.  May be slow if there are many projects."
  (interactive)
  (lab-get-all-group-projects
   group
   :on-success
   (lambda (data)
     (message ">> Fetching projects, this may take a while...")
     (lab-project-select-and-act-on data))))

(cl-defun lab-get-all-owned-projects (&key on-success on-error)
  "Get all projects owned by you.
If ON-SUCCESS is non-nil, call it asynchronously with the result;
ON-ERROR, if provided, handles errors."
  (lab-request
   "projects"
   :owned 'true
   :%collect-all? t
   :%success on-success
   :%error (lambda (data _) (funcall on-error data))))

;;;###autoload
(defun lab-list-all-owned-projects ()
  "Get all projects owned by the you and act on them.
May be slow if there are many projects."
  (interactive)
  (lab-get-all-owned-projects
   :on-success
   (lambda (data)
     (message ">> Fetching projects, this may take a while...")
     (lab-project-select-and-act-on data))))

;;;###autoload
(defun lab-list-project-merge-requests (&optional project)
  "List all open MRs that belongs to PROJECT.
If it's omitted, currently open project is used."
  (interactive (list (lab--read-project-id-interactive-helper)))
  (lab--within-current-project
   (lab-merge-request-select-and-act-on
    (lab-request
     (format "projects/%s/merge_requests" (or project "#{project}"))
     :scope 'all))))

;;;###autoload
(defun lab-get-project-pipelines (&optional project)
  "Get pipelines for PROJECT.
If PROJECT is nil, current git project is used."
  (lab-request
   (format "projects/%s/pipelines" (or project "#{project}"))))

(defun lab--pipeline-merge-request-iid (pipeline)
  "Return the merge request iid associated with PIPELINE, or nil.
Pipelines triggered by a merge request have a `source' of
\"merge_request_event\" and a `ref' like
\"refs/merge-requests/<iid>/merge\"."
  (let-alist pipeline
    (when (equal .source "merge_request_event")
      (nth 1 (s-match (rx "refs/merge-requests/" (group (+ digit))) .ref)))))

(async-defun lab--pipelines-with-merge-request-titles (pipelines)
  "Return PIPELINES, adding a `merge_request_title' field where applicable.
For pipelines triggered by a merge request, the title is fetched and added
under the `merge_request_title' key.  Merge requests are fetched in a single
batched request per project, asynchronously.  Returns a promise that
resolves to the enriched list."
  (let* ((grouped (thread-last pipelines
                     (mapcar (lambda (pipeline)
                               (cons (alist-get 'project_id pipeline)
                                     (lab--pipeline-merge-request-iid pipeline))))
                     (seq-filter #'cdr)
                     (seq-uniq)
                     (seq-group-by #'car)))
         (merge-requests
          (seq-mapcat
           #'identity
           (await (promise-all
                   (mapcar
                    (pcase-lambda (`(,project-id . ,pairs))
                      (lab-request-promise
                       (format "projects/%s/merge_requests" project-id)
                       :%params (mapcar (lambda (pair) (cons "iids[]" (cdr pair))) pairs)))
                    grouped)))))
         (titles (make-hash-table :test #'equal :size (length merge-requests))))
    (dolist (mr merge-requests)
      (let-alist mr
        (puthash (format "%s!%s" .project_id .iid) .title titles)))
    (mapcar
     (lambda (pipeline)
       (let-alist pipeline
         (if-let* ((iid (lab--pipeline-merge-request-iid pipeline))
                   (title (gethash (format "%s!%s" .project_id iid) titles)))
             (cons (cons 'merge_request_title title) pipeline)
           pipeline)))
     pipelines)))

;;;###autoload (autoload 'lab-list-project-pipelines "lab" nil t)
(async-defun lab-list-project-pipelines (&optional project)
  "List latest pipelines belonging to PROJECT.
If PROJECT is nil,current git project is used."
  (interactive (list (lab--read-project-id-interactive-helper)))
  (lab--within-current-project
   (lab-pipeline-select-and-act-on
    (let ((pipelines (lab--sort-by-latest-updated
                      (lab-get-project-pipelines project))))
      (await (lab--pipelines-with-merge-request-titles pipelines))))))

;;;###autoload
(defun lab-act-on-last-project-pipeline (&optional project)
  "List latest pipelines belonging to PROJECT.
If PROJECT is nil,current git project is used."
  (interactive (list (lab--read-project-id-interactive-helper)))
  (lab--within-current-project
   (lab-pipeline-act-on
    (car (let ((lab-result-count 1))
           (lab-get-project-pipelines project))))))

;;;###autoload
(defun lab-search-project ()
  "Search in all GitLab projects."
  (interactive)
  ;; Need to generalize this pattern if I start using consult more in
  ;; this package
  (lab-project-act-on
   (if (lab--use-consult?)
       (consult--read
        (lab--consult-async-generator
         (lambda (action on-result)
           (lab-request "projects" :search action :%success on-result))
         (lambda (result)
           (mapcar
            (lambda (cand)
              (lab--with-text-properties (lab--format-project-title cand) :item cand))
            result)))
        :lookup
        (lambda (selected candidates &rest _)
          (lab--get-text-property (car (member selected candidates)) :item))
        :prompt "Select project: "
        :category 'lab-project
        :sort nil
        :require-match t
        :async-wrap #'lab--consult-async-wrapper)
     (let ((input (read-string "Search project: ")))
       (lab--completing-read-object
        "Search project: "
        (lab-request "projects" :search input)
        :formatter #'lab--format-project-title
        :category 'lab-project
        :sort? nil)))))

;;;; Pipelines:

(lab--define-actions-for pipeline
  :formatter #'lab--format-pipeline
  :keymap
  ((?o "Open"
       (lab--open-web-url .web_url))
   (?r "Retry"
       (lab-request
        (format "projects/%s/pipelines/%s/retry" .project_id .id)
        :%type "POST")
       (when lab-pipeline-automatically-watch-after-retry
         (lab-watch-pipeline .web_url)))
   (?c "Cancel"
       (lab-request
        (format "projects/%s/pipelines/%s/cancel" .project_id .id)
        :%type "POST"))
   (?d "Delete"
       (lab-request
        (format "projects/%s/pipelines/%s" .project_id .id)
        :%type "DELETE"))
   (?w "Watch"
       (lab-watch-pipeline .web_url))
   (?j "List jobs"
       (lab-list-pipeline-jobs .project_id .id))
   (?i "Inspect"
       (lab--inspect-obj it))
   (?I "Inspect detailed"
       (lab--inspect-obj
        (lab-get-pipeline .project_id .id)))))

;;;###autoload
(defun lab-get-pipeline (project-id pipeline-id)
  "Get detailed information for PIPELINE-ID in PROJECT-ID."
  (lab-request (format "projects/%s/pipelines/%s" project-id pipeline-id)))

;;;###autoload
(defun lab-get-pipeline-jobs (project-id pipeline-id)
  "Get latest jobs for PIPELINE-ID in PROJECT-ID.

This includes trigger jobs (aka bridges), such as manual deployment jobs that
use a `trigger:' definition. GitLab exposes those through a separate endpoint
from regular jobs."
  (lab--sort-by-latest-updated
   (append
    (lab-request
     (format "projects/%s/pipelines/%s/jobs" project-id pipeline-id)
     :%collect-all? t)
    (lab-request
     (format "projects/%s/pipelines/%s/bridges" project-id pipeline-id)
     :%collect-all? t))))

;;;###autoload
(defun lab-list-pipeline-jobs (project-id pipeline-id)
  "List latest jobs for PIPELINE-ID in PROJECT-ID, including trigger jobs."
  (lab-job-select-and-act-on
   (lab-get-pipeline-jobs project-id pipeline-id)))

(defun lab--parse-pipeline-url (url)
  "Parse given URL into an alist containing pipeline info.
The alist contains id, project_id, project, web_url and config of the
pipeline."
  (let* ((config (lab--config-for-url url))
         (host (lab--current-host config))
         (data (s-match (rx (literal host) (regexp "/\\(.*\\)/-/pipelines/\\([0-9]+\\)")) url))
         (project (nth 1 data))
         (project-hexified (url-hexify-string project))
         (pipeline-id (nth 2 data)))
    (when (or (not pipeline-id) (s-blank? pipeline-id))
      (user-error "Pipeline id is nil for %s" url))
    `((id . ,pipeline-id)
      (project_id . ,project-hexified)
      (project . ,project)
      (web_url . ,url)
      (config . ,config))))

;;;###autoload
(defun lab-watch-pipeline (url &optional rerun?)
  "Start watching pipeline URL status.
Send a notification if it's finished, failed or waiting for a
manual action.  RERUN? is used to indicate that this is a
recurring call, instead of a new watch request."
  (interactive "sPipeline URL: ")
  (let* ((pipeline (lab--parse-pipeline-url url))
         (project-name (alist-get 'project pipeline)))
    (let-alist pipeline
      (unless rerun?
        (puthash url pipeline lab--watched-pipelines)
        (message ">> Started watching pipeline %s on %s!" .id .project))
      (run-with-timer
       (if rerun? lab-pipeline-watcher-debounce-time 1)
       nil
       (lambda ()
         (when (gethash url lab--watched-pipelines)
           (let* ((lab--current-config .config)
                  (pipeline-info (lab-request (format "projects/%s/pipelines/%s" .project_id .id))) )
             (let-alist pipeline-info
               (pcase .status
                 ("success"
                  (lab--alert (format "Pipeline FINISHED: %s/%s" project-name .id)))
                 ("failed"
                  (lab--alert (format "Pipeline FAILED: %s/%s" project-name .id)))
                 ((or "canceled" "skipped" "scheduled")
                  (lab--alert (format "Pipeline %s: %s/%s" (s-upcase .status) project-name .id)))
                 ("manual"
                  (lab--alert (format "Pipeline requires MANUAL action: %s/%s" project-name .id))
                  (when lab-should-open-pipeline-on-manual-action?
                    (browse-url .web_url)))
                 (_
                  (lab-watch-pipeline url t)))
               (puthash url `((project . ,project-name) ,@pipeline-info) lab--watched-pipelines)))))))))

;;;###autoload (autoload 'lab-list-watched-pipelines "lab" nil t)
(async-defun lab-list-watched-pipelines ()
  "List all watched pipelines in a buffer."
  (interactive)
  (with-current-buffer (get-buffer-create "*lab-watched-pipelines*")
    (erase-buffer)
    (make-vtable
     :columns '("Pipeline" "Status" "Trigger" "Last Update")
     :sort-by '((3 . descend))
     :objects (thread-last (map-values lab--watched-pipelines)
                 (lab--sort-by-latest-updated)
                 (lab--pipelines-with-merge-request-titles)
                 (await))
     :getter
     (lambda (object column vtable)
       (let* ((val (vtable-column vtable column)))
         (let-alist object
           (pcase val
             ("Pipeline" (format "%s/%s" .project .id))
             ("Status" (lab--fontify-status (or .status "unknown")))
             ("Trigger" (or .merge_request_title
                            (and .source .ref (format "%s: %s" .source .ref))
                            ""))
             ("Last Update" (or .updated_at ""))))))
     :actions '("RET" (lambda (obj) (lab-pipeline-act-on obj))
                "x" (lambda (obj)
                      (let-alist obj
                        (map-delete lab--watched-pipelines .web_url)
                        (lab-list-watched-pipelines)))
                "r" (lambda (_obj)
                      (lab-list-watched-pipelines))))
    (switch-to-buffer (current-buffer))))

;;;###autoload
(defun lab-watch-pipeline-for-last-commit ()
  "Start watching the pipeline created by your last commit."
  (interactive)
  (let* ((interactive? (called-interactively-p 'interactive))
         (config (lab--current-config)))
    (if (s-prefix? (lab--current-host config) (lab-git-remote-homepage))
        (let ((project (lab--project-path))
              (sha (lab-git-last-commit-sha)))
          ;; Pipeline may take some time to appear
          (run-with-timer
           lab-pipeline-watcher-initial-delay nil
           (lambda ()
             (if-let* ((lab-result-count 3)
                       (pipeline (seq-find
                                  (lambda (it) (equal sha (alist-get 'sha it)))
                                  (let ((lab--current-config config))
                                    (lab-get-project-pipelines project)))))
                 (lab-watch-pipeline (alist-get 'web_url pipeline))
               (when interactive?
                 (user-error "Seems like there are no pipelines created for your last commit"))))))
      (if interactive?
          (user-error "Not a valid Gitlab repo")))))

;;;###autoload
(defun lab-watch-merge-request-last-pipeline (mr)
  "Start watching the latest pipeline of given MR."
  (let ((config (lab--config-for-url (alist-get 'web_url mr))))
    (run-with-timer
     lab-pipeline-watcher-initial-delay nil
     (lambda ()
       (let* ((lab--current-config config)
              (lab-result-count 1)
              (pipeline (car (lab-get-merge-request-pipelines
                              (alist-get 'project_id mr)
                              (alist-get 'iid mr)))))
         (lab-watch-pipeline (alist-get 'web_url pipeline)))))))

(defun lab-trigger-pipeline-manually (&optional project-id default-branch)
  "Trigger a pipeline.
This prompts for the branch or tag to start the pipeline and lets you
enter additional environment variables interactively."
  (interactive)
  ;; TODO: Maybe list branches/tags & let the user select instead.
  (let ((ref (read-string
              "Branch or tag name: "
              (or default-branch (lab--find-main-branch)))))
    (lab--user-input :mode #'sh-mode
                     :init lab--trigger-pipeline-user-input-helper-text
                     :history-key (format "pipeline-variables-for-%s" (or project-id (lab--project-path)))
                     :parser
                     (lambda ()
                       (thread-last
                         (string-split (buffer-substring-no-properties (point-min) (point-max)) "\n")
                         (seq-map #'string-trim)
                         (seq-filter (lambda (it) (not (string-prefix-p "#" it))))
                         (seq-map (lambda (it)
                                    (pcase-let ((`(,key ,val) (s-split-up-to "=" it 2)))
                                      (when (and key val)
                                        (cons key val)))))
                         (seq-filter #'identity)))
                     :on-accept
                     (lambda (_ variables)
                       (lab-trigger-pipeline :project-id project-id :ref ref :variables variables)))))

(cl-defun lab-trigger-pipeline (&key project-id ref variables)
  "Trigger a new pipeline for PROJECT-ID using the branch/tag name REF.

Same thing as `lab-trigger-pipeline-manually' but for programmatic use
only.

If PROJECT-ID is nil, then use current project.

VARIABLES is an alist, like:

\\='((\"SOME_VAR\" . \"true\"))"
  (let ((result
         (lab-request (format "projects/%s/pipeline" (or project-id "#{project}"))
                       :%type "POST"
                       :%headers '(("Content-Type" . "application/json"))
                       :%data (json-encode `((ref . ,ref)
                                             (variables
                                              .
                                              ,(seq-map (pcase-lambda (`(,key . ,val))
                                                          `((key . ,key)
                                                            (variable_type . "env_var")
                                                            (value . ,(format "%s" val))))
                                                        variables)))))))
    (lab-watch-pipeline (alist-get 'web_url result))))

;;;; lab-trace-mode:

;; TODO Add retry action for `lab-trace-mode-current-job' and start watching it
;; automatically

(defvar-local lab-trace-mode-current-job nil)

(defun lab-trace-mode-open-externally ()
  "Open current log in external browser."
  (interactive nil lab-trace-mode)
  (lab--open-web-url (alist-get 'web_url lab-trace-mode-current-job)))

(defvar-local lab-trace-mode-current-job nil
  "Currently inspected job object.")

(defvar lab-trace-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c &") #'lab-trace-mode-open-externally)
    map)
  "Keymap for `lab-trace-mode'.")

(define-derived-mode lab-trace-mode prog-mode "lab-trace-mode"
  "Major mode for showing trace of a job.")

(defun lab-show-job-logs (job)
  "Show logs for JOB in a seperate buffer."
  (let-alist job
    (with-current-buffer (get-buffer-create (format "*lab-trace:%s-%s*" .id .name))
      (lab-trace-mode)
      (setq-local lab-trace-mode-current-job job)
      (insert
       (ansi-color-apply
        (replace-regexp-in-string
         "\r" "\n"
         (lab-request
          (format "projects/%s/jobs/%s/trace"
                  (lab--projid-for-job job)
                  .id)
          :%raw? t))))
      (switch-to-buffer-other-window (current-buffer)))))

;;;; Jobs:

(lab--define-actions-for job
  :formatter #'lab--format-job
  :keymap
  ((?o "Open"
       (lab--open-web-url .web_url))
   (?r "Retry"
       (lab-request
        (format "projects/%s/jobs/%s/retry" (lab--projid-for-job it) .id)
        :%type "POST"))
   (?R "Run"
       (lab-request
        (format "projects/%s/jobs/%s/play" (lab--projid-for-job it) .id)
        :%type "POST"))
   (?c "Cancel"
       (lab-request
        (format "projects/%s/jobs/%s/cancel" (lab--projid-for-job it) .id)
        :%type "POST"))
   (?d "Delete"
       (lab-request
        (format "projects/%s/jobs/%s/erase" (lab--projid-for-job it) .id)
        :%type "POST"))
   (?t "Trace/logs"
       (lab-show-job-logs it))
   (?i "Inspect"
       (lab--inspect-obj it))
   (?I "Inspect detailed"
       (lab--inspect-obj
        (lab-get-job (lab--projid-for-job it) .id)))))

(defun lab-get-job (project-id job-id)
  "Get detailed information for JOB-ID in PROJECT-ID."
  (lab-request (format "projects/%s/jobs/%s" project-id job-id)))

;;;###autoload
(defun lab-act-on-last-failed-pipeline-job (&optional project-id)
  "List and act on last failed pipelines jobs for PROJECT.
  If PROJECT-ID is omitted, currently open project is used."
  (interactive (list (lab--read-project-id-interactive-helper)))
  (let* ((failed?
          (lambda (it)
            (equal (downcase (alist-get 'status it)) "failed")))
         (last-failed-pipeline (seq-find failed? (lab-get-project-pipelines (or project-id "#{project}")))))
    (if last-failed-pipeline
        (let-alist last-failed-pipeline
          (let ((jobs (seq-filter failed? (lab-get-pipeline-jobs .project_id .id))))
            (if (and jobs (> (length jobs) 0))
                (lab-job-select-and-act-on jobs)
              (user-error "A failed pipeline found but no failed job is found, see %s" .web_url))))
      (user-error "Not a single failed pipeline, congrats :)"))))

;;;; Merge Requests:

(lab--define-actions-for merge-request
  :formatter #'lab--format-merge-request-title
  :keymap
  ((?o "Open"
       (lab--open-web-url .web_url))
   (?s "Show"
       (lab-open-merge-request-diff .web_url))
   (?c "Copy url"
       (kill-new .web_url))
   (?m "Mark as ready"
       (let ((result
              (lab-request
               (format "projects/%s/merge_requests/%s" .project_id .iid)
               :%type "PUT"
               :%data `((title . ,(s-chop-prefixes '("WIP: " "Draft: ") .title))))))
         (seq-each
          (lambda (it) (funcall it result))
          lab-after-merge-request-mark-ready-functions)))
   (?d "Diff & Review"
       (lab-open-merge-request-diff .web_url))
   (?t "Threads & overview"
       (lab-open-merge-request-overview .web_url))
   (?r "Rebase"
       ;; TODO add a function that rebases merge request with given
       ;; URL and write this in terms of the new function
       (lab-request
        (format "projects/%s/merge_requests/%s/rebase" .project_id .iid)
        :%type "PUT"))
   (?p "Pipelines"
       (lab-pipeline-select-and-act-on
        (lab--sort-by-latest-updated
         (lab-request
          (format "projects/%s/merge_requests/%s/pipelines" .project_id .iid)
          :scope 'all
          :state 'opened))))
   (?w "Watch last pipeline"
       (lab-watch-merge-request-last-pipeline it))
   (?i "Inspect"
       (lab--inspect-obj it))))

;; TODO: Can't parse :%config by `lab--config-for-url' and pass to
;; `lab-request' from here because `lab-merge-request-act-on' is
;; generated. Maybe simply pass :%config each time lab-request is
;; called inside the "lab--define-actions-for merge-request".
(defun lab-act-on-merge-request (url)
  "Act on given merge request URL."
  (interactive "sMerge Request URL: ")
  (lab-merge-request-act-on
   ;; No need to do a request for full MR object because every field
   ;; we need for actions are available on the URL.
   (lab--parse-merge-request-url url)))

(defun lab-get-merge-request-pipelines (project-id mr-id)
  "Get last pipelines for MR-ID in PROJECT-ID."
  (lab-request
   (format "projects/%s/merge_requests/%s/pipelines" project-id mr-id)))

(defun lab-list-branch-merge-requests ()
  "List all open MRs that the source branch is the current branch."
  (interactive)
  (lab-merge-request-select-and-act-on
   (lab--sort-by-latest-updated
    (lab-request
     "projects/#{project}/merge_requests"
     :scope 'all
     :state 'opened
     :source_branch (lab-git-current-branch)))))

(defun lab-list-my-merge-requests ()
  "List all of your currently open merge requests.
`Your' means either it's created by you or assigned to you."
  (interactive)
  (lab-merge-request-select-and-act-on
   (lab--sort-by-latest-updated
    `(,@(lab-request
         "merge_requests"
         :scope 'created_by_me
         :state 'opened)
      ,@(lab-request
         "merge_requests"
         :scope 'assigned_to_me
         :state 'opened)))))

;;;###autoload
(defun lab-list-review-merge-requests ()
  "List open merge requests where you are assigned as a reviewer."
  (interactive)
  (lab-merge-request-select-and-act-on
   (lab--sort-by-latest-updated
    (lab-request
     "merge_requests"
     :scope 'reviews_for_me
     :state 'opened))))

;;;###autoload (autoload 'lab-participated-merge-requests "lab")
(async-defun lab-participated-merge-requests (&optional state)
  "Get recently participated merge requests.
This fetches merge requests referenced by recent \"note\" and
\"merge_request\" events by the current user along with merge requests
that are assigned to you, awaiting your review, and the ones you've
created.

When STATE is non-nil (for example `opened', `merged', or `closed'),
filter both the event-referenced and scoped merge request queries to
that state.  When STATE is nil, scoped queries default to `opened' and
event-referenced merge requests are returned unfiltered."
  (let* ((scoped-state (or state 'opened))
         (mr-events-p (lab-request-promise
                       "events"
                       :target_type "merge_request"))
         (note-events-p (lab-request-promise
                         "events"
                         :target_type "note"))
         (assigned-p (lab-request-promise
                      "merge_requests"
                      :scope 'assigned_to_me
                      :state scoped-state))
         (username (alist-get 'username (await (lab-user-promise))))
         (reviewing-p (lab-request-promise
                       "merge_requests"
                       :reviewer_username username
                       :state scoped-state))
         (created-p (lab-request-promise
                     "merge_requests"
                     :scope 'created_by_me
                     :state scoped-state))
         (events (append (await mr-events-p) (await note-events-p)))
         (pairs
          (seq-uniq
           (seq-filter
            #'cdr
            (mapcar (lambda (event)
                      (let-alist event
                        (cond ((equal .target_type "MergeRequest")
                               (cons .project_id .target_iid))
                              ((equal .note.noteable_type "MergeRequest")
                               (cons .note.project_id .note.noteable_iid)))))
                    events))))
         (grouped (seq-group-by #'car pairs))
         (results (append
                   (await
                    (promise-all
                     (mapcar
                      (lambda (group)
                        (let ((project-id (car group))
                              (iids (mapcar #'cdr (cdr group))))
                          (apply
                           #'lab-request-promise
                           (format "projects/%s/merge_requests" project-id)
                           :%params (mapcar (lambda (iid) (cons "iids[]" iid)) iids)
                           (when state (list :state state)))))
                      grouped)))
                   nil)))
    (lab--sort-by-latest-updated
     (cl-remove-duplicates
      (append (await assigned-p) (await reviewing-p) (await created-p) (apply #'append results))
      :key (lambda (mr) (alist-get 'id mr))
      :from-end t))))

(defalias 'lab--participated-merge-requests #'lab-participated-merge-requests)

;;;###autoload
(defun lab-list-participated-merge-requests ()
  "List merge requests you have recently participated in.
These are effectively the most recent merge requests you either
commented or approved."
  (interactive)
  (lab-merge-request-select-and-act-on
   (promise-wait-value
    (promise-wait lab--promise-timeout (lab-participated-merge-requests)))))

(defun lab-list-group-merge-requests (&optional group)
  "List all open MRs that belongs to GROUP.
If GROUP is omitted, `lab-group' is used."
  (interactive)
  (lab-merge-request-select-and-act-on
   (lab--sort-by-latest-updated
    (lab-request
     (format "groups/%s/merge_requests" (or (when group (url-hexify-string group)) "#{group}"))
     :scope 'all
     :state 'opened))))

(defun lab--remove-diff-buffer ()
  (when-let* ((buffer (get-buffer-window lab--diff-buffer-name)))
    (quit-window t buffer)))

(defun lab--find-main-branch ()
  "Find the main branch for current repository.
Prefer the branch \"origin/HEAD\" points to; when that is not
configured locally, fall back to the first of the branch names
listed in `lab-main-branch-name' that exists in the repository."
  (or (lab-git-default-branch)
      (let ((branches (lab-git-branches)))
        (seq-find
         (lambda (it) (member it branches))
         (lab--listify lab-main-branch-name)))))

(async-defun lab--find-main-branch-async ()
  "Find the main branch for current repository.
Async version of `lab--find-main-branch'."
  (or (await (lab-git-default-branch-async))
      (let ((branches (await (lab-git-branches-async))))
        (seq-find
         (lambda (it) (member it branches))
         (lab--listify lab-main-branch-name)))))

(defun lab-create-merge-request ()
  "Create an MR interactively for current git project."
  (interactive)
  (let* ((currbuf (current-buffer))
         (branches (lab-git-branches))
         (source-branch (completing-read
                         "Source branch: "
                         branches
                         nil nil (lab-git-current-branch)))
         (target-branch (completing-read
                         "Target branch: "
                         branches
                         nil nil
                         (lab--find-main-branch)))
         (title (read-string "MR Title: "
                             (car (process-lines "git" "log" "-1" "--pretty=%B")))))
    (lab--user-input
     :mode lab-input-mode
     :init (thread-last
             (append
              lab-default-merge-request-create-options
              (list :source_branch source-branch
                    :target_branch target-branch
                    :title title))
             (map-apply
              (lambda (key val)
                (format "%s: %s" (substring (symbol-name key) 1) (lab--serialize-yaml-value val))))
             (nreverse)
             (s-join "\n")
             (s-prepend "---\n")
             (s-append "\n---\n\n"))
     :parser #'lab--parse-merge-request-buffer
     :on-start
     (lambda ()
       (vc-diff-internal t (vc-deduce-fileset t) target-branch source-branch t lab--diff-buffer-name))
     :on-reject #'lab--remove-diff-buffer
     :on-accept
     (lambda (_ data)
       (with-current-buffer currbuf
         (let ((result
                (lab-request
                 "projects/#{project}/merge_requests"
                 :%type "POST"
                 :%data data)))
           (lab--remove-diff-buffer)
           (seq-each
            (lambda (it) (funcall it result))
            lab-after-merge-requests-create-functions)
           (lab--open-web-url (alist-get 'web_url result))))))))

(defun lab--parse-merge-request-buffer ()
  (goto-char (point-min))
  (let* ((yaml (when (search-forward-regexp lab--regex-yaml-metadata-border nil t)
                 (buffer-substring-no-properties
                  (point)
                  (search-forward-regexp lab--regex-yaml-metadata-border nil t))))
         (yaml-data (when yaml
                      (thread-last
                        yaml
                        (s-split "\n")
                        (mapcar (lambda (it) (mapcar #'s-trim (s-split-up-to ": " it 1))))
                        (seq-filter (lambda (it)
                                      (and (lab--length= it 2)
                                           (not (s-blank? (car it))))))
                        (mapcar (lambda (it)
                                  (cons (intern (car it))
                                        (lab--deserialize-yaml-value (cadr it)))))))))
    (map-insert
     yaml-data
     'description (s-trim (buffer-substring-no-properties (point) (point-max))))))

(defun lab--parse-merge-request-url (url)
  "Parse given merge request URL into a merge request object.

>> (let ((lab-host \"https://mycompany.gitlab.com\"))
     (lab--parse-merge-request-url \"https://mycompany.gitlab.com/some/project/path/-/merge_requests/579\"))
=> ((web_url . \"https://mycompany.gitlab.com/some/project/path/-/merge_requests/579\")
    (project_id . \"some%2Fproject%2Fpath\")
    (iid . \"579\"))

>> (let ((lab-host \"https://mycompany.gitlab.com/\"))
     (lab--parse-merge-request-url \"https://mycompany.gitlab.com/some/project/path/-/merge_requests/579/\"))
=> ((web_url . \"https://mycompany.gitlab.com/some/project/path/-/merge_requests/579/\")
    (project_id . \"some%2Fproject%2Fpath\")
    (iid . \"579\"))"
  (pcase-let* ((`(,project_id ,iid)
                (->>
                 (s-chop-prefix (concat (s-chop-suffix "/" (lab--current-host (lab--config-for-url url))) "/") url)
                 (s-split "/-/merge_requests/"))))
    `((web_url . ,url)
      (project_id . ,(url-hexify-string project_id))
      (iid . ,(car (string-split iid "[/#]"))))))

(defun lab--pretty-mr-name (mr)
  "Return a name like project-name!mr-id for MR.
MR is an object created by `lab--parse-merge-request-url'."
  (let-alist mr (format "%s!%s" (url-unhex-string .project_id) .iid)))

;;;; Code review stuff (merge requests)

;;;;; lab-merge-request-diff-mode-map

(defvar lab-merge-request-diff-prefix-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "a") #'lab-approve-merge-request)
    (define-key map (kbd "u") #'lab-unapprove-merge-request)

    (define-key map (kbd "n") #'lab-new-thread)
    (define-key map (kbd "e") #'lab-edit-thread)
    (define-key map (kbd "r") #'lab-reply-thread)
    (define-key map (kbd "x") #'lab-delete-thread)
    (define-key map (kbd "t") #'lab-toggle-thread-resolve-status)
    (define-key map (kbd "TAB") #'lab-toggle-thread-at-point)
    (define-key map (kbd "c") #'lab-collapse-thread-at-point)
    (define-key map (kbd "E") #'lab-expand-thread-at-point)
    (define-key map (kbd "C") #'lab-collapse-thread-all)
    (define-key map (kbd "M-E") #'lab-expand-thread-all)
    (define-key map (kbd "RET") #'lab-send-review)

    (define-key map (kbd "]") #'lab-forward-merge-request-thread)
    (define-key map (kbd "[") #'lab-backward-merge-request-thread)
    (put 'lab-forward-merge-request-thread 'repeat-map 'lab-merge-request-diff-prefix-map)
    (put 'lab-backward-merge-request-thread 'repeat-map 'lab-merge-request-diff-prefix-map)

    (define-key map (kbd "o") #'lab-open-merge-request-on-web)
    (define-key map (kbd "im") #'lab-inspect-merge-request)
    (define-key map (kbd "iv") #'lab-inspect-merge-request-versions)
    (define-key map (kbd "it") #'lab-inspect-merge-request-threads)
    (define-key map (kbd "id") #'lab-inspect-merge-request-diffs)

    map))

(defvar lab-merge-request-diff-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c ;") lab-merge-request-diff-prefix-map)
    map))

(define-derived-mode lab-merge-request-diff-mode diff-mode "LabMRDiff"
  "Mode for viewing and reviewing GitLab merge request."
  :keymap lab-merge-request-diff-mode-map
  (setq-local
   revert-buffer-function
   (lambda (_ignore-auto noconfirm)
     (cond
      ((and (not noconfirm) (y-or-n-p "Your review progress will be lost.  Want to reload?"))
       (lab-open-merge-request-diff lab--merge-request-url))
      (noconfirm (lab-open-merge-request-diff lab--merge-request-url))))))

;;;;; Utils

;;;;;; Overlays & comments utility

(cl-defstruct (lab--comment (:constructor lab--make-comment)
                            (:copier nil))
  (status
   nil
   :type '(member 'new 'sent 'other)
   :documentation
   "The status of the comment.
\\='new means it's created locally and not sent to the server yet.
\\='sent means it was \\='new and then it's sent to the server.
\\='other means it's neither of the above, e.g. loaded from the server.")
  (placement
   nil
   :type '(member 'top-level 'reply)
   :documentation
   "Whether this comment is a top-level comment or a reply to another comment.")
  (id
   nil
   :type 'string
   :documentation
   "ID of the comment on the server.")
  (thread-id
   nil
   :type 'string
   :documentation
   "ID of the thread this comment belongs to.")
  (content
   nil
   :type 'string
   :documentation
   "Content of the comment.
This is in markdown format and formatted as markdown while displaying.")
  (beginning
   nil
   :type 'number
   :documentation
   "Beginning position of the comment in the buffer.")
  (end
   nil
   :type 'number
   :documentation
   "End position of the comment in the buffer.")
  (username
   nil
   :type 'string
   :documentation
   "Username of the comment author.
This is not the \"display name\" and should not start with @.")
  (created-at
   nil
   :type 'string
   :documentation
   "Creation time of the comment in ISO 8601 format.
This is not a `time' object, but a string like \"2021-09-30T12:34:56Z\".
If nil, then formatted as \"now\".")
  (resolved-by
   nil
   :type 'string
   :documentation
   "Username of the user who resolved this comment.
This is not the \"display name\" and should not start with @.
Nil if the comment is not resolved.")
  (resolved-at
   nil
   :type 'string
   :documentation
   "Resolution time of the comment in ISO 8601 format.
This is not a `time' object, but a string like \"2021-09-30T12:34:56Z\".
Nil if the comment is not resolved.
If nil, then formatted as \"now\".")
  (children nil :type '(list lab--comment)))

(defun lab--comment-overlay? (ov)
  (overlay-get ov 'lab-comment))

(defun lab--all-comment-overlays-in-buffer ()
  (thread-last (overlays-in (point-min) (point-max))
     (seq-filter #'lab--comment-overlay?)))

(defun lab--all-comments-in-buffer ()
  (seq-mapcat
   (lambda (ov) (let ((comment (overlay-get ov 'lab-comment)))
             `(,comment ,@(lab--comment-children comment))))
   (lab--all-comment-overlays-in-buffer)))

(defun lab--comment-overlay-at-point ()
  (let ((overlays (seq-filter #'lab--comment-overlay? (overlays-at (point)))))
    (cond
     ((length= overlays 1)
      (car overlays))
     (t
      (lab--completing-read-object
       "Select thread: "
       overlays
       :sort? nil
       :formatter (lambda (ov)
                    (lab--thread-formatter (overlay-get ov 'lab-comment))))))))

(defun lab--prefix-all-lines (prefix str)
  (mapconcat (lambda (line) (concat prefix line))
             (split-string str "\n" t)
             "\n"))

;; FIXME: This does not extend the background properties etc.
(defun lab--markdown-fontify (text)
  (let ((project-id (lab--mention-project-id)))
    (lab--fontify-mentions
     (with-temp-buffer
       (insert text)
       (when (featurep 'markdown-mode)
         (delay-mode-hooks
           (markdown-mode)
           (font-lock-ensure)
           (when lab-merge-request-diff-autofill-comments
             (let ((fill-column lab-merge-request-diff-spacer-length))
               (fill-region (point-min) (point-max))))))
       (buffer-string))
     project-id)))

(defun lab--make-comment-header (comment)
  (concat "@" (lab--comment-username comment)
          " · "
          (if-let* ((created-at (lab--comment-created-at comment)))
              (lab--time-ago (date-to-time created-at))
            "now")
          (if-let* ((resolved-by (lab--comment-resolved-by comment)))
              (format " · %s by @%s (%s)"
                      (propertize "✅" 'face '(:foreground "green4" :weight bol))
                      resolved-by
                      (if-let* ((resolved-at (lab--comment-resolved-at comment)))
                          (lab--time-ago (date-to-time resolved-at))
                        "now"))
            "")))

(cl-defun lab--spacer (&key pre (header ""))
  (let ((header? (not (s-blank? header))))
    (propertize
     (concat
      (if pre pre "")
      (if header? " " "")
      header
      (if header? " " "")
      (make-string (max 0 (- lab-merge-request-diff-spacer-length
                             (+ (length pre)
                                (if header?
                                    2 ; two spaces around the header
                                  0)
                                (length header))))
                   ?\━)
      (if header? "\n" ""))
     'face `(:inherit default :foreground "DimGray" :extend t))))

(defun lab--make-comment-overlay-text (header content children)
  (let ((bar (propertize "┃" 'face '(:foreground "DimGray"))))
    (with-temp-buffer
      (insert "\n" (lab--spacer :pre "┏" :header header))
      (insert (lab--prefix-all-lines bar (lab--markdown-fontify content)))
      (seq-each
       (lambda (child)
         (insert
          "\n"
          (lab--spacer
           :pre (concat bar "  ┏")
           :header (lab--make-comment-header child))
          (lab--prefix-all-lines (concat bar "  " bar)
                                 (lab--markdown-fontify (lab--comment-content child)))
          "\n"
          (lab--spacer :pre (concat bar "  ┗"))))
       children)
      (insert "\n" (lab--spacer :pre "┗"))
      (let ((char-property-alias-alist '((face font-lock-face))))
        (font-lock-append-text-property (point-min) (point-max) 'face '(:inherit default :extend t)))
      (buffer-string))))

(cl-defun lab--put-comment-overlay (comment)
  (let* ((beg (lab--comment-beginning comment))
         (end (lab--comment-end comment))
         (ov (save-excursion
               (goto-char end)
               (make-overlay beg end)))
         (text (lab--make-comment-overlay-text
                (lab--make-comment-header comment)
                (lab--comment-content comment)
                (lab--comment-children comment))))
    (save-excursion
      (goto-char (overlay-start ov))
      (overlay-put ov 'lab-comment comment)
      (overlay-put ov 'after-string text)
      (overlay-put
       ov 'help-echo
       (lambda (_window _obj pos)
         (when (< pos (1- end))
           (substitute-command-keys
            "lab :: \\[lab-reply-thread] → Reply, \\[lab-edit-thread] Edit, \\[lab-delete-thread] → Delete, \\[lab-toggle-thread-resolve-status] → Toggle resolved")))))
    ov))

(defun lab--select-from-thread (comment)
  (let* ((all-comments (seq-filter
                        (lambda (it) (or
                                 (eq (lab--comment-status it) 'new)
                                 (equal (lab--comment-username it) lab--current-user)))
                        (cons comment (lab--comment-children comment)))))
    (if (length= all-comments 1)
        (car all-comments)
      (lab--completing-read-object
       "Select comment: " all-comments
       :sort? nil
       :formatter #'lab--thread-formatter))))

(defun lab--thread-formatter (it)
  (format "%s :: %s"
          (propertize (lab--make-comment-header it)
                      'face '(:foreground "SkyBlue" :weight bold))
          (propertize (s-truncate 50 (lab--comment-content it))
                      'face '(:foreground "LightGray" :weight italic))))

(declare-function outline-show-subtree "outline")
(defun lab--reveal-thread ()
  "Reveal jumped thread."
  (when (bound-and-true-p outline-minor-mode)
    (outline-show-subtree)))

(defun lab--put-comment (init on-accept)
  "Get comment from user.
ON-ACCEPT should return the created overlay."
  (let* ((oldwin (current-window-configuration))
         (beg (if (use-region-p)
                  (save-excursion
                    (goto-char (region-beginning))
                    (pos-bol))
                (pos-bol)))
         (end (if (use-region-p)
                  (save-excursion
                    (goto-char (region-end))
                    (forward-char -1)
                    (pos-eol))
                (pos-eol)))
         (buffer (current-buffer)))
    (lab--user-input
     :mode lab-input-mode
     :parser #'buffer-string
     :init init
     :on-reject
     (lambda (&rest _)
       (set-window-configuration oldwin))
     :on-accept
     (lambda (_ input)
       (set-window-configuration oldwin)
       (with-current-buffer buffer
         (deactivate-mark)
         (let ((ov (funcall on-accept beg end (lab--clear-comment-input input))))
           (seq-each (lambda (hook) (funcall hook (when ov (overlay-get ov 'lab-comment)))) lab-add-comment-hook)))))))

(defun lab--prepare-reply-context (comment)
  "Extract all COMMENTs and their children as markdown comments."
  (concat
   (seq-reduce
    (lambda (acc it)
      (concat
       acc "\n\n"
       (lab--spacer :pre "━━━━━" :header (lab--make-comment-header it))
       (lab--comment-content it)))
    (append (list comment) (lab--comment-children comment))
    "<!-- *THESE COMMENT LINES WILL BE IGNORED*")
   "\n-->\n\n"))

(defun lab--clear-comment-input (input)
  (thread-last
    input
    (replace-regexp-in-string "<!--\\(.\\|\n\\)*?-->" "" )
    (s-trim)))

;;;;;; Diff stuff

(defun lab--diff-find-line-number-at (pos &optional old?)
  (save-match-data
    (save-excursion
      (goto-char pos)
      (beginning-of-line)
      (let* ((pt (point))
             (start (save-excursion (diff-beginning-of-hunk)))
             (hunk-part (buffer-substring-no-properties start pt))
             (lines (s-lines hunk-part))
             start-line)
        (setq start-line
              (string-to-number
               (nth 1 (s-match (format "%s\\([0-9]+\\)," (if old? "^@@ -" " \\+")) (car lines)))))
        (+
         -1
         start-line
         (length
          (seq-filter
           (lambda (l) (not (s-prefix? (if old? "+" "-") l)))
           (seq-drop lines 1))))))))

(defun lab--diff-goto-line (old-path new-path target-line-type target-line-number)
  "Goto TARGET-LINE-NUMBER of TARGET-LINE-TYPE (\\='old or \\='new) in the diff.
This function assumes you are currently on a hunk header."
  (let ((file-pos (save-excursion
                    (goto-char (point-min))
                    (when (re-search-forward (rx-to-string
                                              `(and "diff --git "
                                                    "a/" ,old-path
                                                    " "
                                                    "b/" ,new-path))
                                             nil t)
                      (point))))
        (found nil))
    (unless file-pos
      (throw 'diff-goto-line-error `(path-noth-found (:old_path ,old-path :new_path ,new-path))))
    (goto-char file-pos)
    (diff-hunk-next)
    (while (not found)
      (pcase-let* ((boundary (or (ignore-errors
                                   (save-excursion
                                     (diff-file-next)
                                     (point)))
                                 (point-max)))
                   (`(_ ,start-line ,length)
                    (s-match
                     (format "%s\\([0-9]+\\),\\([0-9]+\\)" (if (eq target-line-type 'old) "^@@ -" " \\+"))
                     (thing-at-point 'line t))))
        (setq start-line (string-to-number start-line))
        (setq length (string-to-number length))
        (if (< target-line-number (+ start-line length))
            (progn
              (setq found t)
              (let ((current-line (1- start-line)))
                (while (not (= current-line target-line-number))
                  (forward-line)
                  (let ((line-type (pcase (save-excursion (beginning-of-line) (char-after))
                                     (?\s 'same)
                                     (?+ 'new)
                                     (?- 'old)
                                     (_ (throw 'diff-goto-line-error '(malformed-diff-line ,(thing-at-point 'line)))))))
                    (setq current-line
                          (cond
                           ((or (eq line-type 'same)
                                (eq line-type target-line-type))
                            (1+ current-line))
                           (t current-line)))))))
          (let ((next-hunk-pos (save-excursion (diff-hunk-next) (point))))
            (if (< next-hunk-pos boundary)
                (goto-char next-hunk-pos)
              (throw 'diff-goto-line-error '(line-not-found)))))))
    (point)))

(defun lab--format-hunk (hunk)
  (let-alist hunk
    (concat
     (format "diff --git a/%s b/%s\n" .old_path .new_path)
     (if .new_file
         (format "new file mode %s\n" .b_mode)
       "")
     (if (and (not .new_file) (not .deleted_file) (not (equal .a_mode .b_mode)))
         (format "old mode %s\nnew mode %s\n" .a_mode .b_mode)
       "")
     "--- " (if .new_file     "/dev/null" (concat "a/" .old_path)) "\n"
     "+++ " (if .deleted_file "/dev/null" (concat "b/" .new_path)) "\n"
     (or .diff ""))))

;;;;;; Request stuff

(defun lab--make-new-thread (comment)
  (let* ((pt (progn
               ;; TODO: Using "end" here because we do not support
               ;; ranges right now.
               (goto-char (lab--comment-end comment))
               (point)))
         (line (thing-at-point 'line))
         (unchanged-line? (s-matches? "^ " line))
         ;; TODO: maybe also put lab-diff thing into the comment object
         (diff (get-text-property (point) 'lab-diff))
         (data
          (let-alist (car lab--merge-request-versions) ; last version
            `((body . ,(lab--comment-content comment))
              (position . ((base_sha . ,.base_commit_sha)
                           (start_sha . ,.start_commit_sha)
                           (head_sha . ,.head_commit_sha)
                           (position_type . "text")
                           (old_path . ,(alist-get 'old_path diff))
                           (new_path . ,(alist-get 'new_path diff))
                           ;; (line_range . "TODO")
                           ,@(when (or (s-prefix? "+" line) unchanged-line?)
                               `((new_line . ,(lab--diff-find-line-number-at pt))))
                           ,@(when (or (s-prefix? "-" line) unchanged-line?)
                               `((old_line . ,(lab--diff-find-line-number-at pt :old))))))))))
    (let-alist lab--merge-request
      (cons comment (list
                     (format "projects/%s/merge_requests/%s/discussions" .project_id .iid)
                     :%type "POST"
                     :%headers '(("Content-Type" . "application/json"))
                     :%data (json-encode data))))))

(defun lab--make-new-thread-reply (comment)
  (let-alist lab--merge-request
    (cons comment (list
                   (format "projects/%s/merge_requests/%s/discussions/%s/notes"
                           .project_id .iid (lab--comment-thread-id comment))
                   :%type "POST"
                   :%headers '(("Content-Type" . "application/json"))
                   :%data (json-encode
                           `((body . ,(lab--comment-content comment))))))))

;;;;;; Other

(defun lab-merge-request-diff-mode-update-header (&rest _)
  "Update header line with current review status."
  (let* ((all (seq-group-by #'lab--comment-status
                            (lab--all-comments-in-buffer)))
         (sent (length (alist-get 'sent all)))
         (pending (length (alist-get 'new all)))
         (mr-review? (derived-mode-p 'lab-merge-request-diff-mode)))
    (when mr-review?
      (setq-local lab--pending-comment-count pending)
      (setq-local lab--sent-comment-count sent))
    (let-alist lab--merge-request
      (setq-local
       header-line-format
       (substitute-command-keys
        (format "%s MR :: %s (%s) %s"
                (pcase .state
                  ("opened" "🟢")
                  ("closed" "🔴")
                  ("merged" "🟣")
                  ("locked" "🔒"))
                (s-truncate 50 .title)
                (pcase .detailed_merge_status
                  ("approvals_syncing"          "🔄 Syncing approvals")
                  ("checking"                   "🔎 Running checks")
                  ("ci_must_pass"               "✅ CI must pass before merge")
                  ("ci_still_running"           "⏳ CI running")
                  ("commits_status"             "🔍 Checking commit status")
                  ("conflict"                   "⚔️ Merge conflicts")
                  ("discussions_not_resolved"   "💬 Unresolved discussions")
                  ("draft_status"               "📝 Draft MR")
                  ("jira_association_missing"   "📌 Jira ticket not linked")
                  ("mergeable"                  "🟢 Ready to merge")
                  ("merge_request_blocked"      "🚫 Blocked")
                  ("merge_time"                 "⏱ Waiting for scheduled merge time")
                  ("need_rebase"                "♻️ Needs rebase")
                  ("not_approved"               "🙅 Not enough approvals")
                  ("not_open"                   "🚪 Closed")
                  ("preparing"                  "⚙️ Preparing to merge")
                  ("requested_changes"          "✏️ Changes requested")
                  ("security_policy_violations" "🛡 Security policy violations")
                  ("status_checks_must_pass"    "☑️ Status checks must pass")
                  ("unchecked"                  "❓ Merge checks not run yet")
                  ("locked_paths"               "🔒 Locked file paths block merge")
                  ("locked_lfs_files"           "🔒 Locked LFS files block merge")
                  ("title_regex"                "🏷 Title does not match required pattern"))
                (if mr-review?
                    (format "│ Review :: %s pending, %s sent │ \\[lab-open-merge-request-on-web] → Open in browser, \\[lab-approve-merge-request] → Approve, \\[lab-unapprove-merge-request] → Unapprove, \\[lab-send-review] → Send, \\[lab-new-thread] → New thread, \\[lab-reply-thread] → Reply thread, ..." pending sent)
                  "")))))))

;;;;; Interactive

(async-defun lab--fetch-mr-data (url)
  (let ((mr (lab--parse-merge-request-url url))
        (config (lab--config-for-url url)))
    (let-alist mr
      (let ((mr-p (lab-request-promise
                   (format "projects/%s/merge_requests/%s" .project_id .iid)
                   :%config config))
            (threads-p (lab-request-promise
                        (format "projects/%s/merge_requests/%s/discussions" .project_id .iid)
                        :%collect-all? t
                        :%config config))
            (diffs-p (lab-request-promise
                      (format "projects/%s/merge_requests/%s/diffs" .project_id .iid)
                      :%collect-all? t
                      :%config config
                      ;; Maxing per_page usually ended up with HTTP
                      ;; 500 in my tests. Hence I'm keeping it at the
                      ;; default value for this endpoint
                      :per_page 20))
            (versions-p (lab-request-promise
                         (format "projects/%s/merge_requests/%s/versions" .project_id .iid)
                         :%config config)))
        (list
         (map-merge 'list (await mr-p) mr)
         (await threads-p)
         (await diffs-p)
         (await versions-p))))))

;;;###autoload
(defun lab-open-merge-request-diff (url)
  "Open a diff buffer for given merge request URL.
In this buffer you can use the following functions: See the
`lab-merge-request-diff-prefix-map' for all the possible functions you
can call in the diff buffer.  By default it's bound to C-c ;"
  (interactive (list (read-string "MR: " nil 'lab-merge-request-history)))
  (pcase-let* ((`(,mr ,threads ,diffs ,versions)
                (promise-wait-value (promise-wait lab--promise-timeout (lab--fetch-mr-data url))))
               ;; Current user is needed to determine which comments are editable/deletable by us
               ;; Caching this into a local var so we don't need to request it everytime
               (current-user (alist-get 'username (lab-user))))
    (let ((inhibit-read-only t)
          (buffer-name (format "*lab-diff: %s*" (lab--pretty-mr-name mr))))
      (with-current-buffer (get-buffer-create buffer-name)
        (lab-merge-request-diff-mode)
        (setq-local lab--merge-request-versions versions)
        (setq-local lab--merge-request-url url)
        (setq-local lab--merge-request mr)
        (setq-local lab--merge-request-threads threads)
        (setq-local lab--merge-request-diffs diffs)
        (setq-local lab--current-user current-user)
        (lab--enable-mentions (alist-get 'project_id mr) nil
                              (ignore-errors (lab--current-config)))
        (remove-overlays)
        (erase-buffer)
        (seq-each
         (lambda (fn)
           (funcall
            fn
            ;; This is not the best way to extract the project name,
            ;; we might get an id instead of the real project name but
            ;; as far as our usages concerned, it's always the project
            ;; name.
            :project `(:path ,(url-unhex-string (alist-get 'project_id mr)))
            :mr mr :diffs diffs :threads threads :versions versions))
         lab-open-merge-request-diff-hook)
        (dolist (diff diffs)
          (if (s-blank? (alist-get 'diff diff))
              (error "This diff is too long and GitLab does not provide a way to fetch it programatically, see: https://gitlab.com/gitlab-org/gitlab/-/issues/26731")
            (let ((hunk (lab--format-hunk diff)))
              (add-text-properties 0 (length hunk) `(lab-diff ,diff) hunk)
              (insert hunk))))
        (dolist (thread threads)
          (let* ((notes (alist-get 'notes thread))
                 (first-note (car notes)))
            (when (equal (alist-get 'type first-note) "DiffNote")
              (let-alist first-note
                (let* ((type (or .position.line_range.end.type
                                 (if .position.new_line "new" "old")))
                       (pos (catch 'diff-goto-line-error
                              (lab--diff-goto-line
                               .position.old_path
                               .position.new_path
                               (intern type)
                               (or (alist-get (intern (concat type "_line"))
                                              .position.line_range.end)
                                   (alist-get (intern (concat type  "_line"))
                                              .position))))))
                  (cond
                   ((listp pos) ; can't find the line
                    (message "lab :: Skipping the thread because it's possibly outdated. Cause: %s, Thread: %s" pos thread))
                   ((numberp pos) ; found the correct line
                    (let ((ov (lab--put-comment-overlay
                               (lab--make-comment
                                :status 'other
                                :placement 'top-level
                                :id .id
                                :thread-id (alist-get 'id thread)
                                :beginning (point) :end (pos-eol)
                                :username .author.username :created-at .created_at
                                :content .body
                                :resolved-by .resolved_by.username
                                :resolved-at .resolved_at
                                :children (seq-map (lambda (it)
                                                     (let-alist it
                                                       (lab--make-comment
                                                        :status 'other
                                                        :placement 'reply
                                                        :id .id
                                                        :thread-id (alist-get 'id thread)
                                                        :beginning (point) :end (pos-eol)
                                                        :username .author.username
                                                        :created-at .created_at
                                                        :content .body
                                                        :resolved-by .resolved_by.username
                                                        :resolved-at .resolved_at)))
                                                   (seq-drop notes 1))))))
                      (when .resolved_by.username
                        (lab-collapse-thread-at-point ov))))))))))
        (goto-char 0)
        (read-only-mode)
        (switch-to-buffer buffer-name)))))

(defun lab-new-thread ()
  "Create a new thread at the current line."
  (interactive nil lab-merge-request-diff-mode)
  (lab--put-comment "" (lambda (beg end input)
                         (save-excursion
                           (lab--put-comment-overlay
                            (lab--make-comment
                             :status 'new
                             :placement 'top-level
                             :beginning beg :end end
                             :username "<you>"
                             :content input))))))

(defun lab--reply-thread-diff (ov)
  "Add reply to the thread in diff mode.
You'll be put in a buffer to write your reply which contains all the
other replies in the thread as comments so that you have context and you
can easily copy/paste.

OV is the overlay containing the \\='lab-comment object."
  (when-let* ((ov ov)
              (comment (overlay-get ov 'lab-comment)))
    (lab--put-comment
     (lab--prepare-reply-context comment)
     (lambda (_beg _end input)
       (delete-overlay ov)
       (setf (lab--comment-children comment)
             (append (lab--comment-children comment)
                     (list (lab--make-comment
                            :status 'new
                            :placement 'reply
                            :thread-id (lab--comment-thread-id comment)
                            :username "<you>"
                            :content input))))
       (save-excursion (lab--put-comment-overlay comment))))))

(defun lab--edit-thread-diff (ov)
  "Edit a comment from the thread in diff mode.

If there is only one comment in the thread, edit it directly.  Otherwise
this let's you interactively select which comment to edit.

Edits on existing comments are sent directly to the server, you don't
need to call `lab-send-review'.

OV is the overlay containing the \\='lab-comment object.  When called
interactively, it's automatically selected from the current line.  If
the current line contains multiple threads, then you'll prompted to
select one."
  (when ov
    (let* ((comment (overlay-get ov 'lab-comment))
           (selected (lab--select-from-thread comment))
           (status (lab--comment-status selected)))
      (pcase status
        ('new
         (lab--put-comment
          (concat (lab--prepare-reply-context comment)
                  (lab--comment-content selected))
          (lambda (_beg _end input)
            (delete-overlay ov)
            (setf (lab--comment-content selected) input)
            (lab--put-comment-overlay comment))))
        ('other
         (lab--put-comment
          (lab--comment-content selected)
          (lambda (_beg _end input)
            (let-alist lab--merge-request
              (message "lab :: Editing...")
              (lab-request
               (format "projects/%s/merge_requests/%s/discussions/%s/notes/%s"
                       .project_id .iid (lab--comment-thread-id selected) (lab--comment-id selected))
               :%type "PUT"
               :body input
               :%success (lambda (_data)
                           (setf (lab--comment-content selected) input)
                           (message "lab :: Editing...Done")
                           (delete-overlay ov)
                           (lab--put-comment-overlay comment))
               :%error (lambda (err _)
                         (message "lab :: Failed to edit thread: %s" err)))))))))))

(defun lab--delete-thread-diff (ov)
  "Delete a comment from the thread in diff mode.
If there is only one comment in the thread, delete it directly.
Otherwise this let's you interactively select which comment to delete.

OV is the overlay containing the \\='lab-comment object.  When called
interactively, it's automatically selected from the current line.  If
the current line contains multiple threads, then you'll prompted to
select one."
  (when ov
    (let* ((comment (overlay-get ov 'lab-comment))
           (selected (lab--select-from-thread comment))
           (status (lab--comment-status selected))
           (placement (lab--comment-placement selected)))
      (when (y-or-n-p "Are you sure you want to delete this comment? ")
        (pcase (list status placement)
          ('(new reply)
           (delete-overlay ov)
           (setf (lab--comment-children comment)
                 (seq-remove
                  (lambda (it) (equal it selected))
                  (lab--comment-children comment)))
           (lab--put-comment-overlay comment))
          ('(new top-level)
           (delete-overlay ov))
          ((or '(other reply)
               '(other top-level))
           (let-alist lab--merge-request
             (message "lab :: Deleting...")
             (lab-request
              (format "projects/%s/merge_requests/%s/discussions/%s/notes/%s"
                      .project_id .iid (lab--comment-thread-id selected) (lab--comment-id selected))
              :%type "DELETE"
              :%success (lambda (_data)
                          (message "lab :: Deleting...Done")
                          (delete-overlay ov)
                          (let ((children (lab--comment-children comment)))
                            (setf (lab--comment-children comment)
                                  (seq-remove (lambda (it) (equal it selected))
                                              (lab--comment-children comment)))
                            (cond
                             ((and (length> children 0)
                                   (equal selected comment))
                              (let ((new-parent (seq-first children)))
                                (setf (lab--comment-children new-parent) (seq-drop children 1))
                                (lab--put-comment-overlay new-parent)))
                             ((not (equal selected comment))
                              (lab--put-comment-overlay comment)))
                            (message "lab :: Deleted the comment")))
              :%error (lambda (err _)
                        (message "lab :: Failed to delete the comment: %s" err))))))
        (seq-each (lambda (hook) (funcall hook comment)) lab-delete-comment-hook)))))

(defun lab--resolve-thread-diff (ov)
  "Resolve the thread in diff mode.
OV is the overlay containing the \\='lab-comment object."
  (when-let* ((_ ov)
              (comment (overlay-get ov 'lab-comment))
              (_ (y-or-n-p "Resolve this thread? ")))
    (pcase (lab--comment-status comment)
      ('new (error "You need to send this comment first"))
      ('other (let-alist lab--merge-request
                (lab-request
                 (format "projects/%s/merge_requests/%s/discussions/%s"
                         .project_id .iid (lab--comment-thread-id comment))
                 :resolved "true"
                 :%type "PUT"
                 :%success (lambda (_)
                             (message "lab :: Resolved the thread")
                             (setf (lab--comment-resolved-by comment) "<you>")
                             (setf (lab--comment-resolved-at comment) nil)
                             (delete-overlay ov)
                             (lab--put-comment-overlay comment))
                 :%error (lambda (data _)
                           (message "lab :: Failed to resolve the thread due to %s" data)))))
      (_ (error "Not implemented")))))

(defun lab--unresolve-thread-diff (ov)
  "Unresolve the thread in diff mode.
OV is the overlay containing the \\='lab-comment object."
  (when-let* ((_ ov)
              (comment (overlay-get ov 'lab-comment))
              (_ (y-or-n-p "Unresolve this thread? ")))
    (pcase (lab--comment-status comment)
      ('new (error "You need to send this comment first"))
      ('other (let-alist lab--merge-request
                (lab-request
                 (format "projects/%s/merge_requests/%s/discussions/%s"
                         .project_id .iid (lab--comment-thread-id comment))
                 :resolved "false"
                 :%type "PUT"
                 :%success (lambda (_)
                             (message "lab :: Reopened the thread")
                             (setf (lab--comment-resolved-by comment) nil)
                             (setf (lab--comment-resolved-at comment) nil)
                             (delete-overlay ov)
                             (lab--put-comment-overlay comment))
                 :%error (lambda (data _)
                           (message "lab :: Failed to reopen the thread due to %s" data)))))
      (_ (error "Not implemented")))))

(defun lab--toggle-thread-resolve-status-diff (ov)
  "Toggle between resolved and unresolved states for the thread in diff mode.
OV is the overlay containing the \\='lab-comment object."
  (when-let* ((_ ov)
              (comment (overlay-get ov 'lab-comment)))
    (if (lab--comment-resolved-by comment)
        (lab--unresolve-thread-diff ov)
      (lab--resolve-thread-diff ov))))

(defun lab--thread-collapsed? (ov)
  "Check if the thread overlay OV is collapsed."
  (overlay-get ov 'lab-thread-collapsed))

(defun lab-collapse-thread-at-point (ov)
  "Collapse the thread at point.

OV is the overlay containing the \\='lab-comment object.  When called
interactively, it's automatically selected from the current line.  If
the current line contains multiple threads, then you'll prompted to
select one."
  (interactive (list (lab--comment-overlay-at-point)) lab-merge-request-diff-mode)
  (when ov
    (let* ((comment (overlay-get ov 'lab-comment))
           (ov-string (lab--make-comment-overlay-text
                       (lab--make-comment-header comment)
                       "<!-- collapsed -->"
                       '())))
      (unless (lab--thread-collapsed? ov)
        (overlay-put ov 'lab-thread-original-text (overlay-get ov 'after-string))
        (overlay-put ov 'lab-thread-collapsed t)
        (overlay-put ov 'after-string ov-string)))))

(defun lab-expand-thread-at-point (ov)
  "Expand the collapsed thread at point.

OV is the overlay containing the \\='lab-comment object.  When called
interactively, it's automatically selected from the current line.  If
the current line contains multiple threads, then you'll prompted to
select one."
  (interactive (list (lab--comment-overlay-at-point)) lab-merge-request-diff-mode)
  (when (and ov (lab--thread-collapsed? ov))
    (let ((original-text (overlay-get ov 'lab-thread-original-text)))
      (overlay-put ov 'lab-thread-collapsed nil)
      (overlay-put ov 'lab-thread-original-text nil)
      (overlay-put ov 'after-string original-text))))

(defun lab-toggle-thread-at-point (ov)
  "Toggle collapse/expand state of the thread at point.

OV is the overlay containing the \\='lab-comment object.  When called
interactively, it's automatically selected from the current line.  If
the current line contains multiple threads, then you'll prompted to
select one."
  (interactive (list (lab--comment-overlay-at-point)) lab-merge-request-diff-mode)
  (when ov
    (if (lab--thread-collapsed? ov)
        (lab-expand-thread-at-point ov)
      (lab-collapse-thread-at-point ov))))

(defun lab-collapse-thread-all ()
  "Collapse all threads in the current buffer."
  (interactive nil lab-merge-request-diff-mode)
  (save-excursion
    (dolist (ov (lab--all-comment-overlays-in-buffer))
      (unless (lab--thread-collapsed? ov)
        (lab-collapse-thread-at-point ov))))
  (message "All threads collapsed"))

(defun lab-expand-thread-all ()
  "Expand all collapsed threads in the current buffer."
  (interactive nil lab-merge-request-diff-mode)
  (save-excursion
    (dolist (ov (lab--all-comment-overlays-in-buffer))
      (when (lab--thread-collapsed? ov)
        (lab-expand-thread-at-point ov))))
  (message "All threads expanded"))

(defun lab-send-review ()
  "Send the pending comments to the server."
  (interactive nil lab-merge-request-diff-mode)
  (when (y-or-n-p (format "Do you want to %s send comments to this MR?" lab--pending-comment-count))
    (message "lab :: Sending review...")
    (let ((payloads (cl-loop
                     for comment in (lab--all-comments-in-buffer)
                     when (eq 'new (lab--comment-status comment))
                     collect (save-excursion
                               (pcase (lab--comment-placement comment)
                                 ('top-level (lab--make-new-thread comment))
                                 ('reply (lab--make-new-thread-reply comment))
                                 (other (error "lab.el :: Not a known placement: %s" other)))))))
      (pcase-dolist (`(,comment . ,payload) payloads)
        (apply #'lab-request payload)
        (setf (lab--comment-status comment) 'sent)))
    (message "lab :: Sending review...Done"))
  (seq-each (lambda (hook) (funcall hook)) lab-send-review-hook))

(defun lab-forward-merge-request-thread ()
  "Go to next merge request thread."
  (interactive nil lab-merge-request-diff-mode)
  (let* ((ovs (seq-filter
               #'lab--comment-overlay?
               (overlays-in (point) (point-max))))
         (next (seq-find (lambda (ov) (> (overlay-start ov) (point))) ovs)))
    (if next
        (progn
          (goto-char (overlay-start next))
          (seq-each #'funcall lab-jump-to-thread-hook))
      (user-error "No more threads/comments ahead"))))

(defun lab-backward-merge-request-thread ()
  "Go to previous merge request thread."
  (interactive nil lab-merge-request-diff-mode)
  (let* ((ovs (reverse
               (seq-filter
                #'lab--comment-overlay?
                (overlays-in (point-min) (point)))))
         (prev (seq-find (lambda (ov) (< (overlay-start ov) (point))) ovs)))
    (if prev
        (progn
          (goto-char (overlay-start prev))
          (seq-each #'funcall lab-jump-to-thread-hook))
      (user-error "No more threads/comments behind"))))

;;;;;; Interactive helpers

(defun lab-inspect-merge-request-versions ()
  "Display the *versions* object of the current buffer's merge request.
This is the object returned by the GitLab API.  Useful for development
or if you want to see information that is not exposed in the merge
request diff interface."
  (interactive nil lab-merge-request-diff-mode)
  (lab--inspect-obj lab--merge-request-versions))

(defun lab-inspect-merge-request ()
  "Display the *merge request* object of the current buffer's merge request.
This is the object returned by the GitLab API.  Useful for development
or if you want to see information that is not exposed in the merge
request diff interface."
  (interactive nil lab-merge-request-diff-mode)
  (lab--inspect-obj lab--merge-request))

(defun lab-inspect-merge-request-threads ()
  "Display the *threads* object of the current buffer's merge request.
This is the object returned by the GitLab API.  Useful for development
or if you want to see information that is not exposed in the merge
request diff interface."
  (interactive nil lab-merge-request-diff-mode)
  (lab--inspect-obj lab--merge-request-threads))

(defun lab-inspect-merge-request-diffs ()
  "Display the *diffs* object of the current buffer's merge request.
This is the object returned by the GitLab API.  Useful for development
or if you want to see information that is not exposed in the merge
request diff interface."
  (interactive nil lab-merge-request-diff-mode)
  (lab--inspect-obj lab--merge-request-diffs))

;;;; Merge request overview

(declare-function org-fold-hide-sublevels "org-fold")
(declare-function org-fold-hide-drawer-all "org-fold")
(declare-function org-fold-hide-drawer-all "org-fold")
(declare-function org-up-heading-safe "org")
(declare-function org-back-to-heading "org")
(declare-function org-next-block "org")
(declare-function org-end-of-subtree "org")
(declare-function org-babel-get-src-block-info "ob-core")
(declare-function org-find-entry-with-id "org")
(declare-function org-cut-subtree "org")

(defvar lab-merge-request-overview-prefix-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "a") #'lab-approve-merge-request)
    (define-key map (kbd "u") #'lab-unapprove-merge-request)

    (define-key map (kbd "n") #'lab-add-merge-request-comment)
    (define-key map (kbd "r") #'lab-reply-thread)
    (define-key map (kbd "e") #'lab-edit-thread)
    (define-key map (kbd "x") #'lab-delete-thread)
    (define-key map (kbd "t") #'lab-toggle-thread-resolve-status)

    (define-key map (kbd "o") #'lab-open-merge-request-on-web)
    (define-key map (kbd "im") #'lab-inspect-merge-request)
    (define-key map (kbd "iv") #'lab-inspect-merge-request-versions)
    (define-key map (kbd "it") #'lab-inspect-merge-request-threads)
    (define-key map (kbd "id") #'lab-inspect-merge-request-diffs)
    map))

(defvar lab-merge-request-overview-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c ;") lab-merge-request-overview-prefix-map)
    map))

(define-derived-mode lab-merge-request-overview-mode org-mode "LabMROverview"
  "Mode for viewing GitLab merge request overview with threads and notes."
  :keymap lab-merge-request-overview-mode-map
  (setq-local
   revert-buffer-function
   (lambda (_ignore-auto _noconfirm)
     (lab-open-merge-request-overview lab--merge-request-url))))

(defun lab-open-merge-request-overview (url)
  "Display merge request threads with diffs and notes in an `org-mode' buffer.
Fetches merge request versions, threads, and their associated diff notes
from a GitLab merge request URL.  Shows the threads with individual
notes and diff notes, formatting the diffs as `org-mode' source blocks.
Marks resolvable threads as TODO or DONE based on their resolved status,
and includes author information and timestamps."
  (interactive (list (or lab--merge-request-url
                         (read-string "MR: " nil 'lab-merge-request-history))))
  (let ((mr (lab--parse-merge-request-url url)))
    (with-current-buffer (get-buffer-create (format "*lab-mr-overview: %s*" (lab--pretty-mr-name mr)))
      (erase-buffer)
      (pcase-let*
          ;; TODO: Do not fetch _diffs somehow
          ((`(,mr-info ,mr-threads ,_diffs ,mr-versions)
            (promise-wait-value (promise-wait lab--promise-timeout (lab--fetch-mr-data url))))
           (diff-positions (thread-last
                             mr-threads
                             (seq-map (lambda (thread) (car (alist-get 'notes thread))))
                             (seq-filter (lambda (note) (equal "DiffNote" (alist-get 'type note))))
                             (seq-map (lambda (note) (map-insert (alist-get 'position note) 'comment_id (alist-get 'id note))))))
           (diff-versions (delete-dups
                           (seq-map
                            (lambda (diff-pos)
                              (alist-get 'id (lab--find-mr-version-for-diff-pos diff-pos mr-versions)))
                            diff-positions)))
           (diff-versions-map
            (thread-last
              diff-versions
              (seq-map
               (lambda (diff-version)
                 (let-alist mr
                   (lab-request-promise
                    (format "projects/%s/merge_requests/%s/versions/%s" .project_id .iid diff-version)))))
              (promise-all)
              (promise-wait lab--promise-timeout)
              (promise-wait-value)
              (seq-map-indexed (lambda (elt idx) (cons (nth idx diff-versions) elt))))))
        (lab-merge-request-overview-mode)
        (setq-local lab--merge-request-url url)
        (setq-local lab--merge-request mr-info)
        (setq-local lab--merge-request-versions mr-versions)
        (setq-local lab--merge-request-threads mr-threads)
        (lab--enable-mentions (alist-get 'project_id mr-info) 'highlight
                              (ignore-errors (lab--current-config)))
        (let-alist mr-info
          (insert (format "#+TITLE: GitLab: %s (%s)\n\n" (lab--pretty-mr-name mr) .title))
          (insert (format "[[%s][Open at web]] | " url))
          (insert (format "[[elisp:(lab-open-merge-request-diff \"%s\")][Diff & review]] | " url))
          (insert "[[elisp:(lab-add-merge-request-comment)][Add comment]] | ")
          (insert (format "[[elisp:(lab-open-merge-request-overview \"%s\")][Refresh]]" url))
          (insert "\n\n-----\n\n")
          (insert (format "- MR :: %s → %s, by %s\n" .source_branch .target_branch (lab--format-gitlab-author-org .author)))
          (when .head_pipeline
            (insert "- Last pipeline :: " (s-trim (lab--format-pipeline .head_pipeline))))
          (insert "\n\n")
          (when (and .description (not (s-blank? .description)))
            (insert ":DESCRIPTION:\n"
                    (s-trim (lab--convert-md-to-org .description))
                    "\n:END:"
                    "\n\n")))
        (dolist (thread mr-threads)
          (let* ((invidual? (alist-get 'individual_note thread))
                 (first-note (car (alist-get 'notes thread))))
            (if invidual?
                (let-alist first-note
                  (if .system
                      (pcase-let* ((`(,first-line ,rest)
                                    (s-split-up-to "\n" (lab--convert-md-to-org .body) 1)))
                        (insert "* " (lab--format-gitlab-author-org .author) ": " first-line "\n")
                        (insert ":PROPERTIES:" "\n"
                                ":CREATED_AT: " (lab--format-gitlab-datetime .created_at) "\n"
                                ":UPDATED_AT: " (lab--format-gitlab-datetime .updated_at) "\n"
                                ":END:" "\n"
                                (or rest "")
                                "\n"))
                    (insert "* " (lab--format-gitlab-author-org .author)
                            " commented [[elisp:(lab-reply-thread)][Reply]]\n")
                    (insert ":PROPERTIES:" "\n"
                            ":ID: " (alist-get 'id thread) "\n"
                            ":TYPE: thread\n"
                            ":CREATED_AT: " (lab--format-gitlab-datetime .created_at) "\n"
                            ":UPDATED_AT: " (lab--format-gitlab-datetime .updated_at) "\n"
                            ":END:" "\n")
                    (insert "#+begin_src " (lab--input-mode-src-block-language)
                            "\n" .body "\n#+end_src\n\n")))
              (insert "*"
                      (pcase (list (alist-get 'resolvable first-note)
                                   (alist-get 'resolved first-note))
                        ('(t t) " DONE")
                        ('(t nil) " TODO")
                        (_ ""))
                      " " (lab--format-gitlab-author-org (alist-get 'author first-note)) ": created a thread"
                      "\n")
              (insert ":PROPERTIES:" "\n"
                      ":ID: " (alist-get 'id thread) "\n"
                      ":TYPE: thread\n"
                      ":END:" "\n")
              (seq-do-indexed
               (lambda (note idx)
                 (let-alist note
                   (when (and (equal .type "DiffNote") (eq idx 0))
                     (let* ((mr-ver (alist-get 'id (lab--find-mr-version-for-diff-pos .position mr-versions)))
                            (diff-ver (alist-get mr-ver diff-versions-map)))
                       (insert "** Diff: =" (or
                                             (alist-get 'new_path .position)
                                             (alist-get 'old_path .position))
                               "=\n")
                       (insert "#+begin_src diff\n")
                       (insert (lab--format-hunk
                                (seq-find
                                 (lambda (diff)
                                   (and
                                    (equal (alist-get 'old_path diff) (alist-get 'old_path .position))
                                    (equal (alist-get 'new_path diff) (alist-get 'new_path .position))))
                                 (alist-get 'diffs diff-ver))))
                       (insert "\n#+end_src\n\n")))
                   (insert "** " (lab--format-gitlab-author-org .author)
                           "\n"
                           ":PROPERTIES:" "\n"
                           ":ID: " (number-to-string .id) "\n"
                           ":CREATED_AT: " (lab--format-gitlab-datetime .created_at) "\n"
                           ":UPDATED_AT: " (lab--format-gitlab-datetime .updated_at) "\n"
                           ":TYPE: note\n"
                           ":END:" "\n")
                   (insert "#+begin_src " (lab--input-mode-src-block-language)
                           "\n" .body "\n" "#+end_src" "\n\n")))
               (alist-get 'notes thread)))))
        (org-fold-hide-drawer-all)
        (org-fold-hide-sublevels 1)
        (goto-char (point-min))
        (lab-merge-request-diff-mode-update-header)
        (add-hook
         'org-after-todo-state-change-hook
         #'lab--handle-overview-org-state-change
         nil t)
        (switch-to-buffer (current-buffer))))))

(defun lab-add-merge-request-comment ()
  "Add a top-level comment to the merge request in the current overview buffer."
  (interactive nil lab-merge-request-overview-mode)
  (let ((buf (current-buffer))
        (url lab--merge-request-url))
    (lab--user-input
     :mode lab-input-mode
     :buffer-name "*lab-merge-request-comment*"
     :on-accept
     (lambda (input)
       (with-current-buffer buf
         (let-alist lab--merge-request
           (message "lab :: Adding comment...")
           (lab-request
            (format "projects/%s/merge_requests/%s/notes" .project_id .iid)
            :%type "POST"
            :%headers '(("Content-Type" . "application/json"))
            :%data (json-encode `((body . ,input)))
            :%success
            (lambda (_comment)
              (with-current-buffer buf
                (lab-open-merge-request-overview url))
              (message "lab :: Adding comment...Done"))
            :%error
            (lambda (err _)
              (message "lab :: Failed to add comment: %s" err)))))))))

(declare-function org-element-at-point "org-element")
(declare-function org-element-property "org-element")
(declare-function org-element-type "org-element")
(declare-function org-entry-get "org")

(defun lab--overview-thread-id (&optional fail?)
  (let* ((id (save-excursion
               (cond
                ((equal (org-entry-get nil "TYPE" t) "thread")
                 (org-entry-get nil "ID" t))
                ((and (org-up-heading-safe)
                      (equal (org-entry-get nil "TYPE" t) "thread"))
                 (org-entry-get nil "ID" t))))))
    (when (and fail? (not id))
      (user-error "Point is not on a thread"))
    id))

(defun lab--overview-note-at-point (&optional fail?)
  "Return (THREAD-ID NOTE-ID BODY) for the note at point in an overview buffer.
Returns nil if point is not inside a note source block.  If FAIL? is non
nil, fail if we are not on a note."
  (when-let* ((thread-id (lab--overview-thread-id fail?))
              (note-id (when (equal (org-entry-get nil "TYPE" t) "note")
                         (org-entry-get nil "ID" t)))
              (body (save-excursion
                      (save-restriction
                        (org-back-to-heading nil)
                        (ignore-errors (org-next-block 1))
                        (when (re-search-forward
                               "^#\\+begin_src\\(?:\\s-\\|$\\)"
                               (save-excursion (org-end-of-subtree t) (point)) t)
                          (and-let* ((info (org-babel-get-src-block-info)))
                            (nth 1 info)))))))
    (when (and fail? (not (and thread-id note-id body)))
      (user-error "Point is not on a note"))
    (list thread-id note-id body)))

(defun lab--delete-thread-overview ()
  "Delete the note at point in the merge request overview buffer."
  (unless lab--merge-request
    (user-error "Not in a merge request overview buffer"))
  (pcase-let* ((`(,thread-id ,note-id) (lab--overview-note-at-point 'fail))
               (buf (current-buffer)))
    (when (y-or-n-p "Are you sure you want to delete this note? ")
      (let-alist lab--merge-request
        (message "lab :: Deleting...")
        (lab-request
         (format "projects/%s/merge_requests/%s/discussions/%s/notes/%s"
                 .project_id .iid thread-id note-id)
         :%type "DELETE"
         :%success (lambda (_data)
                     (with-current-buffer buf
                       (if (goto-char (org-find-entry-with-id note-id))
                           (org-cut-subtree)
                         (lab-open-merge-request-overview lab--merge-request-url)))
                     (message "lab :: Deleting...Done"))
         :%error (lambda (err _)
                   (message "lab :: Failed to delete the note: %s" err)))))))

(defun lab--edit-thread-overview ()
  "Edit the note at point in the merge request overview buffer."
  (unless lab--merge-request
    (user-error "Not in a merge request overview buffer"))
  (pcase-let* ((`(,thread-id ,note-id ,note-body) (lab--overview-note-at-point 'fail)))
    (when (y-or-n-p "Are you sure you want to edit this note? ")
      (let-alist lab--merge-request
        (message "lab :: Editing...")
        (lab-request
         (format "projects/%s/merge_requests/%s/discussions/%s/notes/%s"
                 .project_id .iid thread-id note-id)
         :%type "PUT"
         :body note-body
         :%success (lambda (_data)
                     (message "lab :: Edited...Done"))
         :%error (lambda (err _)
                   (message "lab :: Failed to edit the note: %s" err)))))))

(defun lab--reply-thread-overview ()
  "Add a reply to the thread at point in the merge request overview buffer."
  (unless lab--merge-request
    (user-error "Not in a merge request overview buffer"))
  (let ((thread-id (lab--overview-thread-id 'fail))
        (buf (current-buffer)))
    (lab--user-input
     :mode lab-input-mode
     :buffer-name "*lab-reply*"
     :on-accept
     (lambda (input)
       (let-alist lab--merge-request
         (message "lab :: Adding note...")
         (lab-request
          (format "projects/%s/merge_requests/%s/discussions/%s/notes"
                  .project_id .iid thread-id)
          :%type "POST"
          :%headers '(("Content-Type" . "application/json"))
          :%data (json-encode `((body . ,input)))
          :%success
          (lambda (note)
            (with-current-buffer buf
              (save-excursion
                (goto-char (org-find-entry-with-id thread-id))
                (org-end-of-subtree t)
                (insert "\n** " (lab--format-gitlab-author-org (alist-get 'author note))
                        "\n"
                        ":PROPERTIES:" "\n"
                        ":ID: " (number-to-string (alist-get 'id note)) "\n"
                        ":CREATED_AT: " (lab--format-gitlab-datetime (alist-get 'created_at note)) "\n"
                        ":UPDATED_AT: " (lab--format-gitlab-datetime (alist-get 'updated_at note)) "\n"
                        ":TYPE: note\n"
                        ":END:" "\n")
                (insert "#+begin_src " (lab--input-mode-src-block-language)
                        "\n" (alist-get 'body note) "\n#+end_src\n")))
            (message "lab :: Adding note...Done"))
          :%error
          (lambda (err _)
            (message "lab :: Failed to add note: %s" err))))))))

(defun lab--resolve-thread-overview (&optional no-confirm)
  "Resolve the thread at point in the merge request overview buffer.
If NO-CONFIRM is non-nil, do not ask for confirmation."
  (unless lab--merge-request
    (user-error "Not in a merge request overview buffer"))
  (let ((thread-id (lab--overview-thread-id 'fail)))
    (when (or no-confirm (y-or-n-p "Resolve this thread? "))
      (let-alist lab--merge-request
        (lab-request
         (format "projects/%s/merge_requests/%s/discussions/%s"
                 .project_id .iid thread-id)
         :resolved "true"
         :%type "PUT"
         :%success (lambda (_)
                     (message "lab :: Resolved the thread"))
         :%error (lambda (data _)
                   (message "lab :: Failed to resolve the thread due to %s" data)))))))

(defun lab--unresolve-thread-overview (&optional no-confirm)
  "Unresolve the thread at point in the merge request overview buffer.
If NO-CONFIRM is non-nil, do not ask for confirmation."
  (unless lab--merge-request
    (user-error "Not in a merge request overview buffer"))
  (let ((thread-id (lab--overview-thread-id 'fail)))
    (when (or no-confirm (y-or-n-p "Unresolve this thread? "))
      (let-alist lab--merge-request
        (lab-request
         (format "projects/%s/merge_requests/%s/discussions/%s"
                 .project_id .iid thread-id)
         :resolved "false"
         :%type "PUT"
         :%success (lambda (_)
                     (message "lab :: Unresolved the thread"))
         :%error (lambda (data _)
                   (message "lab :: Failed to unresolve the thread due to %s" data)))))))

(defun lab--toggle-thread-resolve-status-overview ()
  "Toggle between resolved and unresolved states for the thread in overview mode."
  (unless lab--merge-request
    (user-error "Not in a merge request overview buffer"))
  (let ((state (org-entry-get nil "TODO")))
    (if (equal state "DONE")
        (lab--unresolve-thread-overview)
      (lab--resolve-thread-overview))))

(defvar org-state)
(defun lab--handle-overview-org-state-change ()
  "Manage resolved status of threads through header TODO states."
  (cond
   ((equal org-state "DONE")
    (lab--resolve-thread-overview 'no-confirm))
   ((equal org-state "TODO")
    (lab--unresolve-thread-overview 'no-confirm))))

(defun lab--format-gitlab-author-org (author)
  (let-alist author
    (concat "[[" .web_url "][" .username "]]" )))

(defun lab--format-gitlab-datetime (datetime)
  (format-time-string "%Y-%m-%d %a %H:%M" (date-to-time datetime)))

(defun lab--find-mr-version-for-diff-pos (diff-pos mr-versions)
  (seq-find
   (lambda (mr-ver)
     (and (equal (alist-get 'base_sha diff-pos) (alist-get 'base_commit_sha mr-ver))
          (equal (alist-get 'start_sha diff-pos) (alist-get 'start_commit_sha mr-ver))
          (equal (alist-get 'head_sha diff-pos) (alist-get 'head_commit_sha mr-ver))))
   mr-versions))

(defun lab--convert-md-to-org (body)
  "Convert markdown BODY to Org.
This only does what's required for the merge request thread messages,
very simple conversion."
  (thread-last
    (s-replace-regexp "<[^>]+>" "" body)
    (s-replace-regexp "`\\([^`\n]+\\)`" "~\\1~")
    (s-replace-regexp "\\*\\*\\([^\\*\n]+\\)\\*\\*" "/\\1/")
    (replace-regexp-in-string
     "\\[\\([^]]+\\)\\](\\([^\\)]+\\))"
     (format "[[%s/\\2][\\1]]" (lab--current-host)))))

;;;; Merge request overview & diff shared functionality

(defalias 'lab-edit-note #'lab-edit-thread)
(defalias 'lab-delete-note #'lab-delete-thread)
(defalias 'lab-reply-note #'lab-reply-thread)

(defun lab-edit-thread ()
  "Edit current note or a note from the thread."
  (interactive)
  (cond
   ((derived-mode-p 'lab-merge-request-diff-mode)
    (lab--edit-thread-diff (lab--comment-overlay-at-point)))
   ((derived-mode-p 'lab-merge-request-overview-mode)
    (lab--edit-thread-overview))
   (t
    (user-error "Not in a merge request buffer"))))

(defun lab-delete-thread ()
  "Delete the current note or a note from the thread."
  (interactive)
  (cond
   ((derived-mode-p 'lab-merge-request-diff-mode)
    (lab--delete-thread-diff (lab--comment-overlay-at-point)))
   ((derived-mode-p 'lab-merge-request-overview-mode)
    (lab--delete-thread-overview))
   (t
    (user-error "Not in a merge request buffer"))))

(defun lab-reply-thread ()
  "Add a reply to the current thread."
  (interactive nil lab-merge-request-diff-mode lab-merge-request-overview-mode)
  (cond
   ((derived-mode-p 'lab-merge-request-diff-mode)
    (lab--reply-thread-diff (lab--comment-overlay-at-point)))
   ((derived-mode-p 'lab-merge-request-overview-mode)
    (lab--reply-thread-overview))
   (t
    (user-error "Not in a merge request buffer"))))

(defun lab-resolve-thread ()
  "Resolve the current thread."
  (interactive nil lab-merge-request-diff-mode lab-merge-request-overview-mode)
  (cond
   ((derived-mode-p 'lab-merge-request-diff-mode)
    (lab--resolve-thread-diff (lab--comment-overlay-at-point)))
   ((derived-mode-p 'lab-merge-request-overview-mode)
    (lab--resolve-thread-overview))
   (t
    (user-error "Not in a merge request buffer"))))

(defun lab-unresolve-thread ()
  "Unresolve the current thread."
  (interactive nil lab-merge-request-diff-mode lab-merge-request-overview-mode)
  (cond
   ((derived-mode-p 'lab-merge-request-diff-mode)
    (lab--unresolve-thread-diff (lab--comment-overlay-at-point)))
   ((derived-mode-p 'lab-merge-request-overview-mode)
    (lab--unresolve-thread-overview))
   (t
    (user-error "Not in a merge request buffer"))))

(defun lab-toggle-thread-resolve-status ()
  "Toggle between resolved and unresolved states for the thread."
  (interactive nil lab-merge-request-diff-mode lab-merge-request-overview-mode)
  (cond
   ((derived-mode-p 'lab-merge-request-diff-mode)
    (lab--toggle-thread-resolve-status-diff (lab--comment-overlay-at-point)))
   ((derived-mode-p 'lab-merge-request-overview-mode)
    (lab--toggle-thread-resolve-status-overview))
   (t
    (user-error "Not in a merge request buffer"))))

(defun lab-open-merge-request-on-web ()
  "View the current merge request on web interface."
  (interactive nil lab-merge-request-diff-mode lab-merge-request-overview-mode)
  (browse-url lab--merge-request-url))

(defun lab-approve-merge-request ()
  (interactive nil lab-merge-request-diff-mode lab-merge-request-overview-mode)
  (let-alist lab--merge-request
    (lab-request
     (format "projects/%s/merge_requests/%s/approve" .project_id .iid)
     :%type "POST"
     :%success (lambda (_)
                 (message "lab :: Approved"))
     :%error (lambda (data response)
               (if (= 409 (request-response-status-code response))
                   (message (substitute-command-keys "lab :: You are currently on an older version of this MR, refresh (\\[revert-buffer]) and then try to approve"))
                 (message "lab :: Failed to approve: %s" data)))
     :sha (let-alist (car lab--merge-request-versions) .head_commit_sha))))

(defun lab-unapprove-merge-request ()
  (interactive nil lab-merge-request-diff-mode lab-merge-request-overview-mode)
  (let-alist lab--merge-request
    (lab-request
     (format "projects/%s/merge_requests/%s/unapprove" .project_id .iid)
     :%success (lambda (_)
                 (message "lab :: Unapproved"))
     :%type "POST")))

;;;; TODOs:

(lab--define-actions-for todo
  :formatter #'lab--format-todo
  :keymap
  ((?o "Open"
       (lab--open-web-url .target_url))
   (?d "Mark as done" (lab-request
                       (format "todos/%s/mark_as_done" .id)
                       :%type "POST"))
   (?i "Inspect"
       (lab--inspect-obj it))))

(defun lab-list-todos ()
  "List all todos for current user."
  (interactive)
  (lab-todo-select-and-act-on
   (lab-request "todos")))

(defun lab-mark-done-all-todos ()
  "Mark all todos as done."
  (interactive)
  (lab-request
   "todos/mark_as_done"
   :%type "POST"))

;;;; Org-mode integration

(declare-function org-table-align "org")

(defun org-dblock-write:lab-merge-requests (params)
  "Fetch and draw a table of merge requests based on PARAMS.
PARAMS is an plist where the keys are:

- :HEADERS is a list of headers for the table, each item is a
  JSON path like string for fetching value from the GitLab
  response.  The default is \\='(\"state\" \"title\"
  \"author.username\").

- :TYPE is the type of the request, possible values are `mine',
  `review', `group', `project'.  `review' fetches merge requests where
  you are assigned as a reviewer.  `mine' fetches the merge requests
  that is either created by you or assigned to you.  `group' fetches the
  merge requests that are opened under your GitLab group.  By default
  `lab-group' is used as your group, or you can also supply :GROUP
  parameter to override it.  `project' fetches merge requests that
  belongs to current project or you can use
  :PROJECT to override it.  It should be either GitLab project id
  or project path like \"a-group-name/project\".

- :STATE is the state of the merge requests. Possible states are
  `opened', `closed', `merged' or `all'.  Default is `opened'.

- :SCOPE is the scope of the merge requests.  Please see GitLab
  API documentation for more information.  The default is `all'.
  This parameter only applies to `group' and `project' types.

- :LIMIT is the maximum count of results.  By default it's
  `lab-result-count'.  The maximum is
  `lab--max-per-page-result-count'.

- For :GROUP and :PROJECT, see the explanation for :TYPE."
  (let* ((headers (or (plist-get params :headers) '("state" "title" "author.username")))
         ;; Possible types: mine, review, group, project
         (type (or (plist-get params :type) 'mine))
         ;; Possible states :: opened, closed, locked, merged, all
         (state (or (plist-get params :state) 'opened))
         (scope (or (plist-get params :scope) 'all))
         ;; TODO (or ... current-project?)
         (project (or (plist-get params :project)))
         (lab-result-count (or (plist-get params :limit) lab-result-count))
         (mrs
          (pcase type
            ('mine (lab--sort-by-latest-updated
                    `(,@(lab-request
                         "merge_requests"
                         :scope 'created_by_me
                         :state state)
                      ,@(lab-request
                         "merge_requests"
                         :scope 'assigned_to_me
                         :state state))))
            ('review (lab--sort-by-latest-updated
                      (lab-request
                       "merge_requests"
                       :scope 'reviews_for_me
                       :state state)))
            ('group (let ((group (url-hexify-string
                                 (or (plist-get params :group) (lab--current-group)))))
                      (lab--sort-by-latest-updated
                       (lab-request
                        (format "groups/%s/merge_requests" group)
                        :scope scope
                        :state state))))
            ;; TODO: Maybe also add branch? :source_branch (or branch (lab-git-current-branch))
            ('project (lab-request
                       (format "projects/%s/merge_requests" (or project "#{project}"))
                       :scope scope
                       :state state)))))
    (insert "|")
    (seq-do
     (lambda (it ) (insert (s-titleize (s-replace-all '(("_" . " ") ("." . " ")) it)) "|"))
     headers)
    (insert "\n|--")
    (seq-do
     (lambda (mr)
       (insert "\n|")
       (seq-do
        (lambda (header)
          (insert
           (let ((val (s-replace "|" "ǀ" (lab--alist-path-get (mapcar (lambda (it) (intern it)) (s-split "\\." header)) mr))))
             (format "%s"
                     (if (equal header "title")
                         (format "[[%s][%s]]" (alist-get 'web_url mr) val)
                       val)))
           "|"))
        headers))
     mrs)
    (org-table-align)))

;;;; Formatters & other helpers:

(defun lab--format-merge-request-title (mr)
  (format "[%-15s | %-6s => %-15s] %s"
          (propertize
           (thread-last
             (alist-get 'web_url mr)
             (s-chop-prefix (lab--current-host))
             (s-split "/-/merge_requests/")
             (car)
             (s-split "/")
             (lab-last-item)
             (s-truncate 15))
           'face '(:weight thin))
          (propertize (alist-get 'state mr)
                      'face '(:weight thin :slant italic))
          (propertize (s-truncate 15 (alist-get 'name (alist-get 'author mr)))
                      'face 'italic)
          (propertize (alist-get 'title mr)
                      'face 'bold)))

(defun lab--format-project-title (project)
  (alist-get 'name_with_namespace project))

(defun lab--format-todo (todo)
  (let* ((time (lab--time-ago (date-to-time (alist-get 'created_at todo))))
         (person (alist-get 'username (alist-get 'author todo)))
         (type (alist-get 'target_type todo))
         (project-name (alist-get 'name (alist-get 'project todo)))
         (group-name (alist-get 'name (alist-get 'group todo)))
         (title (alist-get 'title (alist-get 'target todo)))
         (name (pcase type
                 ("Issue" (format "%s#%s" project-name title))
                 ("MergeRequest" (format "%s!%s" project-name title))
                 ("Epic" (format "%s/%s" group-name title))
                 (_ title))))
    (format "%-15s: %s@%s:%s %s"
            time
            (propertize person 'face '(:weight thin :slant italic))
            (alist-get 'target_type todo)
            (propertize name 'face 'bold)
            (alist-get 'body todo))))

(defun lab--fontify-status (status)
  (propertize
   (upcase status) 'face
   `(:foreground ,(pcase (downcase status)
                    ("created" "blue")
                    ("running" "yellow")
                    ("failed" "red")
                    ("success" "green")
                    ("manual" "orange")))))

(defun lab--format-pipeline (it)
  (let-alist it
    (format
     "%8s | %8s, %6s → %s%s (%s)%s"
     (lab--fontify-status .status)
     .id .source .ref
     (if .merge_request_title
         (format " :: %s" (propertize .merge_request_title 'face 'bold))
       "")
     (lab--time-ago (date-to-time .updated_at))
     (if .user (format " by %s" (alist-get 'username .user)) ""))))

(defun lab--format-job (it)
  (let-alist it
    (format
     "%8s | %8s, %15s on %s%s"
     (lab--fontify-status .status) .id (propertize .name 'face 'bold) .ref
     (if .user
         (format " by %s"  (propertize (alist-get 'username .user) 'face 'italic))
       ""))))

(defun lab--clone-url-path-selector ()
  (pcase lab-clone-method
    ('ssh 'ssh_url_to_repo)
    ('https 'https_url_to_repo)))

(defun lab--sort-by-field (field lst)
  (seq-sort
   (lambda (o1 o2) (string> (alist-get field o1) (alist-get field o2)))
   lst))

(defun lab--sort-by-latest-updated (lst)
  (lab--sort-by-field 'updated_at lst))

(defun lab--serialize-yaml-value (val)
  (pcase val
    ((or 't "t" "true" "yes") "true")
    ((or "false" "no" :json-false :false 'nil) "false")
    (_ val)))

(defun lab--deserialize-yaml-value (val)
  (pcase val
    ((or 't "t" "true" "yes") t)
    ((or "false" "nil" "no" ":json-false" ":false") "false")
    (_ val)))

(defun lab--time-ago (past)
  (let* ((intervals '((31536000 . "year")
                      (2592000 . "month")
                      (86400 . "day")
                      (3600 . "hour")
                      (60 . "minute")
                      (1 . "second")
                      (0 . "now")))
         (secs (floor (-
                       (string-to-number (format-time-string "%s"))
                       (string-to-number (format-time-string "%s" past)))))
         (int (seq-find (lambda (it) (< (car it) secs)) intervals))
         (count (floor (/ secs (car int)))))
    (format
     "%s %s%s ago"
     count (cdr int) (if (> count 1) "s" ""))))

(defun lab--projid-for-job (job)
  (or (alist-get 'project_id job) (alist-get 'project_id (alist-get 'pipeline job))))

(declare-function alert "alert")
(defun lab--alert (msg)
  (message ">> lab.el :: %s" msg)
  (when (require 'alert nil t)
    (alert msg :title "lab.el")))

;;;; @mention completion and highlighting:

(defconst lab--mention-regexp
  "\\(?:^\\|[^a-zA-Z0-9._+-]\\)\\(@\\([a-zA-Z0-9._-]*[a-zA-Z0-9_-]\\)\\)"
  "Regexp matching a GitLab `@username' mention.
Group 1 is `@user', group 2 is `user'.")

(defvar lab--project-members-cache (make-hash-table :test #'equal)
  "Map of (HOST . PROJECT-ID) to ((USERNAME . NAME) ...), cached until refreshed.")

(defvar lab--project-members-inflight (make-hash-table :test #'equal)
  "Map of (HOST . PROJECT-ID) to pending callbacks for in-flight member fetches.")

(defvar-local lab--mention-project-id nil
  "GitLab project ID or hexified path associated with the current buffer.")

(defvar-local lab--mention-host nil
  "Cached GitLab host associated with the current buffer for mention lookups.")

(defun lab--mention-project-id ()
  "Return the GitLab project ID or hexified path for the current buffer, or nil."
  (or lab--mention-project-id
      (and (bound-and-true-p lab--merge-request)
           (alist-get 'project_id lab--merge-request))
      (ignore-errors (lab--project-path t))))

(defun lab--project-members-cache-key (&optional project-id)
  "Return the `lab--project-members-cache' key for PROJECT-ID or current buffer."
  (when-let* ((pid (or project-id (lab--mention-project-id)))
              (host (or lab--mention-host
                        (ignore-errors (lab--current-host)))))
    (cons host pid)))

(defun lab--parse-project-members (members)
  "Convert GitLab MEMBERS objects into active deduplicated (USERNAME . NAME) pairs."
  (cl-delete-duplicates
   (delq nil
         (mapcar (lambda (member)
                   (let-alist member
                     (and (stringp .username)
                          (not (string-empty-p .username))
                          (not (member .state '("blocked" "banned" "deactivated")))
                          (cons .username (if (stringp .name) .name "")))))
                 members))
   :key #'car :test #'equal :from-end t))

(defun lab--cached-project-members (&optional project-id)
  "Return cached (USERNAME . NAME) pairs for PROJECT-ID without network I/O."
  (when-let* ((key (lab--project-members-cache-key project-id))
              (entry (gethash key lab--project-members-cache 'miss))
              ((not (eq entry 'miss))))
    entry))

(defun lab--fetch-project-members-async (project-id &optional callback config)
  "Fetch GitLab members for PROJECT-ID asynchronously, then invoke CALLBACK."
  (when-let* ((key (lab--project-members-cache-key project-id)))
    (if (gethash key lab--project-members-inflight)
        (when callback
          (push callback (gethash key lab--project-members-inflight)))
      (puthash key (and callback (list callback)) lab--project-members-inflight)
      (lab--request
       (format "projects/%s/members/all" project-id)
       :per_page lab--max-per-page-result-count :%collect-all? t :%config config
       :%success
       (lambda (data)
         (let ((users (lab--parse-project-members data))
               (cbs (nreverse (gethash key lab--project-members-inflight))))
           (puthash key users lab--project-members-cache)
           (remhash key lab--project-members-inflight)
           (dolist (cb cbs) (funcall cb users))))
       :%error
       (lambda (&rest _) (remhash key lab--project-members-inflight))))))

(defun lab--refresh-mention-buffers (project-id)
  "Re-fontify and re-render mentions in live buffers for PROJECT-ID."
  (dolist (buf (buffer-list))
    (when (buffer-live-p buf)
      (with-current-buffer buf
        (when (equal (lab--mention-project-id) project-id)
          (font-lock-flush)
          (when (derived-mode-p 'lab-merge-request-diff-mode)
            (let ((lab--mention-project-id project-id))
              (dolist (ov (lab--all-comment-overlays-in-buffer))
                (unless (lab--thread-collapsed? ov)
                  (let ((comment (overlay-get ov 'lab-comment)))
                    (delete-overlay ov)
                    (save-excursion (lab--put-comment-overlay comment))))))))))))

;;;###autoload
(defun lab-refresh-project-members (&optional all)
  "Re-sync cached GitLab members for the current project, or ALL with prefix arg."
  (interactive "P")
  (let* ((pid (unless all (lab--mention-project-id)))
         (cfg (ignore-errors (lab--current-config)))
         (pids (if pid
                   (list pid)
                 (delete-dups (mapcar #'cdr (hash-table-keys lab--project-members-cache))))))
    (dolist (proj pids)
      (when-let* ((key (lab--project-members-cache-key proj)))
        (remhash key lab--project-members-cache))
      (lab--fetch-project-members-async
       proj
       (lambda (users)
         (lab--refresh-mention-buffers proj)
         (when pid
           (message "Refreshed %d GitLab members" (length users))))
       cfg))
    (unless pid
      (message "Refreshing GitLab members for %d cached project(s)" (length pids)))))

(defun lab-mention-capf ()
  "Complete `@mentions' with the current GitLab project's cached members.
When the member cache is cold, triggers an asynchronous fetch instead of
blocking completion."
  (when (looking-back "\\(?:^\\|[^a-zA-Z0-9._+-]\\)@\\([a-zA-Z0-9._-]*\\)"
                      (line-beginning-position))
    (let ((beg (match-beginning 1))
          (end (match-end 1)))
      (if-let* ((users (lab--cached-project-members)))
          (list beg end users
                :annotation-function
                (lambda (login)
                  (let ((name (cdr (assoc login users))))
                    (when (and (stringp name) (not (string-empty-p name)))
                      (concat "  " (propertize name 'face 'font-lock-doc-face)))))
                :exclusive 'no)
        (when-let* ((pid (lab--mention-project-id)))
          (lab--fetch-project-members-async
           pid (lambda (_) (lab--refresh-mention-buffers pid))
           (ignore-errors (lab--current-config))))
        nil))))

(defun lab--mention-face (&optional project-id username users)
  "Return the highlight face for USERNAME (or match group 2) in PROJECT-ID.
When USERS is supplied, reuse it instead of querying the cache."
  (let ((members (or users (lab--cached-project-members project-id)))
        (name (or username (match-string-no-properties 2))))
    (if (or (null members) (assoc name members))
        'lab-mention-face
      'lab-mention-unknown-face)))

(defun lab--fontify-mentions (str &optional project-id)
  "Return STR with `@username' mentions highlighted for PROJECT-ID."
  (let ((pos 0)
        (len (length str))
        (users (lab--cached-project-members project-id)))
    (while (and (< pos len) (string-match lab--mention-regexp str pos))
      (let* ((mbeg (match-beginning 1))
             (mend (match-end 1))
             (user (match-string-no-properties 2 str))
             (existing (get-text-property mbeg 'face str)))
        (unless (memq existing '(markdown-inline-code-face markdown-code-face))
          (put-text-property mbeg mend 'face (lab--mention-face project-id user users) str)))
      (setq pos (match-end 1))))
  str)

(defun lab--enable-mentions (project-id &optional mode config)
  "Warm GitLab member cache for PROJECT-ID; MODE enables `highlight' or `capf'."
  (when project-id
    (setq-local lab--mention-project-id project-id)
    (setq-local lab--mention-host
                (or (plist-get config :host)
                    (ignore-errors (lab--current-host))))
    (when mode
      (font-lock-add-keywords
       nil `((,lab--mention-regexp (1 (lab--mention-face) t))) 'append)
      (font-lock-flush))
    (when (eq mode 'capf)
      (add-hook 'completion-at-point-functions #'lab-mention-capf -10 t))
    (unless (lab--cached-project-members project-id)
      (lab--fetch-project-members-async
       project-id (lambda (_) (lab--refresh-mention-buffers project-id)) config))))

(defun lab--enable-commit-mentions ()
  "Enable GitLab `@mention' completion and highlighting in GitLab commit messages."
  (let ((remote (lab-git-get-config "remote.origin.url"))
        (host (when-let* ((current (ignore-errors (lab--current-host))))
                (url-host (url-generic-parse-url current)))))
    (when (and (not (s-blank? remote))
               host
               (string-match-p (regexp-quote host) remote))
      (when-let* ((pid (ignore-errors (lab--project-path t))))
        (lab--enable-mentions pid 'capf (ignore-errors (lab--current-config)))))))

;;;###autoload
(define-minor-mode lab-commit-mentions-mode
  "Global minor mode enabling GitLab `@mention' completion in commit buffers."
  :global t
  :group 'lab
  (if lab-commit-mentions-mode
      (add-hook 'git-commit-mode-hook #'lab--enable-commit-mentions)
    (remove-hook 'git-commit-mode-hook #'lab--enable-commit-mentions)))

(provide 'lab)

;;; lab.el ends here
