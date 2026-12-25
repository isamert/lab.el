;;; lab-test.el --- ERT tests for lab.el -*- lexical-binding: t; -*-

;;; Commentary:

;; Functional and performance tests for `lab.el' `@mention' completion
;; and highlighting.

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'lab)

(defvar git-commit-mode-hook)

(defconst lab-test--host "https://gitlab.example.com")

(defmacro lab-test--with-member-cache (project-id members &rest body)
  "Run BODY with `lab-config' and MEMBERS cached for PROJECT-ID."
  (declare (indent 2))
  `(let ((lab-config (list (list :host lab-test--host :token "t")))
         (lab--project-members-cache (make-hash-table :test #'equal))
         (lab--project-members-inflight (make-hash-table :test #'equal)))
     (when ,members
       (puthash (cons lab-test--host ,project-id) ,members
                lab--project-members-cache))
     ,@body))

(ert-deftest lab-test-parse-project-members ()
  "Filter inactive/empty users and deduplicate keeping first entry."
  (let ((parsed (lab--parse-project-members
                 '(((username . "alice") (name . "Alice A") (state . "active"))
                   ((username . "bob") (name . "Bob B") (state . "blocked"))
                   ((username . "dave") (name . "Dave D") (state . "deactivated"))
                   ((username . "carol") (name . nil) (state . "active"))
                   ((username . "alice") (name . "Alice Dup") (state . "active"))
                   ((username . "") (name . "Empty") (state . "active"))))))
    (should (equal parsed '(("alice" . "Alice A") ("carol" . ""))))))

(ert-deftest lab-test-fontify-mentions ()
  "Highlight known vs unknown mentions while skipping code faces and emails."
  (lab-test--with-member-cache 42 '(("alice" . "Alice"))
    (let* ((input (concat "hi @alice and @ghost and "
                          (propertize "@alice" 'face 'markdown-inline-code-face)
                          " a@b.com"))
           (out (lab--fontify-mentions input 42)))
      (should (eq (get-text-property 3 'face out) 'lab-mention-face))
      (should (eq (get-text-property 14 'face out) 'lab-mention-unknown-face))
      (should (eq (get-text-property 25 'face out) 'markdown-inline-code-face))
      (should (null (get-text-property 33 'face out))))))

(ert-deftest lab-test-mention-capf-warm-and-cold ()
  "Return candidates immediately when cached; fetch asynchronously when cold."
  (lab-test--with-member-cache 42 '(("alice" . "Alice"))
    (with-temp-buffer
      (setq-local lab--mention-project-id 42
                  lab--mention-host lab-test--host)
      (insert "ping @al")
      (let* ((res (lab-mention-capf))
             (annot (plist-get (nthcdr 3 res) :annotation-function)))
        (should (equal (car res) 7))
        (should (equal (cadr res) 9))
        (should (equal (caddr res) '(("alice" . "Alice"))))
        (should (equal (funcall annot "alice")
                       (concat "  " (propertize "Alice" 'face 'font-lock-doc-face))))
        (should (eq (get-text-property 2 'face (funcall annot "alice"))
                    'font-lock-doc-face)))))
  (lab-test--with-member-cache 99 nil
    (let ((fetched nil)
          (sync-called nil))
      (cl-letf (((symbol-function 'lab--fetch-project-members-async)
                 (lambda (pid _cb _cfg) (push pid fetched)))
                ((symbol-function 'lab--request)
                 (lambda (&rest _) (setq sync-called t))))
        (with-temp-buffer
          (setq-local lab--mention-project-id 99
                      lab--mention-host lab-test--host)
          (insert "ping @al")
          (should (null (lab-mention-capf)))
          (should (equal fetched '(99)))
          (should-not sync-called))))))

(ert-deftest lab-test-commit-mentions-multihost-and-mode ()
  "Enable commit mentions only when origin remote matches configured host."
  (let ((lab-config `((:host ,lab-test--host :token "t")))
        (enabled nil))
    (cl-letf (((symbol-function 'lab-git-get-config)
               (lambda (_) "git@gitlab.example.com:grp/proj.git"))
              ((symbol-function 'lab--project-path)
               (lambda (&optional _) "grp%2Fproj"))
              ((symbol-function 'lab--enable-mentions)
               (lambda (pid mode _cfg) (setq enabled (list pid mode)))))
      (lab--enable-commit-mentions)
      (should (equal enabled '("grp%2Fproj" capf))))
    (setq enabled nil)
    (cl-letf (((symbol-function 'lab-git-get-config)
               (lambda (_) "git@github.com:user/repo.git"))
              ((symbol-function 'lab--project-path)
               (lambda (&optional _) "user%2Frepo"))
              ((symbol-function 'lab--enable-mentions)
               (lambda (pid mode _cfg) (setq enabled (list pid mode)))))
      (lab--enable-commit-mentions)
      (should (null enabled)))
    (lab-commit-mentions-mode 1)
    (should (memq #'lab--enable-commit-mentions git-commit-mode-hook))
    (lab-commit-mentions-mode -1)
    (should-not (memq #'lab--enable-commit-mentions git-commit-mode-hook))))

(ert-deftest lab-test-mention-capf-performance ()
  "Warm `@mention' completion stays fast with zero host/git lookups."
  (let ((members (cl-loop for i from 1 to 1000
                          collect (cons (format "user%d" i)
                                        (format "User %d" i))))
        (host-calls 0))
    (lab-test--with-member-cache 42 members
      (cl-letf (((symbol-function 'lab--current-host)
                 (lambda (&rest _) (cl-incf host-calls) lab-test--host)))
        (with-temp-buffer
          (setq-local lab--mention-project-id 42
                      lab--mention-host lab-test--host)
          (insert "cc @user50")
          (let ((start (float-time)))
            (dotimes (_ 1000)
              (should (lab-mention-capf)))
            (let ((elapsed (- (float-time) start)))
              (should (= host-calls 0))
              (should (< elapsed 0.25)))))))))

(ert-deftest lab-test-fontify-mentions-performance ()
  "Fontifying many mentions stays fast with zero host/git lookups."
  (let ((members (cl-loop for i from 1 to 1000
                          collect (cons (format "user%d" i)
                                        (format "User %d" i))))
        (text (mapconcat (lambda (i)
                           (if (zerop (% i 2))
                               (format "@user%d" (1+ (% i 1000)))
                             (format "@unknown%d" i)))
                         (number-sequence 1 200)
                         " "))
        (host-calls 0))
    (lab-test--with-member-cache 42 members
      (cl-letf (((symbol-function 'lab--current-host)
                 (lambda (&rest _) (cl-incf host-calls) lab-test--host)))
        (with-temp-buffer
          (setq-local lab--mention-project-id 42
                      lab--mention-host lab-test--host)
          (let* ((start (float-time))
                 (out (lab--fontify-mentions text 42))
                 (elapsed (- (float-time) start)))
            (should (eq (get-text-property 10 'face out) 'lab-mention-face))
            (should (= host-calls 0))
            (should (< elapsed 0.25))))))))

(provide 'lab-test)
;;; lab-test.el ends here
