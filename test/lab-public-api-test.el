;;; lab-public-api-test.el --- ERT tests for lab.el public API -*- lexical-binding: t; -*-

;;; Commentary:

;; Tests for public aliases `lab-request', `lab-request-promise', and
;; `lab-participated-merge-requests' (including optional STATE filter).

;;; Code:

(require 'cl-lib)
(require 'ert)
(require 'lab)
(require 'promise)

(ert-deftest lab-test-public-api-aliases ()
  "Public API symbols and backwards-compatible internal aliases exist."
  (should (eq (indirect-function 'lab-request) (indirect-function 'lab--request)))
  (should (eq (indirect-function 'lab-request-promise)
              (indirect-function 'lab--request-promise)))
  (should (eq (indirect-function 'lab--participated-merge-requests)
              (indirect-function 'lab-participated-merge-requests))))

(ert-deftest lab-test-participated-merge-requests-state ()
  "Optional STATE filters both scoped and event-referenced MR queries."
  (let ((calls nil))
    (cl-letf (((symbol-function 'lab-user-promise)
               (lambda () (promise-resolve '((username . "alice")))))
              ((symbol-function 'lab-request-promise)
               (lambda (endpoint &rest params)
                 (push (cons endpoint params) calls)
                 (promise-resolve
                  (cond
                   ((string= endpoint "events")
                    (when (equal (plist-get params :target_type) "merge_request")
                      '(((target_type . "MergeRequest")
                         (project_id . 7)
                         (target_iid . 11)))))
                   ((string= endpoint "projects/7/merge_requests")
                    '(((id . 101) (updated_at . "2026-01-02T00:00:00Z"))))
                   (t nil))))))
      ;; Default (nil): event query is unfiltered; scoped queries default to opened.
      (let ((res (promise-wait-value
                  (promise-wait 5 (lab-participated-merge-requests)))))
        (should (equal (mapcar (lambda (mr) (alist-get 'id mr)) res) '(101)))
        (let ((event-mr-call (assoc "projects/7/merge_requests" calls))
              (assigned-call (cl-find-if (lambda (c)
                                           (and (string= (car c) "merge_requests")
                                                (eq (plist-get (cdr c) :scope) 'assigned_to_me)))
                                         calls)))
          (should-not (plist-member (cdr event-mr-call) :state))
          (should (eq (plist-get (cdr assigned-call) :state) 'opened))))
      ;; Explicit STATE: applied to both event-referenced and scoped queries.
      (setq calls nil)
      (promise-wait-value (promise-wait 5 (lab-participated-merge-requests 'opened)))
      (let ((event-mr-call (assoc "projects/7/merge_requests" calls))
            (assigned-call (cl-find-if (lambda (c)
                                         (and (string= (car c) "merge_requests")
                                              (eq (plist-get (cdr c) :scope) 'assigned_to_me)))
                                       calls)))
        (should (eq (plist-get (cdr event-mr-call) :state) 'opened))
        (should (eq (plist-get (cdr assigned-call) :state) 'opened))))))

(provide 'lab-public-api-test)
;;; lab-public-api-test.el ends here
