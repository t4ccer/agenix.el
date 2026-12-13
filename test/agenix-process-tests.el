;;; agenix-process-tests.el --- Subprocess regression tests -*- lexical-binding: t; -*-

;;; Commentary:
;; See README.org for the batch test command.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'agenix)

(ert-deftest agenix-process-keeps-warnings-out-of-successful-output ()
  "Successful output must remain usable as plaintext or JSON."
  (let (warnings)
    (cl-letf (((symbol-function 'display-warning)
               (lambda (_type text &rest _args) (push text warnings))))
      (should
       (equal (agenix--process-exit-code-and-output
               shell-file-name "-c"
               "printf '%s' 'secret: 密码'; printf '%s' 'age: warning: legacy key' >&2")
              '(0 "secret: 密码"))))
    (should (equal warnings '("age: warning: legacy key")))))

(ert-deftest agenix-process-preserves-failure-diagnostics ()
  "A failing command must retain stderr for its caller's error message."
  (let ((result (agenix--process-exit-code-and-output
                 shell-file-name "-c"
                 "printf '%s' 'partial output'; printf '%s' 'age: error: bad key' >&2; exit 1")))
    (should (= (car result) 1))
    (should (string-match-p "partial output" (cadr result)))
    (should (string-match-p "age: error: bad key" (cadr result)))))

(ert-deftest agenix-process-handles-empty-stderr ()
  "Commands without diagnostics retain their previous result."
  (should (equal (agenix--process-exit-code-and-output
                  shell-file-name "-c" "printf '%s' '[]'")
                 '(0 "[]"))))

(ert-deftest agenix-process-preserves-buffer-local-environment ()
  "Subprocesses must retain the original buffer's envrc environment."
  (with-temp-buffer
    (setq-local process-environment (copy-sequence process-environment))
    (setenv "AGENIX_TEST_VALUE" "buffer-local value")
    (should (equal (agenix--process-exit-code-and-output
                    shell-file-name "-c" "printf '%s' \"$AGENIX_TEST_VALUE\"")
                   '(0 "buffer-local value")))))

(ert-deftest agenix-process-cleans-up-after-launch-error ()
  "A launch error must not leave diagnostic files or temporary buffers."
  (let* ((directory (make-temp-file "agenix-process-test-" t))
         (temporary-file-directory (file-name-as-directory directory))
         (buffers (buffer-list)))
    (unwind-protect
        (progn
          (should-error
           (agenix--process-exit-code-and-output
            (expand-file-name "nonexistent-program" directory))
           :type 'file-missing)
          (should (equal (directory-files directory nil "^[^.]") nil))
          (should (equal (buffer-list) buffers)))
      (delete-directory directory t))))

(provide 'agenix-process-tests)
;;; agenix-process-tests.el ends here
