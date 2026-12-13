;;; agenix-age-tests.el --- Real age round-trip tests -*- lexical-binding: t; -*-

;;; Commentary:
;; Requires age 1.4.0 or newer, ssh-keygen, and nix-instantiate in PATH.
;; See README.org for the batch test command.

;;; Code:

(require 'ert)
(require 'cl-lib)
(require 'agenix)

(ert-deftest agenix-age-warnings-do-not-contaminate-repeated-saves ()
  "Open and save a real legacy-key secret without inserting age warnings."
  (skip-unless (and (executable-find "age")
                    (executable-find "ssh-keygen")
                    (executable-find "nix-instantiate")))
  (skip-unless
   (with-temp-buffer
     (and (eq 0 (call-process "age" nil (current-buffer) nil "--version"))
          (string-match "v\\([0-9]+\\.[0-9]+\\.[0-9]+\\)" (buffer-string))
          (version<= "1.4.0" (match-string 1 (buffer-string))))))
  (let* ((directory (make-temp-file "agenix-age-test-" t))
         (default-directory (file-name-as-directory directory))
         (identity (expand-file-name "identity" directory))
         (encrypted-file (expand-file-name "secret.age" directory))
         (agenix-age-program "age")
         (agenix-key-files (list identity))
         (process-environment (copy-sequence process-environment))
         ;; agenix-mode currently installs its revert hook globally.
         (after-revert-hook nil)
         (plaintext "password: test-only-密码\n")
         warnings buffer)
    (setenv "AGE_PQC_REQUIRED" "ALLOW_INSECURE")
    (setenv "AGE_PQC_WARNINGS" nil)
    (unwind-protect
        (progn
          (should (= 0 (call-process "ssh-keygen" nil nil nil
                                    "-q" "-t" "ed25519" "-N" "" "-f" identity)))
          (let ((recipient (with-temp-buffer
                             (insert-file-contents (concat identity ".pub"))
                             (string-trim (buffer-string)))))
            (with-temp-file "secrets.nix"
              (insert (format "{ \"secret.age\".publicKeys = [ %S ]; }\n" recipient)))
            (with-temp-buffer
              (insert plaintext)
              (should (= 0 (call-process-region
                            (point-min) (point-max) "age" nil nil nil
                            "--encrypt" "--recipient" recipient
                            "--output" encrypted-file)))))
          ;; Capture display only: age, Nix, mode activation, and saving are real.
          (cl-letf (((symbol-function 'display-warning)
                     (lambda (_type text &rest _args) (push text warnings))))
            (setq buffer (find-file-noselect encrypted-file))
            (with-current-buffer buffer
              (should (eq major-mode 'agenix-mode))
              (should (equal (buffer-string) plaintext))
              ;; Ensure this exercises age's actual post-quantum warning.
              (should (cl-some (lambda (text)
                                 (string-match-p "future quantum computer" text))
                               warnings))
              (goto-char (point-max))
              (insert "first edit\n")
              (save-buffer)
              (should (equal (buffer-string) (concat plaintext "first edit\n")))
              (goto-char (point-max))
              (insert "second edit\n")
              (save-buffer)
              (should (equal (buffer-string)
                             (concat plaintext "first edit\nsecond edit\n")))))
          ;; Independently inspect the saved payload without agenix's helper.
          (with-temp-buffer
            (should (= 0 (call-process "age" nil (list (current-buffer) nil) nil
                                      "--decrypt" "--identity" identity encrypted-file)))
            (should (equal (buffer-string)
                           (concat plaintext "first edit\nsecond edit\n")))))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer (set-buffer-modified-p nil))
        (kill-buffer buffer))
      (delete-directory directory t))))

(provide 'agenix-age-tests)
;;; agenix-age-tests.el ends here
