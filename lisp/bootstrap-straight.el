;;; bootstrap-straight.el --- Install the locked straight.el revision -*- lexical-binding: t; -*-

(defun rvf/bootstrap-straight ()
  "Clone the locked straight.el revision if its bootstrap file is absent."
  (let* ((repos (expand-file-name "straight/repos/" user-emacs-directory))
         (repository (expand-file-name "straight.el" repos))
         (bootstrap (expand-file-name "bootstrap.el" repository))
         (lockfile (expand-file-name "straight/versions/default.el"
                                     user-emacs-directory)))
    (unless (file-exists-p bootstrap)
      (when (file-exists-p repository)
        (error "Incomplete straight.el repository: %s" repository))
      (let* ((versions (with-temp-buffer
                         (insert-file-contents lockfile)
                         (read (current-buffer))))
             (revision (cdr (assoc "straight.el" versions))))
        (unless (and (stringp revision)
                     (string-match-p "\\`[[:xdigit:]]\\{40\\}\\'" revision))
          (error "No valid straight.el revision in %s" lockfile))
        (make-directory repos t)
        (let ((temporary (make-temp-file
                          (expand-file-name ".straight-bootstrap-" repos) t))
              (process-environment (cons "GIT_TERMINAL_PROMPT=0"
                                         process-environment)))
          (unwind-protect
              (with-temp-buffer
                (let ((status (process-file
                               "git" nil t nil "clone" "--no-checkout"
                               "https://github.com/radian-software/straight.el.git"
                               temporary)))
                  (unless (and (integerp status) (zerop status))
                    (error "straight.el clone failed: %s" (buffer-string))))
                (erase-buffer)
                (let ((status (process-file "git" nil t nil "-C" temporary
                                            "checkout" "--detach" revision)))
                  (unless (and (integerp status) (zerop status))
                    (error "straight.el checkout failed: %s" (buffer-string))))
                (unless (file-regular-p (expand-file-name "bootstrap.el" temporary))
                  (error "Locked straight.el revision has no bootstrap.el"))
                (rename-file temporary repository))
            (when (file-directory-p temporary)
              (delete-directory temporary t))))))))

(provide 'bootstrap-straight)
;;; bootstrap-straight.el ends here
