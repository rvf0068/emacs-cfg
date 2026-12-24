;;; jupyter-compat.el --- Workarounds for pinned emacs-jupyter -*- lexical-binding: t; -*-

(require 'jupyter-monads)

;; Issue #613: the locked revision 3b9caed predates upstream commit
;; 77a983425f95ce361b5799c76706bb92d662bad0, which moves jupyter-mlet*
;; before its uses. Keep the previously working definition, but do not
;; install it before Jupyter has loaded its own implementation.
;; https://github.com/emacs-jupyter/jupyter/issues/613
(defun rvf/jupyter-get-client-compat ()
  "Return a monadic value that returns the client."
  (jupyter-mlet* ((state (jupyter-get-state))
                  (client (jupyter-return (if (listp state) (car state) state))))
    (cl-check-type client jupyter-kernel-client)
    (jupyter-return client)))

(advice-add 'jupyter-get-client :override #'rvf/jupyter-get-client-compat)

;; Issue #500 concerns a missing login endpoint on unauthenticated servers.
;; https://github.com/emacs-jupyter/jupyter/issues/500#issuecomment-2323985951
(defun my-jupyter-api-http-request--ignore-login-error-a
    (func url endpoint method &rest data)
  (if (equal endpoint "login")
      (condition-case err
          (apply func url endpoint method data)
        (jupyter-api-http-error
         (if (and (eq (car err) 'jupyter-api-http-error)
                  (equal (cadr err) 404))
             (progn
               (display-warning 'jupyter-compat
                                "Jupyter login endpoint returned 404; continuing without it."
                                :warning)
               nil)
           (signal (car err) (cdr err)))))
    (apply func url endpoint method data)))

(with-eval-after-load 'jupyter-rest-api
  (advice-add 'jupyter-api-http-request :around
              #'my-jupyter-api-http-request--ignore-login-error-a))

;; Preserve completion fallback while reporting errors instead of hiding them.
(defun my-safe-jupyter-org-completion-at-point (orig-fun &rest args)
  "Report errors in Jupyter's Org completion function and return nil."
  (condition-case err
      (apply orig-fun args)
    (error
     (display-warning 'jupyter-compat
                      (format "Jupyter completion failed: %s"
                              (error-message-string err))
                      :warning)
     nil)))

(defun my-safe-jupyter-org-set-src-block-cache (orig-fun &rest args)
  "Run ORIG-FUN only in Org, reporting source-block cache errors."
  (when (derived-mode-p 'org-mode)
    (condition-case err
        (apply orig-fun args)
      (error
       (display-warning 'jupyter-compat
                        (format "Jupyter source-block cache failed: %s"
                                (error-message-string err))
                        :warning)
       nil))))

(with-eval-after-load 'jupyter-org-client
  (advice-add 'jupyter-org-completion-at-point :around
              #'my-safe-jupyter-org-completion-at-point)
  (advice-add 'jupyter-org--set-src-block-cache :around
              #'my-safe-jupyter-org-set-src-block-cache))

(provide 'jupyter-compat)
;;; jupyter-compat.el ends here
