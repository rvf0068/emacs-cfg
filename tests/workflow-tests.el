;;; workflow-tests.el --- Real Org LaTeX and Jupyter tests -*- lexical-binding: t; -*-
(require 'ert)
(require 'cl-lib)
(require 'subr-x)
(require 'org)
(require 'ob-core)
(require 'org-element)

(ert-deftest rvf/workflow-bootstrap-straight ()
  ;; Inspect the configuration actually loaded by the graphical runner.
  (should-not package-enable-at-startup)
  (should-not straight-use-package-by-default)
  (should (featurep 'use-package))
  (should (memq :straight use-package-keywords))
  (should (featurep 'org))
  (let ((straight-dir (expand-file-name "straight/" user-emacs-directory)))
    (dolist (library (list (symbol-file 'org-mode 'defun)
                           (locate-library "transient")))
      (should library)
      (should (file-in-directory-p library straight-dir)))))

(ert-deftest rvf/workflow-personal-settings ()
  (require 'citar)
  (require 'org-roam)
  (require 'citar-org-roam)
  (let* ((scenario (getenv "RVF_TEST_PERSONAL"))
         (absent (equal scenario "absent"))
         (missing (equal scenario "missing"))
         (notes (cond (absent (rvf/local-data-path "notes/"))
                      (missing (expand-file-name "unavailable-notes/" "~"))
                      (t (expand-file-name "notes/" "~"))))
         (library (cond (absent (rvf/local-data-path "library/"))
                        (missing (expand-file-name "unavailable-library/" "~"))
                        (t (expand-file-name "library/" "~"))))
         (bibliography (unless (or absent missing)
                         (list (expand-file-name "library/test.bib" "~"))))
         (inbox (expand-file-name "Inbox.org" notes)))
    (should (eq absent (not (file-exists-p
                             (expand-file-name "personal.org" user-emacs-directory)))))
    (should (equal my-notes-directory notes))
    (should (equal my-library-path library))
    (should (equal org-roam-directory notes))
    (should (equal org-cite-global-bibliography bibliography))
    (should (equal citar-bibliography bibliography))
    (should (equal citar-library-paths (list library)))
    (should (equal citar-notes-paths (list notes)))
    (if missing
        (progn
          (should-not (file-exists-p notes))
          (should-not (file-exists-p library))
          (should-not org-roam-db-autosync-mode)
          (should-not citar-org-roam-mode)
          (should-not (member inbox org-agenda-files))
          (should-not (assoc "i" org-capture-templates)))
      (should (file-directory-p library))
      (should (file-exists-p inbox))
      (should org-roam-db-autosync-mode)
      (should citar-org-roam-mode)
      (should (member inbox org-agenda-files)))
    (when absent
      (should (equal org-roam-db-location (rvf/local-data-path "org-roam.db"))))))

(ert-deftest rvf/workflow-babel-initialization ()
  (should (featurep 'ob-python))
  (should (featurep 'ob-latex))
  (should (fboundp 'org-babel-execute:python))
  (should (fboundp 'org-babel-execute:latex))
  (should (alist-get 'python org-babel-load-languages))
  (should (alist-get 'latex org-babel-load-languages))
  (if (equal (getenv "RVF_TEST_PERSONAL") "missing")
      (progn
        (should-not (rvf/jupyter-available-p))
        (should-not (featurep 'ob-jupyter))
        (should-not (featurep 'jupyter-compat)))
    (should (rvf/jupyter-available-p))
    (should (featurep 'ob-jupyter))
    (should (featurep 'jupyter-compat))
    (should (advice-member-p #'rvf/jupyter-get-client-compat 'jupyter-get-client))
    (should (advice-member-p #'my-safe-jupyter-org-completion-at-point
                             'jupyter-org-completion-at-point))))

(defun rvf/test-wait-for (predicate seconds)
  "Wait up to SECONDS for PREDICATE, servicing real process output."
  (let ((deadline (+ (float-time) seconds)))
    (while (and (not (funcall predicate)) (< (float-time) deadline))
      (accept-process-output nil 0.1))
    (funcall predicate)))

(defun rvf/test-image-file-p (spec)
  "Check that SPEC describes an existing nonempty image file."
  (and (consp spec) (eq (car spec) 'image)
       (let ((file (plist-get (cdr spec) :file)))
         (and (stringp file) (file-regular-p file)
              (> (file-attribute-size (file-attributes file)) 0)))))

(defun rvf/test-preview-images ()
  (cl-loop for ov in (overlays-in (point-min) (point-max))
           for spec = (or (overlay-get ov 'org-preview-image)
                          (overlay-get ov 'display))
           when (and (eq (overlay-get ov 'org-overlay-type) 'org-latex-overlay)
                     (rvf/test-image-file-p spec))
           collect spec))

(ert-deftest rvf/workflow-latex-real-previews ()
  (should (display-graphic-p))
  (should (image-type-available-p 'svg))
  (should (executable-find "pdflatex"))
  (should (executable-find "dvisvgm"))
  (let ((file (make-temp-file "rvf-preview-" nil ".org")))
    (unwind-protect
        (progn
          ;; Write before enabling live preview mode, avoiding duplicate jobs.
          (with-temp-file file
            (insert "#+LATEX_HEADER: \\usepackage{amssymb}\n\n"
                  "Inline \\(\\mathbb{Q}\\) and display:\n\n"
                  "\\[\\widetilde H_i(\\Delta(G);\\mathbb{Q})\\]\n\n"
                  "\\begin{equation}\nA\\cap B=\\varnothing\n\\end{equation}\n"))
          (with-current-buffer (find-file-noselect file)
          (should (bound-and-true-p org-latex-preview-mode))
          (should (eq org-latex-preview-process-default 'dvisvgm))
          (goto-char (point-min))
          (org-latex-preview '(16))
          (should (rvf/test-wait-for
                   (lambda ()
                     (and (= 3 (length (rvf/test-preview-images)))
                          (not (rvf/test-preview-jobs-pending-p (current-buffer)))))
                   120))
          (dolist (spec (rvf/test-preview-images))
            (should (eq (plist-get (cdr spec) :type) 'svg)))))
      (when-let* ((buffer (get-file-buffer file))) (kill-buffer buffer))
      (delete-file file))))

(ert-deftest rvf/workflow-latex-tikz-snippet-exports ()
  (require 'yasnippet)
  (require 'ox-html)
  (require 'ox-beamer)
  (let ((directory (make-temp-file "rvf-tikz-snippet-" t))
        (org-confirm-babel-evaluate nil)
        (org-export-use-babel t)
        (yas-indent-line 'fixed))
    (unwind-protect
        (let ((default-directory (file-name-as-directory directory)))
          (yas-load-directory (expand-file-name "snippets" user-emacs-directory))
          (with-temp-buffer
            (org-mode)
            (when (bound-and-true-p org-latex-preview-mode)
              (org-latex-preview-mode -1))
            (yas-minor-mode 1)
            (insert "#+latex_header: \\usepackage{tikz}\n\n")
            (insert "tikz")
            (cl-letf (((symbol-function 'read-string)
                       (lambda (&rest _) "triangle")))
              (should (yas-expand)))
            (delete-char 6)
            (insert "A triangle")
            (yas-next-field-or-maybe-expand)
            (insert "\\begin{tikzpicture}\n"
                    "\\draw (0,0) -- (1,0) -- (0,1) -- cycle;\n"
                    "\\end{tikzpicture}")
            (yas-exit-all-snippets)
            (goto-char (point-max))
            (insert "\n\nSee [[fig:triangle]].\n")
            (cl-letf (((symbol-function 'by-backend)
                       (lambda (&rest _) (error "Unexpected by-backend use"))))
              (let ((org-export-current-backend nil))
                (makunbound 'org-export-current-backend)
                (org-babel-goto-named-src-block "triangle")
                (org-babel-execute-src-block)
                (should (file-regular-p "triangle.png")))
              (dolist (backend '(latex beamer))
                (let* ((output (org-export-as backend))
                       (source (format "%s.tex" backend)))
                  (should (string-search "\\input{triangle.tikz}" output))
                  (should (string-search "A triangle" output))
                  (should (string-search "See \\ref{" output))
                  (should-not (string-search "label:triangle" output))
                  (with-temp-file source (insert output))
                  (with-temp-buffer
                    (should (zerop (call-process
                                    "pdflatex" nil t nil
                                    "-interaction=nonstopmode" "-halt-on-error"
                                    source))))))
              (should (file-regular-p "triangle.tikz"))
              (let ((html (org-export-as 'html)))
                (should (string-search "src=\"triangle.png\"" html))
                (should (string-search "A triangle" html))
                (should (string-match-p "See <a href=\"#" html)))
              (with-temp-buffer
                (set-buffer-multibyte nil)
                (insert-file-contents-literally "triangle.png")
                (should (> (buffer-size) 8))
                (should (equal (buffer-substring-no-properties 1 9)
                               (unibyte-string 137 80 78 71 13 10 26 10)))))))
      (delete-directory directory t))))

(ert-deftest rvf/workflow-jupyter-compat-diagnostics ()
  (require 'jupyter-rest-api)
  (let (warnings)
    (cl-letf (((symbol-function 'display-warning)
               (lambda (_type message &rest _) (push message warnings))))
      (should-not
       (my-jupyter-api-http-request--ignore-login-error-a
        (lambda (&rest _) (signal 'jupyter-api-http-error '(404 "Not found")))
        "http://example.invalid" "login" "GET"))
      (should warnings)
      (should-error
       (my-jupyter-api-http-request--ignore-login-error-a
        (lambda (&rest _) (signal 'jupyter-api-http-error '(401 "Unauthorized")))
        "http://example.invalid" "login" "GET")
       :type 'jupyter-api-http-error)
      (should-error
       (my-jupyter-api-http-request--ignore-login-error-a
        (lambda (&rest _) (signal 'jupyter-api-http-error '(404 "Not found")))
        "http://example.invalid" "api" "GET")
       :type 'jupyter-api-http-error)
      (setq warnings nil)
      (should-not
       (my-safe-jupyter-org-completion-at-point
        (lambda () (error "completion failed"))))
      (should (string-match-p "completion failed" (car warnings)))
      (with-temp-buffer
        (org-mode)
        (setq warnings nil)
        (should-not
         (my-safe-jupyter-org-set-src-block-cache
          (lambda () (error "cache failed"))))
        (should (string-match-p "cache failed" (car warnings)))))))

(ert-deftest rvf/workflow-latex-sample-documents ()
  (require 'ox-html)
  (require 'ox-latex)
  (let ((directory (make-temp-file "rvf-sample-export-" t))
        (org-export-use-babel t)
        (org-export-with-broken-links nil)
        (org-confirm-babel-evaluate
         (lambda (&rest _) (error "Sample code must not execute during export"))))
    (unwind-protect
        (let ((default-directory (file-name-as-directory directory)))
          (dolist (name '("sample.org" "sample2.org" "sample.bib"))
            (copy-file (expand-file-name (concat "samples/" name)
                                         user-emacs-directory)
                       name))
          (dolist (name '("sample" "sample2"))
            (let* ((file (concat name ".org"))
                   (tex (concat name ".tex"))
                   (html (concat name ".html"))
                   (pdf (concat name ".pdf"))
                   (buffer (find-file-noselect file)))
              (unwind-protect
                  (with-current-buffer buffer
                    (when (bound-and-true-p org-latex-preview-mode)
                      (org-latex-preview-mode -1))
                    (org-export-to-file 'html html)
                    (org-export-to-file 'latex tex)
                    (should (file-regular-p html))
                    (with-temp-buffer
                      (should (zerop (call-process
                                      "latexmk" nil t nil "-pdf"
                                      "-interaction=nonstopmode"
                                      "-halt-on-error" tex))))
                    (should (file-regular-p pdf))
                    (with-temp-buffer
                      (insert-file-contents (concat name ".bbl"))
                      (should (string-search "Quillen" (buffer-string))))
                    (when (equal name "sample2")
                      (should-not (file-exists-p "sample2_plot.png"))
                      (let ((org-confirm-babel-evaluate nil))
                        (org-babel-goto-named-src-block "matplotlib-figure")
                        (org-babel-execute-src-block))
                      (should (file-regular-p "sample2_plot.png"))
                      (should (> (file-attribute-size
                                  (file-attributes "sample2_plot.png"))
                                 0))))
                (with-current-buffer buffer (set-buffer-modified-p nil))
                (kill-buffer buffer)))))
      (delete-directory directory t))))

(ert-deftest rvf/workflow-latex-workflow-document-pdf ()
  (require 'ox-latex)
  (let* ((directory (make-temp-file "rvf-workflow-document-" t))
         (source (expand-file-name "samples/workflow-test.org"
                                   user-emacs-directory))
         (file (expand-file-name "workflow-test.org" directory))
         (org-confirm-babel-evaluate nil)
         (org-export-use-babel nil)
         buffer)
    (unwind-protect
        (progn
          (copy-file source file)
          (with-temp-buffer
            (insert-file-contents file)
            (goto-char (point-min))
            (while (re-search-forward "^#\\+begin_src jupyter-python\\b" nil t)
              (replace-match "#+begin_src jupyter-python :kernel rvf-regression" t t))
            (write-region (point-min) (point-max) file nil 'silent))
          (setq buffer (find-file-noselect file))
          (with-current-buffer buffer
            (when (bound-and-true-p org-latex-preview-mode)
              (org-latex-preview-mode -1))
            (let (blocks)
              (goto-char (point-min))
              (while (re-search-forward "^#\\+begin_src jupyter-python\\b" nil t)
                (push (copy-marker (match-beginning 0)) blocks))
              (should (= (length blocks) 3))
              (dolist (block (nreverse blocks))
                (goto-char block)
                (should (equal (cdr (assq :kernel
                                          (nth 2 (org-babel-get-src-block-info))))
                               "rvf-regression"))
                (org-babel-execute-src-block)
                (set-marker block nil)))
            (let ((pdf (org-latex-export-to-pdf)))
              (should (file-regular-p pdf))
              (should (> (file-attribute-size (file-attributes pdf)) 0))
              (with-temp-buffer
                (insert-file-contents (expand-file-name "workflow-test.tex" directory))
                (should (search-forward "\\includegraphics" nil t))))))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer (set-buffer-modified-p nil))
        (kill-buffer buffer))
      (delete-directory directory t))))


(defun rvf/test-preview-overlay ()
  "Return the single preview overlay in the current fixture."
  (cl-find-if (lambda (ov)
                (eq (overlay-get ov 'org-overlay-type) 'org-latex-overlay))
              (overlays-in (point-min) (point-max))))

(defun rvf/test-preview-command (action)
  "Run ACTION with native preview mode's registered command hooks.
ERT runs Lisp without the interactive command loop, so explicitly
invoke the two hooks which normally surround each editing command."
  (should (memq #'org-latex-preview-mode--handle-pre-cursor pre-command-hook))
  (should (memq #'org-latex-preview-mode--handle-post-cursor post-command-hook))
  (org-latex-preview-mode--handle-pre-cursor)
  (funcall action)
  (org-latex-preview-mode--handle-post-cursor))

(defun rvf/test-image-digest (spec)
  "Hash the actual image bytes described by SPEC."
  (when (rvf/test-image-file-p spec)
    (with-temp-buffer
      (insert-file-contents-literally (plist-get (cdr spec) :file))
      (secure-hash 'sha256 (current-buffer)))))

(defun rvf/test-preview-jobs-pending-p (buffer)
  "Whether Org's asynchronous queue still contains work for BUFFER.
The pinned Org implementation tracks active and queued tasks in
these two lists.  Each task carries the originating Org buffer in
its processing-info plist."
  (cl-some (lambda (task)
             (eq (plist-get (plist-get (cdr task) :info) :org-buffer)
                 buffer))
           (append org-async--stack org-async--wait-queue)))

(ert-deftest rvf/workflow-latex-edit-regenerates-preview ()
  (let* ((file (make-temp-file "rvf-preview-edit-" nil ".org"))
         ;; Different formulas in the two startup scenarios ensure both
         ;; exercise cold rendering, not the previous process's cache.
         (number (if (equal (getenv "RVF_TEST_PERSONAL") "absent") "2718" "3141"))
         (buffer nil)
         (finished nil)
         (org-latex-preview-process-finish-functions
          (cons (lambda (status _process-buffer info)
                  (when (eq (plist-get info :org-buffer) buffer)
                    (push status finished)))
                org-latex-preview-process-finish-functions)))
    (unwind-protect
        (save-window-excursion
          ;; Write the initial fixture before enabling Org mode.
          ;; Inserting a complete formula into a live Org buffer already
          ;; queues a preview. An additional explicit request would race
          ;; with it, potentially overwriting the regenerated image.
          (with-temp-file file
            (insert "Before\n\nInline \\(x+" number "\\) after.\n"))
          (setq buffer (find-file-noselect file))
          (switch-to-buffer buffer)
          (should org-latex-preview-mode)
          (goto-char (point-min))
          (org-latex-preview '(16))
          (should (rvf/test-wait-for
                   (lambda ()
                     (and finished
                          (not (rvf/test-preview-jobs-pending-p buffer))
                          (= 1 (length (rvf/test-preview-images)))))
                   120))
          ;; More than one completion notification can be delivered by
          ;; the async machinery.  Require successful completion and a
          ;; drained queue, not a particular callback count.
          (should (cl-every #'zerop finished))
          (setq finished nil)
          (let* ((ov (rvf/test-preview-overlay))
                 (original (rvf/test-image-digest (overlay-get ov 'display))))
            (should original)
            (should-not (overlay-get ov 'help-echo))
            ;; Enter the rendered fragment through the native cursor hooks.
            (rvf/test-preview-command
             (lambda () (goto-char (+ 3 (overlay-start ov)))))
            (should (overlay-get ov 'org-view-text))
            (should-not (overlay-get ov 'display))
            ;; Edit the fragment in place, and then leave it. No explicit
            ;; preview command is used after the initial rendering.
            (rvf/test-preview-command
             (lambda ()
               (goto-char (+ 2 (overlay-start ov)))
               (delete-char 1)
               (insert "\\mathbb{Q}")))
            (should (eq (overlay-get ov 'org-preview-state) 'modified))
            (should (string-search (concat "\\(\\mathbb{Q}+" number "\\)")
                                   (buffer-string)))
            (rvf/test-preview-command
             (lambda () (goto-char (point-max))))
            (should-not (overlay-get ov 'org-view-text))
            (let ((regenerated
                   (rvf/test-wait-for
                    (lambda ()
                      (let* ((current (rvf/test-preview-overlay))
                             (image (and current (overlay-get current 'display)))
                             (digest (rvf/test-image-digest image)))
                        (and finished
                             (not (rvf/test-preview-jobs-pending-p buffer))
                             digest (not (equal digest original))
                             (not (overlay-get current 'org-view-text))
                             (not (overlay-get current 'help-echo)))))
                    120)))
              (unless regenerated
                (let ((current (rvf/test-preview-overlay)))
                  (message "Preview regeneration diagnostic: finished=%S pending=%S original=%S properties=%S"
                           finished (rvf/test-preview-jobs-pending-p buffer)
                           original
                           (and current (overlay-properties current)))))
              (should regenerated)
              (should (cl-every #'zerop finished)))))
      (when (buffer-live-p buffer)
        (with-current-buffer buffer (set-buffer-modified-p nil))
        (kill-buffer buffer))
      (delete-file file))))

(ert-deftest rvf/workflow-latex-beamer-setupfile-preview ()
  (let* ((dir (make-temp-file "rvf-preview-beamer-" t))
         (setup (expand-file-name "options.org" dir))
         (file (expand-file-name "slides.org" dir)))
    (unwind-protect
        (progn
          (with-temp-file setup
            (insert "#+LATEX_CLASS: beamer\n"
                    "#+LATEX_HEADER: \\usefonttheme{professionalfonts}\n"
                    "#+LATEX_HEADER: \\setbeamertemplate{navigation symbols}{}\n"
                    "#+LATEX_HEADER: \\setbeamerfont{title}{series=\\bfseries}\n"
                    "#+LATEX_HEADER: \\setbeamercolor{title}{fg=blue}\n"
                    "#+LATEX_HEADER: \\newcommand{\\PreviewFixture}{\\mathbb{Q}}\n"))
          (with-temp-file file
            (insert "#+setupfile: options.org\n\n"
                    "A Beamer formula: \\(\\PreviewFixture\\).\n"))
          (with-current-buffer (find-file-noselect file)
            (goto-char (point-min))
            (org-latex-preview '(16))
            (should (rvf/test-wait-for
                     (lambda ()
                       (and (= 1 (length (rvf/test-preview-images)))
                            (not (rvf/test-preview-jobs-pending-p (current-buffer)))))
                     120))
            (let ((ov (rvf/test-preview-overlay)))
              (should (eq (plist-get (cdr (overlay-get ov 'org-preview-image)) :type)
                          'svg))
              (should-not (overlay-get ov 'help-echo)))))
      (when-let* ((buffer (get-file-buffer file))) (kill-buffer buffer))
      (delete-directory dir t))))

(defun rvf/test-execute-named (name)
  (goto-char (point-min))
  (org-babel-goto-named-src-block name)
  (let ((org-confirm-babel-evaluate nil))
    (org-babel-execute-src-block)))

(defun rvf/test-result-matches (name regexp)
  (save-excursion
    (goto-char (point-min))
    (org-babel-goto-named-src-block name)
    (let ((result (org-babel-where-is-src-block-result)))
      (and result
           (progn (goto-char result)
                  (forward-line 1)
                  (looking-at-p regexp))))))


(ert-deftest rvf/workflow-jupyter-uv-workspace-python ()
  ;; A real Python virtual environment, without installing any packages.
  ;; The regular Jupyter test below still exercises a real kernel separately.
  (let* ((root (make-temp-file "rvf-uv-workflow-" t))
         (package (expand-file-name "packages/demo/" root))
         (file (expand-file-name "research.org" package))
         (venv (expand-file-name ".venv" root))
         (python (expand-file-name "bin/python" venv)))
    (unwind-protect
        (progn
          (make-directory package t)
          (dolist (dir (list root package))
            (with-temp-file (expand-file-name "pyproject.toml" dir)
              (insert "[project]\nname = \"demo\"\nversion = \"0.1.0\"\n")))
          (make-directory (expand-file-name ".git" root))
          (let ((default-directory root))
            (with-temp-buffer
              (should (zerop (process-file "python" nil t nil
                                           "-m" "venv" "--without-pip" venv)))))
          (with-temp-file file
            (insert "#+name: interpreter\n#+begin_src python :results output\n"
                    "import sys, os\nprint(sys.executable)\nprint(os.environ.get('VIRTUAL_ENV'))\n"
                    "#+end_src\n"))
          (with-current-buffer (find-file-noselect file)
            (should (equal rvf/uv-environment venv))
            (should (equal org-babel-python-command python))
            (should (equal (executable-find "python") python))
            (rvf/test-execute-named "interpreter")
            (should (rvf/test-result-matches
                     "interpreter" (concat "^: +" (regexp-quote python) "$")))
            (should (save-excursion
                      (goto-char (point-min))
                      (re-search-forward (concat "^: +" (regexp-quote venv) "$") nil t)))))
      (when-let* ((buffer (get-file-buffer file)))
        (with-current-buffer buffer (set-buffer-modified-p nil))
        (kill-buffer buffer))
      (delete-directory root t))))

(ert-deftest rvf/workflow-jupyter-dedicated-kernel ()
  (let* ((configured (not (equal (getenv "RVF_TEST_PERSONAL") "absent")))
         (dir (make-temp-file "rvf-dedicated-notes-" t))
         (file (expand-file-name "research.org" dir))
         (python (getenv "RVF_TEST_DEDICATED_PYTHON")))
    (unwind-protect
        (progn
          (should (file-executable-p python))
          (when configured
            (should (equal jupyter-executable (getenv "RVF_TEST_JUPYTER")))
            ;; Verify the configured CLI can be invoked without exec-path.
            (let ((exec-path nil))
              (should (stringp (jupyter-command "--version"))))
            (should (equal (alist-get :kernel org-babel-default-header-args:jupyter-python)
                           "rvf-dedicated")))
          (with-temp-file file
            (insert "#+PROPERTY: header-args:jupyter-python :session rvf-dedicated-test :results replace"
                    (if configured "" " :kernel rvf-dedicated") "\n\n"
                    "#+name: interpreter\n#+begin_src jupyter-python\n"
                    "import os, sys\nassert sys.executable == os.environ['RVF_TEST_DEDICATED_PYTHON'], sys.executable\n1\n#+end_src\n\n"
                    "#+name: package\n#+begin_src jupyter-python\n"
                    "import rvf_kernel_fixture\nrvf_kernel_fixture.VALUE\n#+end_src\n"))
          (with-current-buffer (find-file-noselect file)
            ;; This is an ordinary notes directory, not a uv workspace.
            (should-not rvf/uv-environment)
            (rvf/test-execute-named "interpreter")
            (should (rvf/test-result-matches
                     "interpreter" "^: +1[ \t]*$"))
            (rvf/test-execute-named "package")
            (should (rvf/test-result-matches "package" "^: +12345[ \t]*$"))))
      (when-let* ((buffer (get-file-buffer file)))
        (with-current-buffer buffer (set-buffer-modified-p nil))
        (kill-buffer buffer))
      (delete-directory dir t))))

(ert-deftest rvf/workflow-jupyter-real-kernel ()
  (should (executable-find "jupyter"))
  (let* ((dir (make-temp-file "rvf-jupyter-" t))
         (file (expand-file-name "workflow.org" dir)))
    (unwind-protect
        (with-current-buffer (find-file-noselect file)
          (insert "#+PROPERTY: header-args:jupyter-python :session rvf-test :kernel rvf-regression :results replace\n\n"
                  "#+name: base-interpreter\n#+begin_src jupyter-python\n"
                  "import os, sys\nassert sys.executable == os.environ['RVF_TEST_BASE_PYTHON'], sys.executable\n1\n#+end_src\n\n"
                  "#+name: graph\n#+begin_src jupyter-python\n"
                  "import networkx as nx\nimport numpy as np\n"
                  "G = nx.octahedral_graph()\nG.number_of_nodes()\n#+end_src\n\n"
                  "#+name: reuse\n#+begin_src jupyter-python\n"
                  "int(np.sum([G.number_of_nodes(), G.number_of_edges()]))\n#+end_src\n\n"
                  "#+name: figure\n#+begin_src jupyter-python :exports results\n"
                  "%matplotlib inline\nimport matplotlib.pyplot as plt\n"
                  "nx.draw(G, with_labels=True)\nplt.show()\n#+end_src\n")
          (save-buffer)
          (org-mode)
          ;; ob-jupyter creates language aliases in org-mode-hook, not at load time.
          (should (featurep 'ob-jupyter))
          (should (fboundp 'org-babel-execute:jupyter-python))
          ;; Explicit kernel header must override a configured default.
          (rvf/test-execute-named "base-interpreter")
          (should (rvf/test-result-matches
                   "base-interpreter" "^: +1[ \t]*$"))
          (rvf/test-execute-named "graph")
          (should (rvf/test-result-matches "graph" "^: +6[ \t]*$"))
          (rvf/test-execute-named "reuse")
          (should (rvf/test-result-matches "reuse" "^: +18[ \t]*$"))
          (rvf/test-execute-named "figure")
          (let ((images
                 (org-element-map (org-element-parse-buffer) 'link
                   (lambda (link)
                     (when (equal (org-element-property :type link) "file")
                       (let ((path (expand-file-name (org-element-property :path link) dir)))
                         (when (and (file-regular-p path)
                                    (string-match-p "\\.\\(png\\|svg\\)\\'" path)
                                    (> (file-attribute-size (file-attributes path)) 0))
                           path)))))))
            (should images))
          (org-display-inline-images)
          (should (cl-some (lambda (ov)
                            (rvf/test-image-file-p (overlay-get ov 'display)))
                          (overlays-in (point-min) (point-max)))))
      (when-let* ((buffer (get-file-buffer file)))
        (with-current-buffer buffer (set-buffer-modified-p nil))
        (kill-buffer buffer))
      (delete-directory dir t))))

(ert-deftest rvf/workflow-magit-repository-discovery ()
  ;; Use actual local Git repositories, not the user's configured roots.
  ;; No fetch, credentials or network access is involved.
  (require 'magit)
  (let* ((root (make-temp-file "rvf-magit-repos-" t))
         (first (expand-file-name "first/" root))
         (second (expand-file-name "group/second/" root))
         (outside (expand-file-name "group/not-a-repo/" root))
         (missing (expand-file-name "missing/" root)))
    (unwind-protect
        (progn
          (dolist (dir (list first second))
            (make-directory dir t)
            (let ((default-directory dir))
              (should (= 0 (process-file "git" nil nil nil "init" "-q")))))
          (make-directory outside t)
          (let ((magit-repository-directories
                 (list (cons root 2) (cons missing 1))))
            (should (equal (sort (magit-list-repos) #'string-lessp)
                           (sort (list first second) #'string-lessp))))
          (let ((magit-repository-directories (list (cons root 1))))
            (should (equal (magit-list-repos) (list first))))
          (should (eq (lookup-key global-map (kbd "C-c m")) 'magit-status))
          (should (eq (lookup-key global-map (kbd "C-c M")) 'magit-list-repositories)))
      (delete-directory root t))))

(ert-deftest rvf/workflow-magit-global-menu-installation ()
  ;; Load the real package and check the actual transient layouts without
  ;; sending a request to a GPTel backend.
  (require 'magit)
  (require 'magit-commit)
  (should (boundp 'magit-auto-revert-mode))
  (should (memq #'rvf/gptel-magit-install-once magit-mode-hook))
  (rvf/gptel-magit-install-once)
  (should rvf/gptel-magit-installed-p)
  (let ((commit-suffix (transient-get-suffix
                        'magit-commit 'gptel-magit-commit-generate))
        (diff-suffix (transient-get-suffix
                      'magit-diff 'gptel-magit-diff-explain)))
    (should commit-suffix)
    (should diff-suffix)
    (should (eq (lookup-key git-commit-mode-map (kbd "M-g"))
                'gptel-magit-generate-message))
    (rvf/gptel-magit-install-once)
    (should (eq commit-suffix
                (transient-get-suffix
                 'magit-commit 'gptel-magit-commit-generate)))
    (should (eq diff-suffix
                (transient-get-suffix
                 'magit-diff 'gptel-magit-diff-explain)))))

(ert-deftest rvf/workflow-literature-note-resources ()
  ;; Exercise Citar's real file field parser with an isolated bibliography.
  ;; The fixture files are only used for path discovery, not PDF rendering.
  (require 'citar)
  (require 'org-roam-capture)
  (let* ((dir (make-temp-file "rvf-literature-workflow-" t))
         (default-directory (file-name-as-directory dir))
         (my-library-path dir)
         (citar-library-paths (list dir))
         (bib (expand-file-name "fixture.bib" dir))
         (pdf (expand-file-name "Article with spaces.pdf" dir))
         (citar-bibliography (list bib))
         (citar-file-variable "file")
         (citar--entries nil)
         (org-roam-capture--info '(:citar-citekey "rvf-fixture"
                                   :citar-author "Example, A."
                                   :citar-title "Example paper"
                                   :note-title "Example paper, by A. Example"))
         (org-roam-capture--node (org-roam-node-create :title "Example paper"))
         (my-literature-note-setupfile "options.org")
         (my-literature-note-extra "")
         (template (assoc "r" org-roam-capture-templates)))
    (unwind-protect
        (progn
          (with-temp-file pdf (insert "fixture"))
          (with-temp-file bib
            (insert "@article{rvf-fixture, author={Example, A.}, "
                    "title={Example paper}, year={2026}, "
                    "file={Article with spaces.pdf}}\n"))
          (with-temp-buffer
            (org-mode)
            (should (equal (rvf/literature-note-pdf "rvf-fixture") pdf))
            (let* ((org-capture-plist (list :buffer (current-buffer)))
                   (org-store-link-plist nil)
                   (body (org-roam-capture--fill-template (nth 3 template)))
                   (head (org-roam-capture--fill-template
                          (nth 2 (plist-get (nthcdr 4 template) :target)))))
              (should (string-match-p (regexp-quote pdf) body))
              (should (string-match-p "Custom_ID: rvf-fixture" body))
              (should (string-match-p "Example paper" head))
              (should-not (string-match-p "setupfile:" head))
              (should-not (string-match-p "org-babel-lob-ingest" body))
              (should-not (string-match-p "rvf.bib" body)))))
      (delete-directory dir t))))

(ert-deftest rvf/workflow-pdf-tools-and-noter-document ()
  ;; Exercise the real native server and Org Noter's document resolution.
  ;; No internet access or interactive reading session is necessary.
  (require 'pdf-tools)
  (require 'org-noter)
  (let* ((dir (make-temp-file "rvf-pdf-noter-" t))
         (default-directory (file-name-as-directory dir))
         (tex (expand-file-name "paper.tex" dir))
         (pdf (expand-file-name "paper.pdf" dir))
         (note (expand-file-name "paper.org" dir))
         (org-noter-notes-search-path (list dir))
         pdf-buffer note-buffer)
    (unwind-protect
        (progn
          (with-temp-file tex
            (insert "\\documentclass{article}\n\\begin{document}\n"
                    "First page.\\newpage Second page.\n\\end{document}\n"))
          (with-temp-buffer
            (should (zerop (call-process "pdflatex" nil t nil
                                        "-interaction=nonstopmode" "-halt-on-error"
                                        "-output-directory" dir tex))))
          (should (file-regular-p pdf))
          (setq pdf-buffer (find-file-noselect pdf))
          (with-current-buffer pdf-buffer
            (should (eq major-mode 'pdf-view-mode))
            (should (= 2 (pdf-info-number-of-pages)))
            (should (string-match-p "Second page"
                                    (pdf-info-gettext 2 '(0 0 1 1))))
            (let ((image (pdf-info-renderpage 2 200)))
              (should (stringp image))
              (should (> (length image) 100))))
          (with-temp-file note
            (insert "* Reading notes\n:PROPERTIES:\n:NOTER_DOCUMENT: paper.pdf\n:END:\n"
                    "** Page two\n:PROPERTIES:\n:NOTER_PAGE: 2\n:END:\n"))
          (setq note-buffer (find-file-noselect note))
          (with-current-buffer note-buffer
            (goto-char (point-min))
            (should (equal (expand-file-name
                            (org-noter--get-or-read-document-property t))
                           pdf))
            (should (org-noter--check-if-document-is-annotated-on-file pdf note)))
          (should (eq (lookup-key global-map (kbd "<f5> n")) 'org-noter)))
      (dolist (buffer (list note-buffer pdf-buffer))
        (when (buffer-live-p buffer)
          (with-current-buffer buffer (set-buffer-modified-p nil))
          (kill-buffer buffer)))
      (delete-directory dir t))))

(ert-deftest rvf/workflow-elfeed-math-preview ()
  ;; A local synthetic feed entry, with the actual Org preview backend.
  (require 'elfeed-show)
  (require 'elfeed-latex)
  (let ((buffer (generate-new-buffer " *rvf-elfeed-math*"))
        (my/elfeed-latex-preview-pending nil)
        (my/elfeed-latex-preview-active nil)
        (my/elfeed-latex-preview-timer nil)
        (my-elfeed-latex-auto-preview t))
    (unwind-protect
        (with-current-buffer buffer
          (elfeed-show-mode)
          (let ((elfeed-show-refresh-function
                 (lambda ()
                   ;; Elfeed invokes its refresh function interactively.
                   (interactive)
                   (let ((inhibit-read-only t))
                     (erase-buffer)
                     (insert "Synthetic abstract: \\(x_{37}^{2}+y_{41}^{3}\\).")))))
            (cl-letf (((symbol-function 'my/elfeed-latex-preview-schedule) #'ignore))
              (elfeed-show-refresh)
              (should (memq buffer my/elfeed-latex-preview-pending))
              (my/elfeed-latex-preview-run)
              (should (rvf/test-wait-for
                       (lambda ()
                         (and (not my/elfeed-latex-preview-active)
                              (not (rvf/test-preview-jobs-pending-p buffer))
                              (rvf/test-preview-images)))
                       30))
              (should (= 1 (length (rvf/test-preview-images)))))))
      (when (buffer-live-p buffer) (kill-buffer buffer)))))
