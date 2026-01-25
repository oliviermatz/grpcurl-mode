;;; -*- lexical-binding: t -*-

(defconst grpcurl-comment-separator "#")
(defconst grpcurl-comment-start-regexp (concat "^" grpcurl-comment-separator))
(defconst grpcurl-comment-not-regexp (concat "^[^" grpcurl-comment-separator "]"))
(defconst grpcurl-empty-line-regexp "^\\s-*$")
(defconst grpcurl-header-regexp "^\\([A-Za-z0-9-]+:\\) .*$")
(defconst grpcurl-proto-regexp "^\\(@proto\\) \\(.*\\)$")
(defconst grpcurl-import-path-regexp "^\\(@import-path\\) \\(.*\\)$")

(defcustom grpcurl-vars-max-passes 10
  "Maximum number of recursive variable references. This is to prevent hanging if two variables reference each other directly or indirectly."
  :group 'grpcurl
  :type 'integer)

(defconst grpcurl-var-regexp
  (concat "^\\(:[^:= ]+\\)[ \t]*\\(:?\\)=[ \t]*\\(<<[ \t]*\n\\(\\(.*\n\\)*?\\)" grpcurl-comment-separator "\\|\\([^<].*\\)$\\)"))

(defconst grpcurl-use-var-regexp
  "^\\(:[^: \n]+\\)$")

(defconst grpcurl-svar-regexp
  "^\\(:[^:= ]+\\)[ \t]*=[ \t]*\\(.+?\\)$")

(defconst grpcurl-evar-regexp
  "^\\(:[^: ]+\\)[ \t]*:=[ \t]*\\(.+?\\)$")

(defconst grpcurl-mvar-regexp
  "^\\(:[^: ]+\\)[ \t]*:?=[ \t]*\\(<<\\)[ \t]*$")

(defvar grpcurl-var-overrides nil
  "An alist of vars that will override any set in the file,
  also where dynamic vars set on callbacks are stored.")

(defun grpcurl-chop (text)
  (if text (replace-regexp-in-string "\n$" "" text) nil))

(defun grpcurl-eval-var (string)
  (with-output-to-string (princ (eval (read string)))))

(defun grpcurl-find-vars-before-point ()
  (let ((vars nil)
        (bound (point)))
    (save-excursion
      (goto-char (point-min))
      (while (search-forward-regexp grpcurl-var-regexp bound t)
        (let ((name (match-string-no-properties 1))
              (should-eval (> (length (match-string 2)) 0))
              (value (or (grpcurl-chop (match-string-no-properties 4)) (match-string-no-properties 3))))
          (setq vars (cons (cons name (if should-eval (grpcurl-eval-var value) value)) vars))))
      (append grpcurl-var-overrides vars))))

(defun grpcurl-get-var-value (var-name)
  (let ((bound (point)))
    (save-excursion
      (goto-char (point-min))
      (let ((result nil))
        (while (and (null result) (search-forward-regexp grpcurl-var-regexp bound t))
          (let ((name (match-string-no-properties 1))
                (value (or (grpcurl-chop (match-string-no-properties 4)) (match-string-no-properties 3))))
            (if (string= name var-name)
                (setq result value))))
        result))))

(defun grpcurl-current-min ()
  (save-excursion
    (beginning-of-line)
    (if (looking-at grpcurl-comment-start-regexp)
        (if (re-search-forward grpcurl-comment-not-regexp (point-max) t)
            (point-at-bol) (point-max))
      (if (re-search-backward grpcurl-comment-start-regexp (point-min) t)
          (point-at-bol 2)
        (point-min)))))

(defun grpcurl-current-max ()
  (save-excursion
    (if (re-search-forward grpcurl-comment-start-regexp (point-max) t)
        (max (- (point-at-bol) 1) 1)
      (progn (goto-char (point-max))
             (if (looking-at "^$") (- (point) 1) (point))))))

(defun grpcurl-parse-headers ()
  (beginning-of-line)
  (cl-loop while (re-search-forward grpcurl-header-regexp (line-end-position) t)
           collect (match-string-no-properties 0)
           do (progn (forward-line) (beginning-of-line))))

(defun grpcurl-parse-proto ()
  (beginning-of-line)
  (cl-loop while (re-search-forward grpcurl-proto-regexp (line-end-position) t)
           collect (match-string-no-properties 2)
           do (progn (forward-line) (beginning-of-line))))

(defun grpcurl-parse-import-path ()
  (beginning-of-line)
  (cl-loop while (re-search-forward grpcurl-import-path-regexp (line-end-position) t)
           collect (match-string-no-properties 2)
           do (progn (forward-line) (beginning-of-line))))

(defun grpcurl-replace-all-in-string (replacements string)
  (if replacements
      (let ((current string)
            (pass grpcurl-vars-max-passes)
            (continue t))
        (while (and continue (> pass 0))
          (setq pass (- pass 1))
          (setq continue nil)
          (setq current (replace-regexp-in-string (regexp-opt (mapcar 'car replacements))
                                                  (lambda (key)
                                                    (setq continue t)
                                                    (cdr (assoc key replacements)))
                                                  current t t)))
        current)
    string))

(defun grpcurl-parse-current ()
  (save-excursion
    (goto-char (grpcurl-current-min))
    (let* ((vars (grpcurl-find-vars-before-point))
           (request-str-no-sub (buffer-substring-no-properties (point) (grpcurl-current-max)))
           (request-str (grpcurl-replace-all-in-string vars request-str-no-sub)))
      (with-temp-buffer
        (insert request-str)
        (goto-char (point-min))
        (let* ((url (buffer-substring-no-properties (line-beginning-position) (line-end-position)))
               (method (progn
                         (forward-line)
                         (beginning-of-line)
                         (buffer-substring-no-properties (line-beginning-position) (line-end-position))))
               (protos (progn (forward-line) (grpcurl-parse-proto)))
               (import-paths (grpcurl-parse-import-path))
               (headers (grpcurl-parse-headers)))
          (when (looking-at grpcurl-empty-line-regexp)
            (forward-line))
          (let* ((cmax (grpcurl-current-max))
                 (body (buffer-substring-no-properties (min (point) cmax) cmax)))
            `((url . ,url)
              (method . ,method)
              (body . ,body)
              (headers . ,headers)
              (protos . ,protos)
              (import-paths . ,import-paths))))))))

(defun grpcurl-process-sentinel (process event)
  (pcase event
      ("finished\n" (with-current-buffer (get-buffer-create "*grpcurl response*")
                      (goto-char (point-min))))
      ("deleted\n" (with-current-buffer (get-buffer-create "*grpcurl response*")
                      (goto-char (point-min))))))

(defun grpcurl-make-shell-command (request)
  (let* ((url (string-trim (alist-get 'url request)))
         (method (string-trim (alist-get 'method request)))
         (body (alist-get 'body request))
         (headers (alist-get 'headers request))
         (protos (alist-get 'protos request))
         (import-paths (alist-get 'import-paths request)))
    (append (list "grpcurl" "-plaintext")
            (-mapcat (lambda (hdr)
                       (list "-H" hdr))
                     headers)
            (-mapcat (lambda (proto)
                       (list "-proto" proto))
                     protos)
            (-mapcat (lambda (import-path)
                       (list "-import-path" import-path))
                     import-paths)
            (list "-d"
                  body
                  url
                  method))))

(defun grpcurl-copy-grpcurl-command ()
  (interactive)
  (let* ((request (grpcurl-parse-current))
         (grpcurl-shell-command (grpcurl-make-shell-command request)))
    (kill-new
     (s-join " " (-map #'shell-quote-argument grpcurl-shell-command)))))

(defun -grpcurl-send-current (switch-to-other)
  (save-excursion
    (let* ((request (grpcurl-parse-current))
           (grpcurl-shell-command (grpcurl-make-shell-command request)))
      (with-current-buffer (get-buffer-create "*grpcurl response*")
        (erase-buffer)
        (let ((p (apply #'start-process
                        (append (list "*grpcurl*" "*grpcurl response*")
                                grpcurl-shell-command))))
          (set-process-sentinel p 'grpcurl-process-sentinel))        
        (grpcurl-response-mode)
        (json-mode))
      (if switch-to-other
          (switch-to-buffer-other-window "*grpcurl response*")))))

(defun grpcurl-send-current ()
  (interactive)
  (-grpcurl-send-current t))

(defun grpcurl-send-current-stay-in-window ()
  (interactive)
  (-grpcurl-send-current nil))

(define-minor-mode grpcurl-response-mode
  "Minor mode to allow additional keybindings in grpcurl response buffer."
  :init-value nil
  :lighter nil
  :keymap '(("q" . (lambda ()
		     (interactive)
		     (quit-window (get-buffer-window (current-buffer))))))
  :group 'grpc)

(defun grpcurl-jump-next ()
  "Jump to next request in buffer."
  (interactive)
  (let ((last-min nil))
    (while (not (eq last-min (goto-char (grpcurl-current-min))))
      (goto-char (grpcurl-current-min))
      (setq last-min (point))))
  (goto-char (+ (grpcurl-current-max) 1))
  (goto-char (grpcurl-current-min)))

(defun grpcurl-jump-prev ()
  "Jump to previous request in buffer."
  (interactive)
  (let* ((current-min (grpcurl-current-min))
         (end-of-entity
          (save-excursion
            (progn (goto-char (grpcurl-current-min))
                   (while (and (or (looking-at "^\s*\\(#.*\\)?$")
                                   (eq (point) current-min))
                               (not (eq (point) (point-min))))
                     (forward-line -1)
                     (beginning-of-line))
                   (point)))))
    (unless (eq (point-min) end-of-entity)
      (goto-char end-of-entity)
      (goto-char (grpcurl-current-min)))))

(defvar grpcurl-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") 'grpcurl-send-current)
    (define-key map (kbd "C-c C-v") 'grpcurl-send-current-stay-in-window)
    (define-key map (kbd "C-c C-n") 'grpcurl-jump-next)
    (define-key map (kbd "C-c C-p") 'grpcurl-jump-prev)

    map)
  "Keymap for grpcurl-mode.")

(defgroup grpcurl-faces nil
  "Faces used in Grpcurl Mode"
  :group 'grpcurl
  :group 'faces)

(defface grpcurl-variable-name-face
  '((t (:inherit font-lock-preprocessor-face)))
  "Face for variable name."
  :group 'grpcurl-faces)

(defface grpcurl-variable-string-face
  '((t (:inherit font-lock-string-face)))
  "Face for variable value (string)."
  :group 'grpcurl-faces)

(defface grpcurl-variable-elisp-face
  '((t (:inherit font-lock-function-name-face)))
  "Face for variable value (Emacs lisp)."
  :group 'grpcurl-faces)

(defface grpcurl-variable-multiline-face
  '((t (:inherit font-lock-doc-face)))
  "Face for multi-line variable value marker."
  :group 'grpcurl-faces)

(defface grpcurl-variable-usage-face
  '((t (:inherit grpcurl-variable-name-face)))
  "Face for variable usage (only used when headers/body is represented as a single variable, not highlighted when variable appears in the middle of other text)."
  :group 'grpcurl-faces)

(defface grpcurl-variable-header-face
  '((t (:inherit grpcurl-variable-name-face)))
  "Face for variable usage (only used when headers/body is represented as a single variable, not highlighted when variable appears in the middle of other text)."
  :group 'grpcurl-faces)

(defface grpcurl-variable-builtin-face
  '((t (:inherit font-lock-builtin-face)))
  "Face for builtins."
  :group 'grpcurl-faces)

(defconst grpcurl-mode-keywords
  (list (list grpcurl-svar-regexp '(1 'grpcurl-variable-name-face) '(2 'grpcurl-variable-string-face))
        (list grpcurl-evar-regexp '(1 'grpcurl-variable-name-face) '(2 'grpcurl-variable-elisp-face t))
        (list grpcurl-mvar-regexp '(1 'grpcurl-variable-name-face) '(2 'grpcurl-variable-multiline-face t))
        (list grpcurl-use-var-regexp '(1 'grpcurl-variable-usage-face))
        (list grpcurl-header-regexp '(1 'grpcurl-variable-name-face))
        (list grpcurl-proto-regexp '(1 'grpcurl-variable-builtin-face))
        (list grpcurl-import-path-regexp '(1 'grpcurl-variable-builtin-face))))

;;;###autoload
(define-derived-mode grpcurl-mode fundamental-mode "grpcurl"
  "Turn on grpcurl mode."
  (set (make-local-variable 'comment-start) "# ")
  (set (make-local-variable 'comment-start-skip) "# *")
  (set (make-local-variable 'comment-column) 48)

  (set (make-local-variable 'font-lock-defaults) '(grpcurl-mode-keywords))
  (add-to-invisibility-spec '(outline . t)))

(provide 'grpcurl)
