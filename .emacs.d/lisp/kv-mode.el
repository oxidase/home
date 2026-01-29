;;; kv-mode.el --- Major mode for simple "keyword type value" files -*- lexical-binding: t; -*-

;; Basic major mode for lines like:
;;   keyword type value
;; where 'keyword' and 'type' are identifier tokens and 'value' is the rest of the line.

(defvar kv-mode-hook nil
  "Hook run when entering kv-mode.")

(defgroup kv-mode nil
  "Major mode for simple key-type-value files."
  :group 'languages)

(defface kv-keyword-face
  '((t :inherit font-lock-keyword-face))
  "Face for keywords in kv-mode."
  :group 'kv-mode)

(defface kv-type-face
  '((t :inherit font-lock-type-face))
  "Face for types in kv-mode."
  :group 'kv-mode)

(defface kv-value-face
  '((t))
  "Face for values in kv-mode."
  :group 'kv-mode)

;; main regexp:
;;  ^\s* (keyword)  \s+ (type)  \s+ (value.*)$
;; groups 1/2/3 map to faces above
(defvar kv--font-lock-keywords
  `(
    ;; full line key type value
    ("^\\s-*\\([[:alnum:]_/:-]+\\)\\s-+\\([[:alnum:]_<>._-]+\\)\\s-+\\(.*\\)$"
     (1 'kv-keyword-face)
     (2 'kv-type-face)
     (3 'kv-value-face))

    ;; also highlight numeric literals inside the value
    ("\\<\\([0-9]+\\(?:\\.[0-9]*\\)?\\)\\>" . 'font-lock-constant-face)

    ;; highlight quoted strings inside values
    ("\"[^\"]*\"" . 'font-lock-string-face)
    ("'[^']*'" . 'font-lock-string-face)
    )
  "Font lock keywords for kv-mode.")

;;;###autoload
(define-derived-mode kv-mode prog-mode "KV"
  "Major mode for simple `keyword type value` files.

Each non-empty line is expected to be:
    keyword type value

- `keyword` and `type` are identifier-like tokens.
- `value` is the remainder of the line (numbers and strings inside it
  are additionally highlighted).

You can customize faces `kv-keyword-face`, `kv-type-face`, and `kv-value-face`."
  ;; syntax table: treat # as comment start (optional). If you don't want this, remove/comment out.
  (modify-syntax-entry ?# "<" kv-mode-syntax-table)
  (modify-syntax-entry ?\n ">" kv-mode-syntax-table)
  (modify-syntax-entry ?_ "w" kv-mode-syntax-table)

  ;; Font lock
  (setq-local font-lock-defaults '(kv--font-lock-keywords))

  ;; Simple indentation: align value after type (optional small helper)
  (setq-local indent-line-function #'kv-indent-line))

(defun kv-indent-line ()
  "Indent current line: keep the existing indentation for now."
  (interactive)
  (let ((indent 0)) ; no auto indentation by default — change as desired
    (save-excursion
      (beginning-of-line)
      (if (looking-at "^\\s-*\\([[:alnum:]_:-]+\\)\\s-+\\([[:alnum:]_<>._-]+\\)\\s-+")
          (setq indent (match-beginning 3))
        (setq indent 0)))
    (indent-line-to (max indent 0))))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.kv\\'" . kv-mode))

(provide 'kv-mode)
;;; kv-mode.el ends here
