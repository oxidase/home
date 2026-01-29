;;; -*- lexical-binding: t; -*-
;;; cosmos-mode.el --- Major mode for COSMOS with ERB support

;; Author: Michael Krasnyk
;; Version: 2.0
;; Keywords: languages, cosmos, ccsds, erb, ruby

;;; Commentary:
;; Major mode for editing COSMOS cmd_tlm files with ERB syntax highlighting

;;; Code:

(defvar cosmos-mode-hook nil
  "Hook run when entering COSMOS mode.")

;; Define keyword groups
(defconst cosmos-keywords
  '(
    "ACCESSOR"
    "ALLOW_SHORT"
    "APPEND_ARRAY_ITEM"
    "APPEND_ID_ITEM"
    "APPEND_ID_PARAMETER"
    "APPEND_ITEM"
    "APPEND_PARAMETER"
    "ARRAY"
    "ARRAYPLOT"
    "ARRAY_ITEM"
    "AUTO_SCREEN_CODE"
    "BLOCK"
    "BUTTON"
    "CANVAS"
    "CANVASDOT"
    "CANVASIMAGE"
    "CANVASIMAGEVALUE"
    "CANVASLABEL"
    "CANVASLABELVALUE"
    "CANVASLINE"
    "CANVASLINEVALUE"
    "CHECKBUTTON"
    "CMD_UNIQUE_ID_MODE"
    "COMBOBOX"
    "COMMAND"
    "COMMANDS"
    "DATE"
    "DEFAULT_VALUE"
    "DELETE_ITEM"
    "DELETE_PARAMETER"
    "DERIVED_ITEM"
    "DERIVED_PARAMETER"
    "DESCRIPTION"
    "DISABLE"
    "DISABLE_MESSAGES"
    "END"
    "FILECHECKSUM"
    "FILEDISPLAY"
    "FORMATVALUE"
    "FORMAT_STRING"
    "GENERIC_CONVERSION"
    "GLOBAL_SETTING"
    "GLOBAL_SUBSETTING"
    "HAZARDOUS"
    "HIDDEN"
    "HORIZONTAL"
    "HORIZONTALBOX"
    "HORIZONTALLINE"
    "ID_ITEM"
    "ID_PARAMETER"
    "IFRAME"
    "IGNORE_ITEM"
    "IGNORE_PARAMETER"
    "IMAGEVIEWER"
    "INTERFACE"
    "ITEM"
    "KEY"
    "LABEL"
    "LABELLED"
    "LABELPROGRESSBAR"
    "LABELSPARKLINE"
    "LABELVALUE"
    "LABELVALUEDESC"
    "LABELVALUELIMITSBAR"
    "LABELVALUELIMITSCOLUMN"
    "LABELVALUERANGEBAR"
    "LANGUAGE"
    "LED"
    "LIMITS"
    "LIMITSBAR"
    "LIMITSCOLOR"
    "LIMITSCOLUMN"
    "LIMITS_GROUP"
    "LIMITS_GROUP_ITEM"
    "LIMITS_RESPONSE"
    "LINEGRAPH"
    "MATRIXBYCOLUMNS"
    "MAXIMUM_VALUE"
    "META"
    "MICROSERVICE"
    "MINIMUM_VALUE"
    "NAMED_WIDGET"
    "NEEDS_DEPENDENCIES"
    "OVERFLOW"
    "OVERLAP"
    "PARAMETER"
    "POLY_CONVERSION"
    "PROCESSOR"
    "PROGRESSBAR"
    "PROTOCOL"
    "RADIOBUTTON"
    "RADIOGROUP"
    "RANGEBAR"
    "READ"
    "READWRITE"
    "REQUIRE"
    "ROLLUP"
    "ROUTER"
    "SCREEN"
    "SCRIPT_ENGINE"
    "SCROLLWINDOW"
    "SEG_CONVERSION"
    "SELECT_COMMAND"
    "SELECT_ITEM"
    "SELECT_PARAMETER"
    "SELECT_TABLE"
    "SELECT_TELEMETRY"
    "SETTING"
    "SIGNAL"
    "SPACER"
    "SPARKLINE"
    "STALE_TIME"
    "STATE"
    "SUBSETTING"
    "TABBOOK"
    "TABITEM"
    "TABLE"
    "TABLEFILE"
    "TARGET"
    "TELEMETRY"
    "TEXTBOX"
    "TEXTFIELD"
    "TIME"
    "TITLE"
    "TLM_UNIQUE_ID_MODE"
    "TOOL"
    "TOOLTIP"
    "UNITS"
    "VALUE"
    "VALUELIMITSBAR"
    "VALUELIMITSCOLUMN"
    "VALUERANGEBAR"
    "VARIABLE"
    "VARIABLE_DESCRIPTION"
    "VARIABLE_STATE"
    "VERTICAL"
    "VERTICALBOX"
    "WIDGET"
    "WRITE"
    )
  "COSMOS keywords.")

(defconst cosmos-data-types
  '("UINT" "INT" "FLOAT" "STRING" "BLOCK" "DERIVED"
    "BIG_ENDIAN" "LITTLE_ENDIAN")
  "COSMOS data types and endianness.")

(defconst cosmos-special-values
  '("MIN" "MAX" "nil" "null" "true" "false" "BURST" "ERROR" "DISCONNECT"
    "DEFAULT" "ENABLED" "DISABLED" "GREEN" "YELLOW" "RED" "BLUE")
  "COSMOS special values.")

;; ERB-specific keywords
(defconst erb-ruby-keywords
  '("if" "elsif" "else" "end" "unless" "case" "when"
    "while" "until" "for" "break" "next" "redo" "retry"
    "def" "class" "module" "begin" "rescue" "ensure"
    "do" "return" "yield" "super" "self" "true" "false" "nil"
    "and" "or" "not" "in")
  "Ruby keywords used in ERB blocks.")

;; Face definitions for ERB
(defface cosmos-erb-face
  '((t :background "#eaeaff" :foreground "#111111"))
  "Face for ERB blocks background."
  :group 'cosmos-faces)

(defface cosmos-erb-delimiter-face
  '((t :background "#dadaff" :foreground "#111188" :weight bold))
  "Face for ERB delimiters (<% %>)."
  :group 'cosmos-faces)

(defface cosmos-erb-keyword-face
  '((t :foreground "#c792ea" :weight bold))
  "Face for Ruby keywords in ERB blocks."
  :group 'cosmos-faces)

(defface cosmos-erb-variable-face
  '((t :foreground "#82aaff"))
  "Face for Ruby variables in ERB blocks."
  :group 'cosmos-faces)

(defface cosmos-erb-string-face
  '((t :foreground "#c3e88d"))
  "Face for Ruby strings in ERB blocks."
  :group 'cosmos-faces)

(defface cosmos-erb-comment-face
  '((t :foreground "#546e7a" :slant italic))
  "Face for Ruby comments in ERB blocks."
  :group 'cosmos-faces)

;; Create the regex for syntax highlighting
(defconst cosmos-font-lock-keywords
  (list
   ;; ERB blocks with background - MUST BE FIRST
   ;; <%= ... %> (output)
   '("\\(<%=\\)\\(\\(?:.\\|\n\\)*?\\)\\(%>\\)"
     (1 'cosmos-erb-delimiter-face)
     (2 'cosmos-erb-face)
     (3 'cosmos-erb-delimiter-face))

   ;; <% ... %> (code)
   '("\\(<%\\)\\(\\(?:.\\|\n\\)*?\\)\\(%>\\)"
     (1 'cosmos-erb-delimiter-face)
     (2 'cosmos-erb-face)
     (3 'cosmos-erb-delimiter-face))

   ;; <%# ... %> (comments)
   '("\\(<%#\\)\\(\\(?:.\\|\n\\)*?\\)\\(%>\\)"
     (1 'cosmos-erb-delimiter-face)
     (2 'cosmos-erb-comment-face)
     (3 'cosmos-erb-delimiter-face))

   ;; Ruby keywords inside ERB blocks
   `(,(concat "<%=?\\s-*\\(?:.\\|\n\\)*?"
              "\\<\\(" (regexp-opt erb-ruby-keywords) "\\)\\>"
              "\\(?:.\\|\n\\)*?%>")
     1 'cosmos-erb-keyword-face t)

   ;; Ruby instance variables (@var) in ERB
   '("<%=?\\(?:.\\|\n\\)*?\\(@[a-zA-Z_][a-zA-Z0-9_]*\\)\\(?:.\\|\n\\)*?%>"
     1 'cosmos-erb-variable-face t)

   ;; Ruby symbols (:symbol) in ERB
   '("<%=?\\(?:.\\|\n\\)*?\\(:[a-zA-Z_][a-zA-Z0-9_]*\\)\\(?:.\\|\n\\)*?%>"
     1 'font-lock-constant-face t)

   ;; Ruby strings in ERB
   '("<%=?\\(?:.\\|\n\\)*?\\(\"[^\"]*\"\\|'[^']*'\\)\\(?:.\\|\n\\)*?%>"
     1 'cosmos-erb-string-face t)

   ;; COSMOS Keywords (outside ERB)
   (cons (regexp-opt cosmos-keywords 'words)
         font-lock-keyword-face)

   ;; Data types and endianness
   (cons (regexp-opt cosmos-data-types 'words)
         font-lock-type-face)

   ;; Special values (MIN, MAX, nil, etc.)
   (cons (regexp-opt cosmos-special-values 'words)
         font-lock-constant-face)

   ;; Target names (after COMMAND, TELEMETRY, TARGET keywords)
   '("\\(?:COMMAND\\|TELEMETRY\\|TARGET\\|INTERFACE\\|ROUTER\\)\\s-+\\([A-Z0-9_]+\\)"
     1 font-lock-function-name-face)

   ;; Command/Telemetry packet names (third word after COMMAND/TELEMETRY)
   '("\\(?:COMMAND\\|TELEMETRY\\)\\s-+[A-Z0-9_]+\\s-+\\([A-Z0-9_]+\\)"
     1 font-lock-variable-name-face)

   ;; Parameter/Item names (SCREAMING_SNAKE_CASE identifiers)
   '("\\<\\([A-Z][A-Z0-9_]*\\)\\>" 1 font-lock-variable-name-face)

   ;; Strings (double-quoted) - outside ERB
   '("\"[^\"]*\"" . font-lock-string-face)

   ;; Numbers (integers, floats, hex)
   '("\\<\\(?:0[xX][0-9A-Fa-f]+\\|[0-9]+\\.?[0-9]*\\(?:[eE][+-]?[0-9]+\\)?\\)\\>"
     . font-lock-constant-face)

   ;; Comments (# style) - outside ERB
   '("^[ \t]*#.*$" . font-lock-comment-face)

   ;; File paths and protocols
   '("\\(?:openc3\\|/[a-zA-Z0-9_/.-]+\\)\\.\\(?:rb\\|py\\|txt\\)"
     . font-lock-builtin-face))
  "Keyword highlighting for COSMOS mode.")

;; Syntax table
(defvar cosmos-mode-syntax-table
  (let ((table (make-syntax-table)))
    ;; Comments start with #
    (modify-syntax-entry ?# "<" table)
    (modify-syntax-entry ?\n ">" table)
    ;; Strings
    (modify-syntax-entry ?\" "\"" table)
    (modify-syntax-entry ?\' "\"" table)
    ;; Underscores are part of words
    (modify-syntax-entry ?_ "w" table)
    ;; Dashes in identifiers
    (modify-syntax-entry ?- "w" table)
    ;; ERB delimiters
    (modify-syntax-entry ?< "." table)
    (modify-syntax-entry ?> "." table)
    (modify-syntax-entry ?% "." table)
    table)
  "Syntax table for COSMOS mode.")

;; Indentation (enhanced for ERB)
(defun cosmos-indent-line ()
  "Indent current line as COSMOS code, accounting for ERB blocks."
  (interactive)
  (beginning-of-line)
  (if (bobp)
      (indent-line-to 0)
    (let ((not-indented t) cur-indent in-erb)
      ;; Check if we're inside an ERB block
      (save-excursion
        (setq in-erb (cosmos-in-erb-block-p)))

      (if (looking-at "^[ \t]*END\\|^[ \t]*%>\\|^[ \t]*<%.*end")
          ;; END or closing ERB decreases indent
          (progn
            (save-excursion
              (forward-line -1)
              (setq cur-indent (max 0 (- (current-indentation) 2))))
            (if (< cur-indent 0)
                (setq cur-indent 0)))
        (save-excursion
          (while not-indented
            (forward-line -1)
            (if (bobp)
                (setq not-indented nil)
              (cond
               ;; After ERB opening with if/for/etc
               ((looking-at "^[ \t]*<%.*\\(?:if\\|unless\\|for\\|while\\|def\\|class\\|begin\\|do\\)\\(?:[^%]\\|%[^>]\\)*$")
                (setq cur-indent (+ (current-indentation) 2))
                (setq not-indented nil))
               ;; After SCREEN, VERTICAL, etc.
               ((looking-at "^[ \t]*\\(?:SCREEN\\|VERTICAL\\|HORIZONTAL\\|TABBOOK\\)")
                (setq cur-indent (+ (current-indentation) 2))
                (setq not-indented nil))
               ;; After END
               ((looking-at "^[ \t]*END\\|^[ \t]*<%.*end")
                (setq cur-indent (current-indentation))
                (setq not-indented nil))
               ;; After main keywords
               ((looking-at "^[ \t]*\\(?:COMMAND\\|TELEMETRY\\|INTERFACE\\|TARGET\\)")
                (setq cur-indent (current-indentation))
                (setq not-indented nil))
               ;; After APPEND_* or other item definitions
               ((looking-at "^[ \t]*\\(?:APPEND_\\|ID_\\|SELECT_\\|STATE\\|LIMITS\\)")
                (setq cur-indent (+ (current-indentation) 2))
                (setq not-indented nil))
               ;; Default: same as previous line
               (t
                (setq cur-indent (current-indentation))
                (setq not-indented nil)))))))
      (if cur-indent
          (indent-line-to cur-indent)
        (indent-line-to 0)))))

(defun cosmos-in-erb-block-p ()
  "Check if point is inside an ERB block."
  (save-excursion
    (let ((pos (point))
          (start nil)
          (end nil))
      ;; Search backward for <% or <%=
      (when (re-search-backward "<%=?" nil t)
        (setq start (point)))
      ;; Search forward for %>
      (when (re-search-forward "%>" nil t)
        (setq end (point)))
      ;; We're in an ERB block if both exist and pos is between them
      (and start end (>= pos start) (<= pos end)))))

;; Mode map
(defvar cosmos-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "RET") 'newline-and-indent)
    (define-key map (kbd "C-c C-c") 'comment-region)
    (define-key map (kbd "C-c C-u") 'uncomment-region)
    ;; (define-key map (kbd "C-c C-e") 'cosmos-insert-erb-block)
    ;; (define-key map (kbd "C-c C-o") 'cosmos-insert-erb-output)
    map)
  "Keymap for COSMOS mode.")

;; Helper functions to insert ERB blocks
(defun cosmos-insert-erb-block ()
  "Insert an ERB code block."
  (interactive)
  (insert "<% ")
  (save-excursion
    (insert " %>")))

(defun cosmos-insert-erb-output ()
  "Insert an ERB output block."
  (interactive)
  (insert "<%= ")
  (save-excursion
    (insert " %>")))

;; Define the mode
;;;###autoload
(define-derived-mode cosmos-mode prog-mode "COSMOS"
  "Major mode for editing COSMOS command and telemetry files with ERB support."
  :syntax-table cosmos-mode-syntax-table

  ;; Set up font-lock
  (setq font-lock-defaults '(cosmos-font-lock-keywords nil nil))
  (setq font-lock-multiline t)  ; Enable multiline font-locking for ERB

  ;; Comments
  (setq-local comment-start "# ")
  (setq-local comment-end "")
  (setq-local comment-start-skip "#+\\s-*")

  ;; Indentation
  (setq-local indent-line-function 'cosmos-indent-line)
  (setq-local tab-width 2)

  ;; Electric indent
  ;(setq-local electric-indent-chars (append "END" electric-indent-chars))
  )

;; Imenu support
(defvar cosmos-imenu-generic-expression
  '(("Commands" "^\\s-*COMMAND\\s-+\\([A-Z0-9_]+\\)\\s-+\\([A-Z0-9_]+\\)" 2)
    ("Telemetry" "^\\s-*TELEMETRY\\s-+\\([A-Z0-9_]+\\)\\s-+\\([A-Z0-9_]+\\)" 2)
    ("Interfaces" "^\\s-*INTERFACE\\s-+\\([A-Z0-9_]+\\)" 1)
    ("Targets" "^\\s-*TARGET\\s-+\\([A-Z0-9_]+\\)" 1)
    ("ERB Blocks" "<%.*?%>" 0))
  "Imenu patterns for COSMOS mode.")

(add-hook 'cosmos-mode-hook
          (lambda ()
            (setq imenu-generic-expression cosmos-imenu-generic-expression)))

;; Auto-mode-alist
;;;###autoload
(add-to-list 'auto-mode-alist '("\\(target\\|plugin\\|cmd\\|tlm\\)\\.txt\\'" . cosmos-mode))

(provide 'cosmos-mode)

;;; cosmos-mode.el ends here
