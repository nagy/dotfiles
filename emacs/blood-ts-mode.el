;;; blood-ts-mode.el --- Blood language support -*- lexical-binding: t; -*-
;; Package-Requires: ((emacs "30.1"))

;;; Commentary:
;;
;; Tree-sitter support for Blood.  Tested against tree-sitter-blood at
;; commit 53868306130cb4039580b2d12bf9d57684f93ab8.

;;; Code:

(require 'treesit)
(require 'subr-x)
(eval-when-compile (require 'rx))
(treesit-declare-unavailable-functions)

(defconst blood-ts-mode--indent-offset 4
  "Number of spaces for each indentation step in `blood-ts-mode'.")

(defvar blood-ts-mode--syntax-table
  (let ((table (make-syntax-table)))
    (modify-syntax-entry ?_  "_"     table)
    (modify-syntax-entry ?\\ "\\"    table)
    (modify-syntax-entry ?+  "."     table)
    (modify-syntax-entry ?-  "."     table)
    (modify-syntax-entry ?=  "."     table)
    (modify-syntax-entry ?%  "."     table)
    (modify-syntax-entry ?<  "."     table)
    (modify-syntax-entry ?>  "."     table)
    (modify-syntax-entry ?&  "."     table)
    (modify-syntax-entry ?|  "."     table)
    (modify-syntax-entry ?^  "."     table)
    (modify-syntax-entry ?!  "."     table)
    (modify-syntax-entry ?@  "."     table)
    (modify-syntax-entry ?~  "."     table)
    (modify-syntax-entry ??  "."     table)
    (modify-syntax-entry ?\" "\""    table)
    (modify-syntax-entry ?\' "\""    table)
    (modify-syntax-entry ?/  ". 124b" table)
    (modify-syntax-entry ?\n "> b"    table)
    table)
  "Syntax table for `blood-ts-mode'.")

(defconst blood-ts-mode--keywords
  '("namespace" "struct" "enum" "const" "test" "prop" "trait" "impl"
    "type" "service" "shareable" "extern" "default" "layer" "bundle"
    "linear" "dyn" "requires" "ensures" "needs" "fails" "where" "let"
    "mut" "move" "view" "is" "in" "as" "from" "catch" "provide" "defer"
    "errdefer" "fn" "if" "else" "match" "loop" "while" "for"
    "continue" "return" "break" "try" "assert" "fail" "scope" "fork"
    "all" "race" "race_ok" "with_timeout")
  "Blood keywords for tree-sitter font-locking.")

(defconst blood-ts-mode--operators
  '("+" "-" "*" "/" "%" "&" "|" "^" "!" "~" ".." "..=" "..." "->" "=>"
    "==" "!=" "<=" ">=" "<<" ">>" "&&" "||" "??" "+=" "-=" "*=" "/="
    "%=" "&=" "|=" "^=" "<<=" ">>=" "=" "<" ">" "?")
  "Blood operators for tree-sitter font-locking.")

(defun blood-ts-mode--fontify-string (node override start end &rest _)
  "Fontify Blood string NODE, leaving interpolation expressions to other rules."
  (let ((pos (treesit-node-start node))
        (node-end (treesit-node-end node)))
    (dolist (child (treesit-node-children node t))
      (when (equal (treesit-node-type child) "interpolation_expression")
        (when (< pos (treesit-node-start child))
          (treesit-fontify-with-override
           pos (treesit-node-start child) 'font-lock-string-face override start end))
        (setq pos (treesit-node-end child))))
    (when (< pos node-end)
      (treesit-fontify-with-override
       pos node-end 'font-lock-string-face override start end))))

(defun blood-ts-mode--fontify-interpolation-expression (node override start end &rest _)
  "Fontify the delimiters of interpolation expression NODE."
  (let* ((beg (treesit-node-start node))
         (node-end (treesit-node-end node))
         (expr (treesit-node-child node 0 t)))
    (if expr
        (progn
          (treesit-fontify-with-override
           beg (treesit-node-start expr) 'font-lock-escape-face override start end)
          (treesit-fontify-with-override
           (treesit-node-end expr) node-end 'font-lock-escape-face override start end))
      (treesit-fontify-with-override
       beg node-end 'font-lock-escape-face override start end))))

(defvar blood-ts-mode--font-lock-settings
  (treesit-font-lock-rules
   :language 'blood
   :feature 'comment
   '((doc_comment) @font-lock-doc-face
     [(line_comment) (shebang)] @font-lock-comment-face)

   :language 'blood
   :feature 'string
   '([(raw_string) (block_string) (bytes_string) (c_string) (char)]
     @font-lock-string-face
     (string) @blood-ts-mode--fontify-string)

   :language 'blood
   :feature 'escape-sequence
   :override t
   '((escape_sequence) @font-lock-escape-face
     (string_dollar) @font-lock-escape-face)

   :language 'blood
   :feature 'string-interpolation
   :override t
   '((interpolation_name) @font-lock-variable-use-face
     (interpolation_expression) @blood-ts-mode--fontify-interpolation-expression)

   :language 'blood
   :feature 'number
   '((number) @font-lock-number-face)

   :language 'blood
   :feature 'constant
   '((boolean) @font-lock-constant-face
     (variant name: [(identifier) (raw_identifier)] @font-lock-constant-face)
     (implicit_variant [(identifier) (raw_identifier)] @font-lock-constant-face)
     (manifest_item ["Package" "Workspace"] @font-lock-constant-face))

   :language 'blood
   :feature 'keyword
   `((visibility) @font-lock-keyword-face
     [,@blood-ts-mode--keywords] @font-lock-keyword-face
     (self) @font-lock-variable-use-face
     (quote_open) @font-lock-keyword-face)

   :language 'blood
   :feature 'attribute
   '((attribute) @font-lock-preprocessor-face
     (pin) @font-lock-preprocessor-face
     (dollar_hole) @font-lock-variable-use-face)

   :language 'blood
   :feature 'type
   `(((type_segment [(identifier) (raw_identifier)] @font-lock-builtin-face)
      (:match "\\`\\(?:simd\\|buf\\)\\'" @font-lock-builtin-face))
     (scalar_type) @font-lock-type-face
     (self_type) @font-lock-type-face
     (type_segment [(identifier) (raw_identifier)] @font-lock-type-face)
     (type_parameter name: [(identifier) (raw_identifier)] @font-lock-type-face)
     (construct_expr
      (path (path_segment
             name: [(identifier) (raw_identifier)] @font-lock-type-face)))
     (construct_expr
      (member_expr
       property: [(identifier) (raw_identifier)] @font-lock-type-face)))

   :language 'blood
   :feature 'definition
   '((fn_item name: [(identifier) (raw_identifier)] @font-lock-function-name-face)
     (struct_item name: [(identifier) (raw_identifier)] @font-lock-type-face)
     (enum_item name: [(identifier) (raw_identifier)] @font-lock-type-face)
     (trait_item name: [(identifier) (raw_identifier)] @font-lock-type-face)
     (type_item name: [(identifier) (raw_identifier)] @font-lock-type-face)
     (const_item name: [(identifier) (raw_identifier)] @font-lock-constant-face)
     (service_item name: [(identifier) (raw_identifier)] @font-lock-type-face)
     (layer_item name: [(identifier) (raw_identifier)] @font-lock-type-face)
     (bundle_item name: [(identifier) (raw_identifier)] @font-lock-type-face)
     (namespace_item [(identifier) (raw_identifier)] @font-lock-type-face)
     (parameter name: [(identifier) (raw_identifier)] @font-lock-variable-name-face)
     (closure_parameter name: [(identifier) (raw_identifier)] @font-lock-variable-name-face)
     (block_params name: [(identifier) (raw_identifier)] @font-lock-variable-name-face)
     (let_member name: [(identifier) (raw_identifier)] @font-lock-variable-name-face))

   :language 'blood
   :feature 'function
   '((call_expr
      function: (primary
                 (path
                  (path_segment
                   name: [(identifier) (raw_identifier)]
                   @font-lock-function-call-face))))
     (call_expr
      function: (member_expr
                 property: [(identifier) (raw_identifier)]
                 @font-lock-function-call-face))
     (call_expr
      function: (applied_member_expr
                 property: [(identifier) (raw_identifier)]
                 @font-lock-function-call-face))
     (generic_call_expr
      function: (primary
                 (path
                  (path_segment
                   name: [(identifier) (raw_identifier)]
                   @font-lock-function-call-face))))
     (generic_call_expr
      function: (member_expr
                 property: [(identifier) (raw_identifier)]
                 @font-lock-function-call-face))
     (generic_call_expr
      function: (applied_member_expr
                 property: [(identifier) (raw_identifier)]
                 @font-lock-function-call-face)))

   :language 'blood
   :feature 'property
   '((member_expr property: [(identifier) (raw_identifier)] @font-lock-property-use-face)
     (applied_member_expr property: [(identifier) (raw_identifier)] @font-lock-property-use-face)
     (field name: [(identifier) (raw_identifier)] @font-lock-property-name-face)
     (field_initializer name: [(identifier) (raw_identifier)] @font-lock-property-use-face)
     (argument label: [(identifier) (raw_identifier)] @font-lock-property-use-face))

   :language 'blood
   :feature 'operator
   `([,@blood-ts-mode--operators] @font-lock-operator-face)

   :language 'blood
   :feature 'bracket
   '(["(" ")" "[" "]" "{" "}"] @font-lock-bracket-face)

   :language 'blood
   :feature 'delimiter
   '(["," ";" ":" "::" "."] @font-lock-delimiter-face)

   :language 'blood
   :feature 'variable
   '((identifier) @font-lock-variable-use-face
     (raw_identifier) @font-lock-variable-use-face)

   :language 'blood
   :feature 'error
   :override t
   '((ERROR) @font-lock-warning-face))
  "Tree-sitter font-lock settings for `blood-ts-mode'.")

(defvar blood-ts-mode--indent-rules
  `((blood
     ((parent-is "source_file") column-0 0)
     ((node-is "}") parent-bol 0)
     ((node-is ")") parent-bol 0)
     ((node-is "]") parent-bol 0)
     ((parent-is "block") parent-bol blood-ts-mode--indent-offset)
     ((parent-is "parameters") parent-bol blood-ts-mode--indent-offset)
     ((parent-is "type_parameters") parent-bol blood-ts-mode--indent-offset)
     ((parent-is "type_arguments") parent-bol blood-ts-mode--indent-offset)
     ((parent-is "list_expr") parent-bol blood-ts-mode--indent-offset)
     ((parent-is "tuple_expr") parent-bol blood-ts-mode--indent-offset)
     ((parent-is "map_literal") parent-bol blood-ts-mode--indent-offset)
     ((parent-is "brace_list") parent-bol blood-ts-mode--indent-offset)
     ((parent-is "construct_expr") parent-bol blood-ts-mode--indent-offset)
     ((parent-is "match_expr") parent-bol blood-ts-mode--indent-offset)
     ((parent-is "struct_item") parent-bol blood-ts-mode--indent-offset)
     ((parent-is "enum_item") parent-bol blood-ts-mode--indent-offset)
     ((parent-is "trait_item") parent-bol blood-ts-mode--indent-offset)
     ((parent-is "impl_item") parent-bol blood-ts-mode--indent-offset)
     ((parent-is "service_item") parent-bol blood-ts-mode--indent-offset)
     ((parent-is "layer_item") parent-bol blood-ts-mode--indent-offset)
     ((parent-is "manifest_item") parent-bol blood-ts-mode--indent-offset)
     (no-node parent-bol 0)))
  "Tree-sitter indent rules for `blood-ts-mode'.")

(defun blood-ts-mode--defun-name (node)
  "Return the name of the Blood defun NODE."
  (pcase (treesit-node-type node)
    ("impl_item"
     (let ((trait (treesit-node-child-by-field-name node "trait"))
           (type (treesit-node-child-by-field-name node "type")))
       (when (and trait type)
         (format "%s for %s"
                 (string-trim (treesit-node-text trait t))
                 (string-trim (treesit-node-text type t))))))
    ("namespace_item"
     (string-trim
      (replace-regexp-in-string
       "\\`namespace[[:space:]]+" ""
       (treesit-node-text node t))))
    (_
     (when-let* ((name (treesit-node-child-by-field-name node "name")))
       (let ((text (treesit-node-text name t)))
         (if (equal (treesit-node-type name) "string")
             (string-trim text "\"" "\"")
           (string-trim text)))))))

;;;###autoload
(define-derived-mode blood-ts-mode prog-mode "Blood"
  "Major mode for editing Blood files, powered by tree-sitter."
  :group 'blood
  :syntax-table blood-ts-mode--syntax-table

  (when (treesit-ready-p 'blood)
    (setq treesit-primary-parser (treesit-parser-create 'blood))

    (setq-local comment-start "// ")
    (setq-local comment-end "")
    (setq-local comment-start-skip "//+\\s-*")

    (setq-local indent-tabs-mode nil)
    (setq-local electric-indent-chars
                (append "{}():;," electric-indent-chars))

    (setq-local treesit-font-lock-settings blood-ts-mode--font-lock-settings)
    (setq-local treesit-font-lock-feature-list
                '((comment definition)
                  (keyword string type)
                  (constant escape-sequence number string-interpolation attribute)
                  (bracket delimiter error function operator property variable)))

    (setq-local treesit-simple-indent-rules blood-ts-mode--indent-rules)

    (setq-local treesit-defun-type-regexp
                (regexp-opt '("fn_item" "struct_item" "enum_item"
                              "trait_item" "impl_item" "type_item"
                              "const_item" "service_item" "layer_item"
                              "bundle_item" "namespace_item" "test_item")))
    (setq-local treesit-defun-name-function #'blood-ts-mode--defun-name)

    (setq-local treesit-simple-imenu-settings
                '(("Namespace" "\\`namespace_item\\'" nil nil)
                  ("Service" "\\`service_item\\'" nil nil)
                  ("Layer" "\\`layer_item\\'" nil nil)
                  ("Bundle" "\\`bundle_item\\'" nil nil)
                  ("Struct" "\\`struct_item\\'" nil nil)
                  ("Enum" "\\`enum_item\\'" nil nil)
                  ("Trait" "\\`trait_item\\'" nil nil)
                  ("Impl" "\\`impl_item\\'" nil nil)
                  ("Type" "\\`type_item\\'" nil nil)
                  ("Const" "\\`const_item\\'" nil nil)
                  ("Function" "\\`fn_item\\'" nil nil)
                  ("Test" "\\`test_item\\'" nil nil)))

    (setq-local treesit-outline-predicate
                (rx bos (or "namespace_item" "fn_item" "struct_item"
                            "enum_item" "trait_item" "impl_item"
                            "type_item" "const_item" "service_item"
                            "layer_item" "bundle_item" "test_item")
                    eos))

    (setq-local treesit-thing-settings
                `((blood
                   (list ,(rx bos (or "block" "parameters" "type_parameters"
                                      "type_arguments" "list_expr" "tuple_expr"
                                      "brace_list")
                              eos)))))

    (treesit-major-mode-setup)))

;;;###autoload
(add-to-list 'auto-mode-alist '("\\.blood\\'" . blood-ts-mode))

(provide 'blood-ts-mode)
;;; blood-ts-mode.el ends here
