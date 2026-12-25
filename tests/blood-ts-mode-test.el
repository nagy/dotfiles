;;; blood-ts-mode-test.el --- Tests for blood-ts-mode -*- lexical-binding: t; -*-

(require 'ert)
(require 'treesit)
(require 'blood-ts-mode)

(defconst blood-ts-mode-test--sample
  "#!/usr/bin/env blood
namespace demo.app

/// Doc comment for add
pub fn add(a: i32, b: i32) -> i32 {
    let result = a + b
    if result > 0 {
        return result
    } else {
        return 0
    }
}

@derive(Clone)
pub struct Point<T> {
    x: T,
    y: T,
}

enum Color {
    Red,
    Rgb(u8, u8, u8),
}

trait Show {
    fn show(self: Self) -> str;
}

impl<T> Show for Point<T> {
    fn show(self: Self) -> str {
        let msg = \"point $name ${self.x} $$\"
        return msg
    }
}

service Greeter {
    let prefix: str = \"hi\"
    fn greet(name: str) -> str {
        match name {
            \"a\" => prefix,
            _ => \"other\",
        }
    }
}

fn f(x: simd) -> buf {}

test \"adds numbers\" {
    let p = Point { x: 1, y: 2 }
    let c = .Red
    assert add(p.x, 2) == 3;
}
")

(ert-deftest blood-ts-mode-parses-and-fontifies-sample ()
  (skip-unless (and (treesit-available-p)
                    (treesit-language-available-p 'blood)))
  (with-temp-buffer
    (insert blood-ts-mode-test--sample)
    (let ((treesit-font-lock-level 4))
      (blood-ts-mode))
    (should (eq major-mode 'blood-ts-mode))
    (should-not (treesit-node-check
                 (treesit-parser-root-node treesit-primary-parser)
                 'has-error))
    (font-lock-ensure)
    (cl-labels ((face-at (needle &optional offset)
                  (goto-char (point-min))
                  (search-forward needle)
                  (get-text-property (+ (match-beginning 0) (or offset 0)) 'face)))
      (should (eq (face-at "/// Doc") 'font-lock-doc-face))
      (should (eq (face-at "pub fn add") 'font-lock-keyword-face))
      (should (eq (face-at "pub fn add" 7) 'font-lock-function-name-face))
      (should (eq (face-at "a: i32" 3) 'font-lock-type-face))
      (should (eq (face-at "fn f(x: simd)" 8) 'font-lock-builtin-face))
      (should (eq (face-at "$name") 'font-lock-variable-use-face))
      (should (eq (face-at "${self.x}") 'font-lock-escape-face))
      (should (eq (face-at "${self.x}" 7) 'font-lock-property-use-face))
      (should (eq (face-at "$$") 'font-lock-escape-face)))))

(ert-deftest blood-ts-mode-registers-auto-mode ()
  (should (eq (cdr (assoc "\\.blood\\'" auto-mode-alist))
              'blood-ts-mode)))

(provide 'blood-ts-mode-test)
;;; blood-ts-mode-test.el ends here
