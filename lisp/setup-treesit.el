;;; -*- lexical-binding: t; -*-

(declare-function treesit-available-p "treesit")
(declare-function treesit-install-language-grammar "treesit")
(declare-function treesit-language-available-p "treesit.c")

(defconst netrom-treesit-grammars '(cpp c python rust)
  "Tree-sitter grammars the config uses.")

(defconst netrom-treesit-mode-libraries '(c-ts-mode python rust-ts-mode)
  "Libraries whose loading adds the pinned recipes for
`netrom-treesit-grammars'. `python-ts-mode' is defined in `python', and
`c++-ts-mode' in `c-ts-mode'.")

(defun netrom/install-treesit-grammars (&optional rebuild)
  "Build the missing grammars in `netrom-treesit-grammars' from Emacs's
pinned recipes. With REBUILD, interactively a prefix argument, build all
of them."
  (interactive "P")
  (require 'treesit)
  (unless (treesit-available-p)
    (error "This Emacs is built without tree-sitter"))
  (mapc #'require netrom-treesit-mode-libraries)
  (dolist (language netrom-treesit-grammars)
    (if (and (not rebuild) (treesit-language-available-p language))
        (message "tree-sitter %s: installed" language)
      (message "tree-sitter %s: building" language)
      (treesit-install-language-grammar language)
      (unless (treesit-language-available-p language)
        (error "tree-sitter %s: build failed" language)))))
