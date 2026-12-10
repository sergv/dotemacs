;; vim-tests.el --- -*- lexical-binding: t; -*-

;; Copyright (C) Sergey Vinokurov
;;
;; Author: Sergey Vinokurov <serg.foo@gmail.com>
;; Created: Thursday,  6 August 2015
;; Description:

(eval-when-compile
  (require 'cl-lib))

(defvar vim--last-column)
(defvar vim--this-column)

(require 'dash)
(require 'set-up-platform)
(require 'vim)
(require 'vim-search)

(require 'ert)
(require 'tests-utils)

(defmacro vim-tests--enable-undo (&rest body)
  `(let ((buffer-undo-list nil))
     ,@body))

(defmacro vim-tests--test-fresh-buffer-contents-init (init action contents expected-value)
  (declare (indent 2))
  `(tests-utils--test-buffer-contents
    :action ,action
    :contents ,contents
    :expected-value ,expected-value
    :initialisation ,init
    ;; Don’t reuse buffer to start out in fresh environment each time and don’t
    ;; share things like last cmd events, etc.
    :buffer-id nil))

(defmacro vim-tests--default-test-buffer-contents-init (buffer-id init action contents expected-value)
  (declare (indent 3))
  `(tests-utils--test-buffer-contents
    :action ,action
    :contents ,contents
    :expected-value ,expected-value
    :initialisation ,init
    ;; Don’t reuse buffer to start out in fresh environment each time and don’t
    ;; share things like last cmd events, etc.
    :buffer-id ,buffer-id))

(defmacro vim-tests--test-fresh-buffer-contents-equivalent-inits-and-commands-all-known-inits (name-prefix actions contentss expected-value)
  (declare (indent 1))
  `(vim-tests--default-test-buffer-contents-equivalent-inits-and-commands
       ,name-prefix
       ,(-map #'car vim-tests--all-known-modes-and-init)
     ,actions
     ,contentss
     ,expected-value))

(defmacro vim-tests--default-test-buffer-contents-equivalent-inits-and-commands
    (name-prefix modes actions contentss expected-value)
  (declare (indent 2))
  (cl-assert (symbolp name-prefix))
  (cl-assert (listp contentss))
  (cl-assert (listp actions))
  (cl-assert (listp modes))
  (cl-assert (--all? (or (symbolp (car it)) (numberp (car it))) contentss))
  (cl-assert (--all? (or (symbolp (car it)) (numberp (car it))) actions))
  (cl-assert (--all? (symbolp it) modes))
  `(progn
     ,@(cl-loop
        for action in actions
        append
        (cl-loop
         for mode in modes
         append
         (cl-loop
          for contents in contentss
          collect
          `(ert-deftest ,(string->symbol (format "%s-%s-%s-%s"
                                                 name-prefix
                                                 mode
                                                 (car action)
                                                 (car contents)))
               ()
             (vim-tests--default-test-buffer-contents-init
                 ,(string->symbol (format "vim-tests-%s" mode))
                 (progn ,@(cdr (assq mode vim-tests--all-known-modes-and-init)))
                 (progn ,@(cdr action))
               ,(cadr contents)

               ,expected-value)))))))

(cl-defmacro vim-tests--test-fresh-buffer-contents-init-all
    (&key name modes action contents expected-value fresh-buffer)
  (declare (indent nil))
  `(tests-utils--test-buffer-contents-for-inits
    :name ,name
    :inits ,(--filter (memq (car it) modes) vim-tests--all-known-modes-and-init)
    :action (progn
              (setq vim--this-column nil
                    vim--last-column nil)
              ,action)
    :contents ,contents
    :expected-value ,expected-value
    ;; Don’t reuse buffer to start out in fresh environment each time and don’t
    ;; share things like last cmd events, etc.
    :buffer-id ,(if fresh-buffer nil (lambda (mode) (string->symbol (format "vim-tests-%s" mode))))))

;; Text mode has surprising bindings for <tab>. It doesn’t really matter
;; day to day but breaks tests significantly without much benefit testingwise.
(defmacro vim-tests--test-fresh-buffer-contents-init-standard-modes-except (skip-modes name action contents expected-value)
  (declare (indent 3))
  (cl-assert (listp skip-modes))
  (cl-assert (cl-every #'symbolp skip-modes))
  `(vim-tests--test-fresh-buffer-contents-init-all
    :name
    ,name
    :modes
    ,(--remove (memq it skip-modes) (-map #'car tests-utils--modes-and-init))
    :action
    ,action
    :contents
    ,contents
    :expected-value
    ,expected-value
    :fresh-buffer t))

(cl-defmacro vim-tests--test-fresh-buffer-contents-init-standard-modes-except* (&key skip-modes name action contents expected-value)
  (declare (indent 3))
  (cl-assert (listp skip-modes))
  (cl-assert (cl-every #'symbolp skip-modes))
  `(vim-tests--test-fresh-buffer-contents-init-all
    :name
    ,name
    :modes
    ,(--remove (memq it skip-modes) (-map #'car tests-utils--modes-and-init))
    :action
    ,action
    :contents
    ,contents
    :expected-value
    ,expected-value
    :fresh-buffer t))

(cl-defmacro vim-tests--test-fresh-buffer-contents-init-standard-modes-only*
    (&key modes
          name
          action
          contents
          expected-value)
  (declare (indent 0))
  (cl-assert (listp modes))
  (cl-assert (cl-every #'symbolp modes))
  `(vim-tests--test-fresh-buffer-contents-init-all
    :name
    ,name
    :modes
    ,(--filter (memq it modes) (-map #'car vim-tests--all-known-modes-and-init))
    :action
    ,action
    :contents
    ,contents
    :expected-value
    ,expected-value
    :fresh-buffer t))

;; best default
;; todo: migrate to this
(cl-defmacro vim-tests--default-test-buffer-contents*
    (&key modes
          name
          action
          contents
          expected-value
          fresh-buffer)
  (declare (indent nil))
  (cl-assert (listp modes))
  (cl-assert (cl-every #'symbolp modes))
  `(vim-tests--test-fresh-buffer-contents-init-all
    :name
    ,name
    :modes
    ,(if modes
         (--filter (memq it modes) (-map #'car vim-tests--all-known-modes-and-init))
       (-map #'car vim-tests--all-known-modes-and-init))
    :action
    ,action
    :contents
    ,contents
    :expected-value
    ,expected-value
    :fresh-buffer ,fresh-buffer))

(cl-defmacro vim-tests--default-test-buffer-contents-many-inputs*
    (&key modes action inputs expected-value modes fresh-buffer)
  "Define a set of tests that share final buffer state but
have different input states.

Entries should be a list of of elements of the form
(:name _ :contents _)"
  (declare (indent nil))
  `(progn
     ,@(cl-loop
        for entry in inputs
        collect
        (let ((name (plist-get entry :name))
              (contents (plist-get entry :contents)))
          (unless name
            (error "Entry missing :name entry: %s" entry))
          (unless contents
            (error "Entry missing :contents entry: %s" entry))
          `(vim-tests--default-test-buffer-contents*
            :name ,name
            :action ,action
            :contents ,contents
            :expected-value ,expected-value
            ,@(when modes `(:modes ,modes))
            :fresh-buffer ,fresh-buffer)))))

(cl-defmacro vim-tests--default-test-buffer-contents-many-inputs-and-actions*
    (&key modes inputs expected-value modes fresh-buffer)
  "Define a set of tests that share final buffer state but
have different input states.

Entries should be a list of of elements of the form
(:name _ :contents _)"
  (declare (indent nil))
  `(progn
     ,@(cl-loop
        for entry in inputs
        collect
        (let ((name (plist-get entry :name))
              (contents (plist-get entry :contents))
              (action (plist-get entry :action)))
          (unless name
            (error "Entry missing :name entry: %s" entry))
          (unless contents
            (error "Entry missing :contents entry: %s" entry))
          (unless contents
            (error "Entry missing :action entry: %s" entry))
          `(vim-tests--default-test-buffer-contents*
            :name ,name
            :action ,action
            :contents ,contents
            :expected-value ,expected-value
            ,@(when modes `(:modes ,modes))
            :fresh-buffer ,fresh-buffer)))))

(cl-defmacro vim-tests--folding-test-fresh-buffer-contents*
    (&key modes
          name
          action
          contents
          expected-value)
  (declare (indent 0))
  (cl-assert (listp modes))
  (cl-assert (cl-every #'symbolp modes))
  `(vim-tests--default-test-buffer-contents*
    :name ,name
    :modes ,modes
    :contents ,contents
    :expected-value ,expected-value
    :fresh-buffer t
    :action
    (progn
      ,action
      (save-excursion
        (let ((to-clean nil))
          (dolist (ov (overlays-in (point-min) (point-max)))
            (when (overlay-get ov 'invisible)
              (push (cons (overlay-start ov) (overlay-end ov)) to-clean)))
          (dolist (bounds (sort to-clean :key #'car :lessp #'< :reverse t))
            (let ((start (car bounds))
                  (end (cdr bounds)))
              (goto-char start)
              (delete-region start end)
              (insert "<INVISIBLE>"))))))))

(defmacro vim-tests--test-fresh-buffer-contents-init-standard-modes (name action contents expected-value)
  (declare (indent 2))
  `(vim-tests--test-fresh-buffer-contents-init-all
    :name
    ,name
    :modes
    ,(-map #'car tests-utils--modes-and-init)
    :action
    ,action
    :contents
    ,contents
    :expected-value
    ,expected-value
    :fresh-buffer t))

(cl-defmacro vim-tests--test-fresh-buffer-contents-init-standard-modes* (&key name action contents expected-value)
  (declare (indent 2))
  `(vim-tests--test-fresh-buffer-contents-init-all
    :name
    ,name
    :modes
    ,(-map #'car tests-utils--modes-and-init)
    :action
    ,action
    :contents
    ,contents
    :expected-value
    ,expected-value
    :fresh-buffer t))

(defmacro vim-tests--test-fresh-buffer-contents-init-standard-modes-equivalent-commands (names-and-actions contents expected-value)
  (declare (indent 1))
  `(progn
     ,@(cl-loop
        for entry in names-and-actions
        collect
        (let ((name (car entry))
              (action (cdr entry)))
          `(vim-tests--test-fresh-buffer-contents-init-all
            :name
            ,name
            :modes
            ,(-map #'car tests-utils--modes-and-init)
            :action
            ,(cons 'progn action)
            :contents
            ,contents
            :expected-value
            ,expected-value
            :fresh-buffer t)))))

(cl-defmacro vim-tests--test-fresh-buffer-contents-equivalent-commands* (&key modes names-and-actions contents expected-value)
  (declare (indent nil))
  `(progn
     ,@(cl-loop
        for entry in names-and-actions
        collect
        (let ((name (car entry))
              (action (cdr entry)))
          `(vim-tests--test-fresh-buffer-contents-init-standard-modes-only*
            :modes
            ,modes
            :name
            ,name
            :action
            ,(cons 'progn action)
            :contents
            ,contents
            :expected-value
            ,expected-value)))))

(cl-defmacro vim-tests--test-fresh-buffer-contents-init-standard-modes-pair-only
    (keep-modes name contents (name1 action1 expected1) (name2 action2 expected2))
  (declare (indent 3))
  (cl-assert (listp keep-modes))
  (cl-assert (cl-every #'symbolp keep-modes))
  (cl-assert (symbolp name1))
  (cl-assert (symbolp name2))
  `(progn
     (vim-tests--test-fresh-buffer-contents-init-all
      :name
      ,(string->symbol (format "%s-%s" name name1))
      :modes
      ,(--filter (memq it keep-modes) (-map #'car vim-tests--all-known-modes-and-init))
      :action
      ,action1
      :contents
      ,contents
      :expected-value
      ,expected1
      :fresh-buffer t)
     (vim-tests--test-fresh-buffer-contents-init-all
      :name
      ,(string->symbol (format "%s-%s" name name2))
      :modes
      ,(--filter (memq it keep-modes) (-map #'car vim-tests--all-known-modes-and-init))
      :action
      ,action2
      :contents
      ,contents
      :expected-value
      ,expected2
      :fresh-buffer t)))

(cl-defmacro vim-tests--test-region-result
    (&key name
          action
          contents)
  (cons
   'progn
   (cl-loop
    for entry in vim-tests--all-known-modes-and-init
    for mode = (car entry)
    for init = (cdr entry)
    collect
    `(ert-deftest ,(string->symbol (format "%s/%s" name mode)) ()
       (tests-utils--test-evaluate
        :action
        (save-excursion
          (let ((start nil)
                (end nil))
            (goto-char (point-min))
            (if (re-search-forward "_|_" nil t)
                (replace-match "")
              (error "No _|_ marker for point position within contents:\n%s" ,contents))
            (when (save-excursion
                    (goto-char (point-min))
                    (re-search-forward "_|_" nil t))
              (error "More than one occurrence of _|_ in source"))
            (setf start (point))
            (goto-char (point-min))
            (if (re-search-forward "_||_" nil t)
                (replace-match "")
              (error "No _||_ marker for point position within contents:\n%s" ,contents))
            (when (save-excursion
                    (goto-char (point-min))
                    (re-search-forward "_||_" nil t))
              (error "More than one occurrence of _||_ in source"))
            (setf end (point))
            ,action
            ;; (insert "_|_")
            ))
        :contents ,contents
        :initialisation (progn ,@init)
        :suppress-cursor t
        :buffer-id nil
        ;; ,(string->symbol (format "haskell-indentation-tests-%s" mode))
        )))))

(ert-deftest vim-tests/test-vim--parse-substitute-pattern-repl-flags ()
  (should (equal (vim--parse-substitute-pattern-repl-flags "/foo/bar")
                 '("foo" "bar" nil)))
  (should (equal (vim--parse-substitute-pattern-repl-flags ",foo,bar")
                 '("foo" "bar" nil)))
  (should (equal (vim--parse-substitute-pattern-repl-flags ",foo,bar,")
                 '("foo" "bar" nil)))
  (should (equal (vim--parse-substitute-pattern-repl-flags "/hello/world/gI")
                 '("hello" "world" "gI")))
  (should (equal (vim--parse-substitute-pattern-repl-flags "/\"/\"/")
                 '("\"" "\"" nil)))
  (should (equal (vim--parse-substitute-pattern-repl-flags "         /    a  ")
                 '("    a  " nil nil)))
  (should (equal (vim--parse-substitute-pattern-repl-flags "/xyz")
                 '("xyz" nil nil)))
  (should (equal (vim--parse-substitute-pattern-repl-flags ";xyz")
                 '("xyz" nil nil)))
  (should (equal (vim--parse-substitute-pattern-repl-flags "/x/y/gic   uuuu")
                 '("x" "y" "gic")))
  (should (equal (vim--parse-substitute-pattern-repl-flags "/abc/\\/\\/\\/\\//g")
                 '("abc" "\\/\\/\\/\\/" "g")))
  (should (equal (vim--parse-substitute-pattern-repl-flags "/^\\(.*\\)$/\\\"\\1\\\"\\n/g")
                 '("^\\(.*\\)$" "\\\"\\1\\\"\\n" "g")))
  (should (equal (vim--parse-substitute-pattern-repl-flags ",hello ,/world ! world;/,g")
                 '("hello " "/world ! world;/" "g")))
  (should (equal (vim--parse-substitute-pattern-repl-flags "/")
                 '("" nil nil)))
  (should (equal (vim--parse-substitute-pattern-repl-flags "/[A-Z]/foo/g")
                 '("[A-Z]" "foo" "g")))
  (should (equal (vim--parse-substitute-pattern-repl-flags "/hello/world\\/g")
                 '("hello" "world\\/g" nil)))
  ;; (should (equal (vim--parse-substitute-pattern-repl-flags "(rx (or \"a\" \"bb\"))world\\/g")
  ;;                '("\\(?:a\\|bb\\)" "world\\/g" nil)))
  )

(ert-deftest vim-tests/test-vim--parse-align-pattern-flags ()
  (should (equal (vim--parse-align-pattern-flags "/foo")
                 (list "foo" nil)))
  (should (equal (vim--parse-align-pattern-flags "/foo/")
                 (list "foo" nil)))
  (should (equal (vim--parse-align-pattern-flags "/foo/xy")
                 (list "foo" nil)))
  (should (equal (vim--parse-align-pattern-flags "/fo\\no/xy")
                 (list "fo\no" nil)))
  (should (equal (vim--parse-align-pattern-flags "/fo\\/no/xy")
                 (list "fo\\/no" nil)))
  (should (equal (vim--parse-align-pattern-flags "/foo/n")
                 (list "foo" '(?n))))
  (should (equal (vim--parse-align-pattern-flags "/fo\\no/n")
                 (list "fo\no" '(?n))))
  (should (equal (vim--parse-align-pattern-flags "/fo\\/no/nn")
                 (list "fo\\/no" '(?n ?n)))))

(ert-deftest vim-tests/vim:regex-without-case ()
  (should (equal (vim--regex-without-case "foobar")
                 "foobar"))
  (should (equal (vim--regex-without-case "foo\\bar")
                 "foo\\bar"))
  (should (equal (vim--regex-without-case "foo\\.bar")
                 "foo\\.bar"))
  (should (equal (vim--regex-without-case "foobar\\")
                 "foobar\\"))
  (should (equal (vim--regex-without-case "foobar\\x")
                 "foobar\\x"))
  (should (equal (vim--regex-without-case "foobar\\c")
                 "foobar"))
  (should (equal (vim--regex-without-case "\\Cfoobar\\c")
                 "foobar")))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/dd-1
    (execute-kbd-macro (kbd ", ,"))
  (tests-utils--multiline
   ""
   ""
   "(foo"
   "   (bar (baz "
   "         _|_  quux  )))"
   "")
  (tests-utils--multiline
   ""
   ""
   "\(foo"
   "   \(bar \(baz "
   "_|_"))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-except
    (text-mode haskell-mode haskell-ts-mode haskell-hsc-mode)
    vim-tests/repeat-vim:splice-sexp-killing-backward-1
    (execute-kbd-macro (kbd "j \( d"))
  (tests-utils--multiline
   ""
   ""
   "(foo"
   "   (bar (baz "
   "         _|_  quux  )))"
   "")
  (tests-utils--multiline
   ""
   ""
   "(foo"
   "   (bar _|_quux  ))"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-except
    (text-mode haskell-mode haskell-ts-mode haskell-hsc-mode)
    vim-tests/repeat-vim:splice-sexp-killing-backward-2
    (execute-kbd-macro (kbd "j \( d ."))
  (tests-utils--multiline
   ""
   ""
   "(foo"
   "   (bar (baz "
   "         _|_  quux  )))"
   "")
  (tests-utils--multiline
   ""
   ""
   "(foo"
   "   _|_quux  )"
   ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/repeat-vim:splice-sexp-killing-backward-2
 :action
 (execute-kbd-macro (kbd "j \( d"))
 :contents
 (tests-utils--multiline
  ""
  ""
  "(foo"
  "   (bar (baz "
  "         _|_  quux  )))"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  ""
  "(foo"
  "   (bar _|_quux  ))"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/repeat-vim:splice-sexp-killing-backward-3
 :action
 (execute-kbd-macro (kbd "j \( d ."))
 :contents
 (tests-utils--multiline
  ""
  ""
  "(foo"
  "   (bar (baz "
  "         _|_  quux  )))"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  ""
  "(foo"
  "   _|_quux  )"
  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/repeat-vim:splice-sexp-killing-backward-4
    (execute-kbd-macro (kbd "j \( d 2 ."))
  (tests-utils--multiline
   ""
   ""
   "(foo"
   "   (bar (baz "
   "         _|_  quux  )))"
   "")
  (tests-utils--multiline
   ""
   ""
   "_|_quux  "
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/block-insert-1
    (execute-kbd-macro (kbd "d d C-v h h h I 1 2 3 <escape>"))
  (tests-utils--multiline
   "fo_|_o"
   "bar"
   "baz"
   "quux"
   "fizz"
   "frobnicate")
  (tests-utils--multiline
   "12_|_3foo"
   "123bar"
   "123baz"
   "123quux"
   "fizz"
   "frobnicate"))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/block-insert-1a
    (execute-kbd-macro (kbd "d d C-v h h h n I 1 2 3 <escape>"))
  (tests-utils--multiline
   "fo_|_o"
   "bar"
   "baz"
   "quux"
   "fizz"
   "frobnicate")
  (tests-utils--multiline
   "12_|_3foo"
   "123bar"
   "123baz"
   "123quux"
   "fizz"
   "frobnicate"))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/block-insert-1aa
    (execute-kbd-macro (kbd "d d C-v h h h n n I 1 2 3 <escape>"))
  (tests-utils--multiline
   "fo_|_o"
   "bar"
   "baz"
   "quux"
   "fizz"
   "frobnicate")
  (tests-utils--multiline
   "12_|_3foo"
   "123bar"
   "123baz"
   "123quux"
   "fizz"
   "frobnicate"))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/block-insert-1aaa
    (execute-kbd-macro (kbd "d d C-v h h h n n n I 1 2 3 <escape>"))
  (tests-utils--multiline
   "fo_|_o"
   "bar"
   "baz"
   "quux"
   "fizz"
   "frobnicate")
  (tests-utils--multiline
   "12_|_3foo"
   "123bar"
   "123baz"
   "123quux"
   "fizz"
   "frobnicate"))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/block-insert-1aaaa
    (execute-kbd-macro (kbd "d d C-v h h h n n n n I 1 2 3 <escape>"))
  (tests-utils--multiline
   "fo_|_o"
   "bar"
   "baz"
   "quux"
   "fizz"
   "frobnicate")
  (tests-utils--multiline
   "12_|_3foo"
   "123bar"
   "123baz"
   "123quux"
   "fizz"
   "frobnicate"))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/block-insert-1aaaaa
    (execute-kbd-macro (kbd "d d C-v h h h n n n n n I 1 2 3 <escape>"))
  (tests-utils--multiline
   "fo_|_o"
   "bar"
   "baz"
   "quux"
   "fizz"
   "frobnicate")
  (tests-utils--multiline
   "12_|_3foo"
   "123bar"
   "123baz"
   "123quux"
   "fizz"
   "frobnicate"))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/block-insert-1b
    (execute-kbd-macro (kbd "C-v h h h d d I 1 2 3 <escape>"))
  (tests-utils--multiline
   "fo_|_o"
   "bar"
   "baz"
   "quux"
   "fizz"
   "frobnicate")
  (tests-utils--multiline
   "12_|_3foo"
   "123bar"
   "123baz"
   "123quux"
   "fizz"
   "frobnicate"))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/block-insert-1bb
    (execute-kbd-macro (kbd "C-v h h h d d d I 1 2 3 <escape>"))
  (tests-utils--multiline
   "fo_|_o"
   "bar"
   "baz"
   "quux"
   "fizz"
   "frobnicate")
  (tests-utils--multiline
   "12_|_3foo"
   "123bar"
   "123baz"
   "123quux"
   "fizz"
   "frobnicate"))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/block-insert-1ba
    (execute-kbd-macro (kbd "C-v t t t I 1 2 3 <escape>"))
  (tests-utils--multiline
   "foo"
   "bar"
   "baz"
   "_|_quux"
   "fizz"
   "frobnicate")
  (tests-utils--multiline
   "12_|_3foo"
   "123bar"
   "123baz"
   "123quux"
   "fizz"
   "frobnicate"))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/block-insert-1bba
    (execute-kbd-macro (kbd "C-v t t t $ I 1 2 3 <escape>"))
  (tests-utils--multiline
   "foo"
   "bar"
   "baz"
   "_|_quux"
   "fizz"
   "frobnicate")
  (tests-utils--multiline
   "12_|_3foo"
   "123bar"
   "123baz"
   "123quux"
   "fizz"
   "frobnicate"))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/block-insert-1bbb
    (execute-kbd-macro (kbd "C-v t t t $ n I 1 2 3 <escape>"))
  (tests-utils--multiline
   "foo"
   "bar"
   "baz"
   "_|_quux"
   "fizz"
   "frobnicate")
  (tests-utils--multiline
   "12_|_3foo"
   "123bar"
   "123baz"
   "123quux"
   "fizz"
   "frobnicate"))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/block-insert-1c
    (execute-kbd-macro (kbd "$ C-v t t t 0 I 1 2 3 <escape>"))
  (tests-utils--multiline
   "foo"
   "bar"
   "baz"
   "_|_quux"
   "fizz"
   "frobnicate")
  (tests-utils--multiline
   "12_|_3foo"
   "123bar"
   "123baz"
   "123quux"
   "fizz"
   "frobnicate"))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/block-insert-1cc
    (execute-kbd-macro (kbd "$ C-v t t t 0 d I 1 2 3 <escape>"))
  (tests-utils--multiline
   "foo"
   "bar"
   "baz"
   "_|_quux"
   "fizz"
   "frobnicate")
  (tests-utils--multiline
   "12_|_3foo"
   "123bar"
   "123baz"
   "123quux"
   "fizz"
   "frobnicate"))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/block-insert-1ca
    (execute-kbd-macro (kbd "$ C-v 3 t ^ I 1 2 3 <escape>"))
  (tests-utils--multiline
   "foo"
   "bar"
   "baz"
   "_|_quux"
   "fizz"
   "frobnicate")
  (tests-utils--multiline
   "12_|_3foo"
   "123bar"
   "123baz"
   "123quux"
   "fizz"
   "frobnicate"))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/block-insert-1cb
    (execute-kbd-macro (kbd "$ C-v 3 t ^ d I 1 2 3 <escape>"))
  (tests-utils--multiline
   "foo"
   "bar"
   "baz"
   "_|_quux"
   "fizz"
   "frobnicate")
  (tests-utils--multiline
   "12_|_3foo"
   "123bar"
   "123baz"
   "123quux"
   "fizz"
   "frobnicate"))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/block-insert-1d
    (execute-kbd-macro (kbd "C-v t t t 0 I 1 2 3 <escape>"))
  (tests-utils--multiline
   "foo"
   "bar"
   "baz"
   "quu_|_x"
   "fizz"
   "frobnicate")
  (tests-utils--multiline
   "12_|_3foo"
   "123bar"
   "123baz"
   "123quux"
   "fizz"
   "frobnicate"))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/block-insert-1dd
    (execute-kbd-macro (kbd "C-v t t t 0 d I 1 2 3 <escape>"))
  (tests-utils--multiline
   "foo"
   "bar"
   "baz"
   "quu_|_x"
   "fizz"
   "frobnicate")
  (tests-utils--multiline
   "12_|_3foo"
   "123bar"
   "123baz"
   "123quux"
   "fizz"
   "frobnicate"))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/block-insert-1da
    (execute-kbd-macro (kbd "C-v 3 t ^ I 1 2 3 <escape>"))
  (tests-utils--multiline
   "foo"
   "bar"
   "baz"
   "quu_|_x"
   "fizz"
   "frobnicate")
  (tests-utils--multiline
   "12_|_3foo"
   "123bar"
   "123baz"
   "123quux"
   "fizz"
   "frobnicate"))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/block-insert-1dda
    (execute-kbd-macro (kbd "C-v 3 t ^ d I 1 2 3 <escape>"))
  (tests-utils--multiline
   "foo"
   "bar"
   "baz"
   "quu_|_x"
   "fizz"
   "frobnicate")
  (tests-utils--multiline
   "12_|_3foo"
   "123bar"
   "123baz"
   "123quux"
   "fizz"
   "frobnicate"))


(vim-tests--test-fresh-buffer-contents-init-all
 :name
 vim-tests/block-insert-2
 :modes
 (emacs-lisp-mode text-mode)
 :action
 (execute-kbd-macro (kbd "d d C-v h h h I f o o - b a r C-w b a z <escape>"))
 :contents
 (tests-utils--multiline
  "fo_|_o"
  "bar"
  "baz"
  "quux"
  "fizz"
  "frobnicate")
 :expected-value
 (tests-utils--multiline
  "foo-ba_|_zfoo"
  "foo-bazbar"
  "foo-bazbaz"
  "foo-bazquux"
  "fizz"
  "frobnicate")
 :fresh-buffer t)

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/block-insert-undo-1
    (vim-tests--enable-undo
     (execute-kbd-macro (kbd "d d C-v h h h I 1 2 3 <escape> k")))
  (tests-utils--multiline
   ""
   "fo_|_o"
   "bar"
   "baz"
   "quux"
   "fizz"
   "frobnicate")
  (tests-utils--multiline
   ""
   "_|_foo"
   "bar"
   "baz"
   "quux"
   "fizz"
   "frobnicate"))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/block-insert-undo-2
    (vim-tests--enable-undo
     (execute-kbd-macro (kbd "d d C-v h h h I f o o - b a r C-w b a z <escape> k")))
  (tests-utils--multiline
   ""
   "fo_|_o"
   "bar"
   "baz"
   "quux"
   "fizz"
   "frobnicate")
  (tests-utils--multiline
   ""
   "_|_foo"
   "bar"
   "baz"
   "quux"
   "fizz"
   "frobnicate"))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/block-insert-undo-redo-1
    ;; Enable undo tracking.
    (vim-tests--enable-undo
     (execute-kbd-macro (kbd "d d C-v h h h I 1 2 3 <escape> k K")))
  (tests-utils--multiline
   ""
   "fo_|_o"
   "bar"
   "baz"
   "quux"
   "fizz"
   "frobnicate")
  (tests-utils--multiline
   ""
   "123foo"
   "_|_123bar"
   "123baz"
   "123quux"
   "fizz"
   "frobnicate"))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/block-insert-undo-redo-2
    ;; Enable undo tracking.
    (vim-tests--enable-undo
     (execute-kbd-macro (kbd "d d C-v h h h I 3 1 2 <escape> k K")))
  (tests-utils--multiline
   ""
   "fo_|_o"
   "bar"
   "baz"
   "quux"
   "fizz"
   "frobnicate")
  (tests-utils--multiline
   ""
   "312foo"
   "_|_312bar"
   "312baz"
   "312quux"
   "fizz"
   "frobnicate"))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-except
    (rust-ts-mode haskell-ts-mode haskell-hsc-mode)
    vim-tests/block-insert-newline-1
    (execute-kbd-macro (kbd "d d C-v h h h I 1 2 3 <return> <escape>"))
  (tests-utils--multiline
   ""
   "fo_|_o"
   "bar"
   "baz"
   "quux"
   "fizz"
   "frobnicate")
  (tests-utils--multiline
   ""
   "123"
   "_|_foo"
   "123"
   "bar"
   "123"
   "baz"
   "123"
   "quux"
   "fizz"
   "frobnicate"))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/block-change-1
    (execute-kbd-macro (kbd "d d C-v h h h n c 1 2 3 <escape>"))
  (tests-utils--multiline
   "fo_|_o"
   "bar"
   "baz"
   "quux"
   "fizz"
   "frobnicate")
  (tests-utils--multiline
   "12_|_3o"
   "123r"
   "123z"
   "123ux"
   "fizz"
   "frobnicate"))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/block-change-char-1
    (execute-kbd-macro (kbd "d d C-v h h h n l 1 2 3 <escape>"))
  (tests-utils--multiline
   "fo_|_o"
   "bar"
   "baz"
   "quux"
   "fizz"
   "frobnicate")
  (tests-utils--multiline
   "12_|_3o"
   "123r"
   "123z"
   "123ux"
   "fizz"
   "frobnicate"))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/block-change-2
    (execute-kbd-macro (kbd "C-v b h h h c f o o . <escape>"))
  (tests-utils--multiline
   "        devShell = project (with haskellPackages; [ # [4]"
   "          haskellPackages_|_.cabal-fmt"
   "          haskellPackages.cabal-install"
   "          haskellPackages.haskell-language-server"
   "          haskellPackages.hlint"
   "        ]);")
  (tests-utils--multiline
   "        devShell = project (with haskellPackages; [ # [4]"
   "          foo_|_.cabal-fmt"
   "          foo.cabal-install"
   "          foo.haskell-language-server"
   "          foo.hlint"
   "        ]);"))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/block-change-3
    (execute-kbd-macro (kbd "C-v F . n h c f o o <escape>"))
  (tests-utils--multiline
   "        devShell = project (with haskellPackages; [ # [4]"
   "          haskellPackages.cabal-fmt"
   "          haskellPackages.cabal-install"
   "          haskellPackages.haskell-language-serve_|_r"
   "          haskellPackages.hlint"
   "        ]);")
  (tests-utils--multiline
   "        devShell = project (with haskellPackages; [ # [4]"
   "          haskellPackages.cabal-fmt"
   "          haskellPackages.cabal-install"
   "          haskellPackages.fo_|_o"
   "          haskellPackages.foo"
   "        ]);"))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-except
    (rust-ts-mode)
    vim-tests/linewise-append-newline-1
    (execute-kbd-macro (kbd "d d V h h h A 1 2 3 <return> <escape>"))
  (tests-utils--multiline
   ""
   "fo_|_o"
   "bar"
   "baz"
   "quux"
   "fizz"
   "frobnicate")
  (tests-utils--multiline
   ""
   "foo123"
   "_|_"
   "bar123"
   ""
   "baz123"
   ""
   "quux123"
   ""
   "fizz"
   "frobnicate"))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-except
    (rust-ts-mode)
    vim-tests/block-append-newline-1
    (execute-kbd-macro (kbd "d d C-v h h h A 1 2 3 <return> <escape>"))
  (tests-utils--multiline
   ""
   "fo_|_o"
   "bar"
   "baz"
   "quux"
   "fizz"
   "frobnicate")
  (tests-utils--multiline
   ""
   "f123"
   "_|_oo"
   "b123"
   "ar"
   "b123"
   "az"
   "q123"
   "uux"
   "fizz"
   "frobnicate"))

(ert-deftest vim-tests/comment-linewise-region-1/emacs-lisp-mode ()
  (vim-tests--test-fresh-buffer-contents-init
      (emacs-lisp-mode)
      (execute-kbd-macro (kbd "V h j c c"))
    (tests-utils--multiline
     ""
     "(foo"
     " b_|_ar"
     " baz"
     " quux)"
     "")
    (tests-utils--multiline
     ""
     "(foo"
     " ;; bar"
     " ;; b_|_az"
     " quux)"
     "")))

(ert-deftest vim-tests/comment-linewise-region-1/rust-ts-mode ()
  (vim-tests--test-fresh-buffer-contents-init
      (rust-ts-mode)
      (execute-kbd-macro (kbd "V h j c c"))
    (tests-utils--multiline
     ""
     "(foo"
     " b_|_ar"
     " baz"
     " quux)"
     "")
    (tests-utils--multiline
     ""
     "(foo"
     " // bar"
     " // b_|_az"
     " quux)"
     "")))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/comment-linewise-region-1-haskell
 :action
 (execute-kbd-macro (kbd "V h j c c"))
 :contents
 (tests-utils--multiline
  ""
  "(foo"
  " b_|_ar"
  " baz"
  " quux)"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "(foo"
  " -- bar"
  " -- b_|_az"
  " quux)"
  ""))

(ert-deftest vim-tests/comment-linewise-region-1/c-mode ()
  (vim-tests--test-fresh-buffer-contents-init
      (c-mode)
      (execute-kbd-macro (kbd "V h j c c"))
    (tests-utils--multiline
     ""
     "(foo"
     " b_|_ar"
     " baz"
     " quux)"
     "")
    (tests-utils--multiline
     ""
     "(foo"
     " // bar"
     " // b_|_az"
     " quux)"
     "")))

(ert-deftest vim-tests/comment-linewise-region-2/c-mode ()
  (vim-tests--test-fresh-buffer-contents-init
      (c-mode)
      (execute-kbd-macro (kbd "V h j c c"))
    (tests-utils--multiline
     ""
     "(foo"
     " b_|_ar"
     "   baz"
     " quux)"
     "")
    (tests-utils--multiline
     ""
     "(foo"
     " // bar"
     " //  _|_ baz"
     " quux)"
     "")))

(ert-deftest vim-tests/comment-linewise-region-2a/c-mode ()
  (vim-tests--test-fresh-buffer-contents-init
      (c-mode)
      (execute-kbd-macro (kbd "V h h j c c"))
    (tests-utils--multiline
     ""
     "(foo"
     " b_|_ar"
     ""
     "   baz"
     " quux)"
     "")
    (tests-utils--multiline
     ""
     "(foo"
     " // bar"
     " // "
     " //  _|_ baz"
     " quux)"
     "")))

(ert-deftest vim-tests/comment-linewise-region-3/c-mode ()
  (vim-tests--test-fresh-buffer-contents-init
      (c-mode)
      (execute-kbd-macro (kbd "V h j c c"))
    (tests-utils--multiline
     ""
     "(foo"
     "\tb_|_ar"
     "\t\tbaz"
     "\tquux)"
     "")
    (tests-utils--multiline
     ""
     "(foo"
     "\t// bar"
     "\t// \t_|_baz"
     "\tquux)"
     "")))

(ert-deftest vim-tests/comment-linewise-region-4/sh-mode ()
  (vim-tests--test-fresh-buffer-contents-init
      (sh-mode)
      (execute-kbd-macro (kbd "V h h h h h h j c c"))
    (tests-utils--multiline
     ""
     "    _|_# --skip-depends \\"
     "#--freeze1"
     "if [[ \"$#\" = 0 ]]; then"
     "    do_build \"$builddir_to_use/stage1/bin/\"{ghc,ghc-pkg}"
     "    # do_build \"$builddir_to_use/stage2/bin/\"{ghc,ghc-pkg}"
     "else"
     "fi"
     "")
    (tests-utils--multiline
     ""
     "#     # --skip-depends \\"
     "# #--freeze1"
     "# if [[ \"$#\" = 0 ]]; then"
     "#     do_build \"$builddir_to_use/stage1/bin/\"{ghc,ghc-pkg}"
     "#     # do_build \"$builddir_to_use/stage2/bin/\"{ghc,ghc-pkg}"
     "# else"
     "# fi_|_"
     "")))

(ert-deftest vim-tests/comment-linewise-region-5/sh-mode ()
  (vim-tests--test-fresh-buffer-contents-init
      (sh-mode)
      (execute-kbd-macro (kbd "V h h h h h h h j c c"))
    (tests-utils--multiline
     ""
     "    _|_# --skip-depends \\"
     "#--freeze1"
     "if [[ \"$#\" = 0 ]]; then"
     ""
     "    do_build \"$builddir_to_use/stage1/bin/\"{ghc,ghc-pkg}"
     "    # do_build \"$builddir_to_use/stage2/bin/\"{ghc,ghc-pkg}"
     "else"
     "fi"
     "")
    (tests-utils--multiline
     ""
     "#     # --skip-depends \\"
     "# #--freeze1"
     "# if [[ \"$#\" = 0 ]]; then"
     "# "
     "#     do_build \"$builddir_to_use/stage1/bin/\"{ghc,ghc-pkg}"
     "#     # do_build \"$builddir_to_use/stage2/bin/\"{ghc,ghc-pkg}"
     "# else"
     "# fi_|_"
     "")))

(ert-deftest vim-tests/comment-sexp-1/emacs-lisp-mode ()
  (vim-tests--test-fresh-buffer-contents-init
   (emacs-lisp-mode)
   (execute-kbd-macro (kbd "j c c"))
   (tests-utils--multiline
    ""
    "_|_(foo bar)"
    "(quux)"
    "")
   (tests-utils--multiline
    ""
    "_|_;; (foo bar)"
    "(quux)"
    "")))

(ert-deftest vim-tests/comment-sexp-2/emacs-lisp-mode ()
  (vim-tests--test-fresh-buffer-contents-init
   (emacs-lisp-mode)
   (execute-kbd-macro (kbd "j c c h ."))
   (tests-utils--multiline
    ""
    "_|_(foo bar)"
    "(quux)"
    "")
   (tests-utils--multiline
    ""
    ";; (foo bar)"
    "_|_;; (quux)"
    "")))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/copy-paste-linewise-region-after-1
    (execute-kbd-macro (kbd "V h y p"))
  (tests-utils--multiline
   ""
   "(foo"
   " b_|_ar"
   " baz"
   " quux)"
   "")
  (tests-utils--multiline
   ""
   "(foo"
   " bar"
   " _|_bar"
   " baz"
   " baz"
   " quux)"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/copy-paste-linewise-region-before-1
    (execute-kbd-macro (kbd "V h y P"))
  (tests-utils--multiline
   ""
   "(foo"
   " b_|_ar"
   " baz"
   " quux)"
   "")
  (tests-utils--multiline
   ""
   "(foo"
   " _|_bar"
   " baz"
   " bar"
   " baz"
   " quux)"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/paste-before-1
    (execute-kbd-macro (kbd "y s P"))
  (tests-utils--multiline
   ""
   "foo _|_bar baz"
   "")
  (tests-utils--multiline
   ""
   "foo _|_barbar baz"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/paste-after-1
    (execute-kbd-macro (kbd "y s p"))
  (tests-utils--multiline
   ""
   "foo _|_bar baz"
   "")
  (tests-utils--multiline
   ""
   "foo bba_|_rar baz"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/paste-before-visual-block-region-1
    (execute-kbd-macro (kbd "y w C-v h P"))
  (tests-utils--multiline
   ""
   "_|_abc"
   "def"
   "")
  (tests-utils--multiline
   ""
   "_|_abcabc"
   "abcdef"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/paste-before-visual-block-region-2
    (execute-kbd-macro (kbd "y s C-v h P"))
  (tests-utils--multiline
   ""
   "(foo"
   " b_|_ar"
   " baz"
   " quux)"
   "")
  (tests-utils--multiline
   ""
   "(foo"
   " b_|_barar"
   " bbaraz"
   " quux)"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/paste-before-visual-block-region-3
    (execute-kbd-macro (kbd "y s C-v h h h P"))
  (tests-utils--multiline
   ""
   "(foo"
   " a_|_bc"
   " def"
   " ghi"
   " jkl"
   " quux)"
   "")
  (tests-utils--multiline
   ""
   "(foo"
   " a_|_abcbc"
   " dabcef"
   " gabchi"
   " jabckl"
   " quux)"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/paste-before-visual-block-region-4
    (execute-kbd-macro (kbd "C-v b h y <escape> 0 P"))
  (tests-utils--multiline
   ""
   "  , setFunctionFinalizer = mkFunc env (#peek emacs_env, set_function_finalizer) dynSetFunctionFinalize_|_r"
   "  , processInput         = mkFunc env (#peek emacs_env, process_input)          dynProcessInput"
   "")
  (tests-utils--multiline
   ""
   "_|_dynSetFunctionFinalizer  , setFunctionFinalizer = mkFunc env (#peek emacs_env, set_function_finalizer) dynSetFunctionFinalizer"
   "dynProcessInput          , processInput         = mkFunc env (#peek emacs_env, process_input)          dynProcessInput"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes*
 :name
 vim-tests/paste-before-visual-block-region-5a
 :action
 (vim-tests--enable-undo
  (execute-kbd-macro (kbd "Y h C-v h h h h h h P <escape>")))
 :contents
 (tests-utils--multiline
  ""
  "_|_abcabcabcabcabcabcabcabcabcabcabc"
  "defdefdefdef1"
  "defdefdefdef2"
  "defdefdefdef3"
  "defdefdefdef4"
  "defdefdefdef5"
  "defdefdefdef6"
  "xyz"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "abcabcabcabcabcabcabcabcabcabcabc"
  "_|_abcabcabcabcabcabcabcabcabcabcabcdefdefdefdef1"
  "abcabcabcabcabcabcabcabcabcabcabcdefdefdefdef2"
  "abcabcabcabcabcabcabcabcabcabcabcdefdefdefdef3"
  "abcabcabcabcabcabcabcabcabcabcabcdefdefdefdef4"
  "abcabcabcabcabcabcabcabcabcabcabcdefdefdefdef5"
  "abcabcabcabcabcabcabcabcabcabcabcdefdefdefdef6"
  "abcabcabcabcabcabcabcabcabcabcabcxyz"
  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes*
 :name
 vim-tests/paste-before-visual-block-region-5b
 :action
 (vim-tests--enable-undo
  (execute-kbd-macro (kbd "Y h C-v h h h h h h P <escape>")))
 :contents
 (tests-utils--multiline
  ""
  "_|_abcabcabcabcabcabcabcabcabcabcabc"
  "def1"
  "def2"
  "def3"
  "def4"
  "def5"
  "def6"
  "xyz"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "abcabcabcabcabcabcabcabcabcabcabc"
  "_|_abcabcabcabcabcabcabcabcabcabcabcdef1"
  "abcabcabcabcabcabcabcabcabcabcabcdef2"
  "abcabcabcabcabcabcabcabcabcabcabcdef3"
  "abcabcabcabcabcabcabcabcabcabcabcdef4"
  "abcabcabcabcabcabcabcabcabcabcabcdef5"
  "abcabcabcabcabcabcabcabcabcabcabcdef6"
  "abcabcabcabcabcabcabcabcabcabcabcxyz"
  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/paste-before-visual-block-region-undo-1
    ;; Enable undo tracking.
    (vim-tests--enable-undo
     (execute-kbd-macro (kbd "y s C-v h P k")))
  (tests-utils--multiline
   ""
   "(foo"
   " b_|_ar"
   " baz"
   " quux)"
   "")
  (tests-utils--multiline
   ""
   "(foo"
   " b_|_ar"
   " baz"
   " quux)"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/paste-before-visual-block-region-undo-2
    ;; Enable undo tracking.
    (vim-tests--enable-undo
     (execute-kbd-macro (kbd "y s C-v h h h P k")))
  (tests-utils--multiline
   ""
   "(foo"
   " a_|_bc"
   " def"
   " ghi"
   " jkl"
   " quux)"
   "")
  (tests-utils--multiline
   ""
   "(foo"
   " a_|_bc"
   " def"
   " ghi"
   " jkl"
   " quux)"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/paste-before-insert-mode-visual-block-region-1
    (execute-kbd-macro (kbd "y s C-v h h h I C-p <escape>"))
  (tests-utils--multiline
   ""
   "(foo"
   " a_|_bc"
   " def"
   " ghi"
   " jkl"
   " quux)"
   "")
  (tests-utils--multiline
   ""
   "(foo"
   " aab_|_cbc"
   " dabcef"
   " gabchi"
   " jabckl"
   " quux)"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/paste-before-insert-mode-visual-block-region-preserves-correct-command-for-repeat-1
    (execute-kbd-macro (kbd "y s C-v h h h I C-p <escape> h ."))
  (tests-utils--multiline
   ""
   "(foo"
   " a_|_bc"
   " def"
   " ghi"
   " jkl"
   " quux)"
   "")
  (tests-utils--multiline
   ""
   "(foo"
   " aabcbc"
   " dababc_|_cef"
   " gabchi"
   " jabckl"
   " quux)"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/paste-after-visual-block-region-1
    (execute-kbd-macro (kbd "y w C-v h p"))
  (tests-utils--multiline
   ""
   "_|_abc"
   "def"
   "")
  (tests-utils--multiline
   ""
   "aab_|_cbc"
   "dabcef"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/paste-after-visual-block-region-2
    (execute-kbd-macro (kbd "y s C-v h p"))
  (tests-utils--multiline
   ""
   "(foo"
   " b_|_ar"
   " baz"
   " quux)"
   "")
  (tests-utils--multiline
   ""
   "(foo"
   " baba_|_rr"
   " babarz"
   " quux)"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/paste-after-visual-block-region-3
    (execute-kbd-macro (kbd "y s C-v h h h p"))
  (tests-utils--multiline
   ""
   "(foo"
   " a_|_bc"
   " def"
   " ghi"
   " jkl"
   " quux)"
   "")
  (tests-utils--multiline
   ""
   "(foo"
   " abab_|_cc"
   " deabcf"
   " ghabci"
   " jkabcl"
   " quux)"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/paste-after-visual-block-region-4
    (execute-kbd-macro (kbd "y s C-v h h h n p"))
  (tests-utils--multiline
   ""
   "(foo"
   " a_|_bc"
   " def"
   " ghi"
   " jkl"
   " quux)"
   "")
  (tests-utils--multiline
   ""
   "(foo"
   " abcab_|_c"
   " defabc"
   " ghiabc"
   " jklabc"
   " quux)"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes*
 :name
 vim-tests/paste-after-visual-block-region-5a
 :action
 (vim-tests--enable-undo
  (execute-kbd-macro (kbd "Y h C-v h h h h h h SPC SPC $ p <escape>")))
 :contents
 (tests-utils--multiline
  ""
  "_|_abcabcabcabcabcabcabcabcabcabcabc"
  "defdefdefdef1"
  "defdefdefdef2"
  "defdefdefdef3"
  "defdefdefdef4"
  "defdefdefdef5"
  "defdefdefdef6"
  "xyz"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "abcabcabcabcabcabcabcabcabcabcabc"
  "defdefdefdef1abcabcabcabcabcabcabcabcabcabcab_|_c"
  "defdefdefdef2abcabcabcabcabcabcabcabcabcabcabc"
  "defdefdefdef3abcabcabcabcabcabcabcabcabcabcabc"
  "defdefdefdef4abcabcabcabcabcabcabcabcabcabcabc"
  "defdefdefdef5abcabcabcabcabcabcabcabcabcabcabc"
  "defdefdefdef6abcabcabcabcabcabcabcabcabcabcabc"
  "xyz          abcabcabcabcabcabcabcabcabcabcabc"
  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes*
 :name
 vim-tests/paste-after-visual-block-region-5b
 :action
 (vim-tests--enable-undo
  (execute-kbd-macro (kbd "Y h C-v h h h h h h SPC SPC $ p <escape>")))
 :contents
 (tests-utils--multiline
  ""
  "_|_abcabcabcabcabcabcabcabcabcabcabc"
  "def1"
  "def2"
  "def3"
  "def4"
  "def5"
  "def6"
  "xyz"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "abcabcabcabcabcabcabcabcabcabcabc"
  "def1abcabcabcabcabcabcabcabcabcabcab_|_c"
  "def2abcabcabcabcabcabcabcabcabcabcabc"
  "def3abcabcabcabcabcabcabcabcabcabcabc"
  "def4abcabcabcabcabcabcabcabcabcabcabc"
  "def5abcabcabcabcabcabcabcabcabcabcabc"
  "def6abcabcabcabcabcabcabcabcabcabcabc"
  "xyz abcabcabcabcabcabcabcabcabcabcabc"
  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/paste-after-visual-block-region-undo-1
    ;; Enable undo tracking.
    (vim-tests--enable-undo
     (execute-kbd-macro (kbd "y s C-v h p k")))
  (tests-utils--multiline
   ""
   "(foo"
   " b_|_ar"
   " baz"
   " quux)"
   "")
  (tests-utils--multiline
   ""
   "(foo"
   " b_|_ar"
   " baz"
   " quux)"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/paste-after-visual-block-region-undo-2
    ;; Enable undo tracking.
    (vim-tests--enable-undo
     (execute-kbd-macro (kbd "y s C-v h h h p k")))
  (tests-utils--multiline
   ""
   "(foo"
   " a_|_bc"
   " def"
   " ghi"
   " jkl"
   " quux)"
   "")
  (tests-utils--multiline
   ""
   "(foo"
   " a_|_bc"
   " def"
   " ghi"
   " jkl"
   " quux)"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/copy-line-and-paste-after-1
    (execute-kbd-macro (kbd "y y p"))
  (tests-utils--multiline
   ""
   "(foo"
   " b_|_ar"
   " baz"
   " quux)"
   "")
  (tests-utils--multiline
   ""
   "(foo"
   " bar"
   " _|_bar"
   " baz"
   " quux)"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/copy-line-and-paste-before-1
    (execute-kbd-macro (kbd "y y P"))
  (tests-utils--multiline
   ""
   "(foo"
   " b_|_ar"
   " baz"
   " quux)"
   "")
  (tests-utils--multiline
   ""
   "(foo"
   " _|_bar"
   " bar"
   " baz"
   " quux)"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes*
 :name
 vim-tests/navigation-insertion-1
 :action
 (execute-kbd-macro (kbd "h h h o <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "(foo"
  " _|_abc"
  " def"
  " ghi"
  " jkl"
  " quux)"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "(foo"
  " abc"
  " def"
  " ghi"
  " jkl"
  "_|_ "
  " quux)"
  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-only*
 :modes
 (rust-ts-mode)
 :name
 vim-tests/navigation-insertion-1a
 :action
 (execute-kbd-macro (kbd "h o x + 1 <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "fn foo() -> _|_i32 {"
  "    let x = 1;"
  "}"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "fn foo() -> i32 {"
  "    let x = 1;"
  "    x + _|_1"
  "}"
  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/paste-cycle-after-1
    (execute-kbd-macro (kbd "y w h y w h y w h y w o <escape> p p p"))
  (tests-utils--multiline
   ""
   "(foo"
   " _|_abc"
   " def"
   " ghi"
   " jkl"
   " quux)"
   "")
  (tests-utils--multiline
   ""
   "(foo"
   " abc"
   " def"
   " ghi"
   " jkl"
   " de_|_f"
   " quux)"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-except
    (text-mode haskell-mode haskell-ts-mode haskell-hsc-mode)
    vim-tests/paste-cycle-after-2
    (execute-kbd-macro (kbd "y w h y w h y w h y w o <escape> <tab> p p p"))
  (tests-utils--multiline
   ""
   "(foo"
   " _|_abc"
   " def"
   " ghi"
   " jkl"
   " quux)"
   "")
  (tests-utils--multiline
   ""
   "(foo"
   " abc"
   " def"
   " ghi"
   " jkl"
   " de_|_f"
   " quux)"
   ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/paste-cycle-after-2a
 :action
 (execute-kbd-macro (kbd "y w h y w h y w h y w o <escape> p p p"))
 :contents
 (tests-utils--multiline
  ""
  "(foo"
  " _|_abc"
  " def"
  " ghi"
  " jkl"
  " quux)"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "(foo"
  " abc"
  " def"
  " ghi"
  " jkl"
  " de_|_f"
  " quux)"
  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-except*
 :skip-modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/tab-on-newly-created-empty-line-1
 :action
 (progn
   (execute-kbd-macro (kbd "h h h o <escape> <tab>"))
   (when (eq major-mode 'text-mode)
     (while (eq (following-char) ?\s)
       (delete-char 1))))
 :contents
 (tests-utils--multiline
  ""
  "(foo"
  " _|_abc"
  " def"
  " ghi"
  " jkl"
  " quux)"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "(foo"
  " abc"
  " def"
  " ghi"
  " jkl"
  " _|_"
  " quux)"
  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-except
    (text-mode haskell-mode haskell-ts-mode haskell-hsc-mode)
    vim-tests/paste-cycle-before-1
    (execute-kbd-macro (kbd "y w h y w h y w h y w o <escape> <tab> P P P"))
  (tests-utils--multiline
   ""
   "(foo"
   " _|_abc"
   " def"
   " ghi"
   " jkl"
   " quux)"
   "")
  (tests-utils--multiline
   ""
   "(foo"
   " abc"
   " def"
   " ghi"
   " jkl"
   " _|_def"
   " quux)"
   ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/paste-cycle-before-1a
 :action
 (execute-kbd-macro (kbd "y w h y w h y w h y w o <escape> P P P"))
 :contents
 (tests-utils--multiline
  ""
  "(foo"
  " _|_abc"
  " def"
  " ghi"
  " jkl"
  " quux)"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "(foo"
  " abc"
  " def"
  " ghi"
  " jkl"
  "_|_def "
  " quux)"
  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/block-select-delete-1
    (execute-kbd-macro (kbd "C-v h h h 0 ,"))
  (tests-utils--multiline
   ""
   "(foo"
   " _|_abc"
   " def"
   " ghi"
   " jkl"
   " quux)"
   "")
  (tests-utils--multiline
   ""
   "(foo"
   "_|_bc"
   "ef"
   "hi"
   "kl"
   " quux)"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/block-select-delete-then-paste-1
    (execute-kbd-macro (kbd "C-v h h h 0 , 2 P"))
  (tests-utils--multiline
   ""
   "(foo"
   " _|_abc"
   " def"
   " ghi"
   " jkl"
   " quux)"
   "")
  (tests-utils--multiline
   ""
   "(foo"
   "_|_ a abc"
   " d def"
   " g ghi"
   " j jkl"
   " quux)"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/interleave-search-and-repeat-last-find-1
    (execute-kbd-macro (kbd "$ a SPC <escape> , F : / : f o o <return> . u ."))
  (tests-utils--multiline
   ""
   "abc:foo"
   "d_|_ef:foo"
   "ghi:foo"
   "jkl:foo"
   "mno:foo"
   "pqr:foo"
   "stu:foo"
   "")
  (tests-utils--multiline
   ""
   "abc:foo"
   "def "
   "ghi"
   "jk_|_l"
   "mno:foo"
   "pqr:foo"
   "stu:foo"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/interleave-search-and-repeat-last-find-2
    (execute-kbd-macro (kbd "$ F : , e / : f o o <return> ; . u ; ."))
  (tests-utils--multiline
   ""
   "abc:foo"
   "d_|_ef:foo"
   "ghi:foo"
   "jkl:foo"
   "mno:foo"
   "pqr:foo"
   "stu:foo"
   "")
  (tests-utils--multiline
   ""
   "abc:foo"
   "def"
   "ghi"
   "jk_|_l"
   "mno:foo"
   "pqr:foo"
   "stu:foo"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/visual-reactivate-1
    ;; Enable undo tracking.
    (vim-tests--enable-undo
     (execute-kbd-macro (kbd "v e h <escape> d t g v ,")))
  (tests-utils--multiline
   ""
   "(foo"
   " _|_bar"
   " baz"
   " quux)"
   "")
  (tests-utils--multiline
   ""
   "(foo"
   " _|_"
   " quux)"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/insert-linewise-region-1
    (execute-kbd-macro (kbd "V h I x y z <escape>"))
  (tests-utils--multiline
   ""
   "(foo"
   " b_|_ar"
   " baz"
   " quux)"
   "")
  (tests-utils--multiline
   ""
   "(foo"
   " xy_|_zbar"
   " xyzbaz"
   " quux)"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-except*
 :skip-modes
 (c-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/insert-linewise-region-newline-1
 :action
 (execute-kbd-macro (kbd "V h I x y z <return> <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "(foo"
  " b_|_ar"
  " baz"
  " quux)"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "(foo"
  " xyz"
  "_|_ bar"
  " xyz"
  " baz"
  " quux)"
  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-except*
 :skip-modes
 (c-mode haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/motion-inner-single-quote-1
 :action
 (execute-kbd-macro (kbd ", i '"))
 :contents
 (tests-utils--multiline
  ""
  "foo 'b_|_ar' baz"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo '_|_' baz"
  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-except*
 :skip-modes
 (c-mode haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/motion-outer-single-quote-1
 :action
 (execute-kbd-macro (kbd ", a '"))
 :contents
 (tests-utils--multiline
  ""
  "foo 'b_|_ar' baz"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo _|_baz"
  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-only*
 :modes
 (c-mode haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/motion-inner-single-quote-1
 :action
 (execute-kbd-macro (kbd ", i '"))
 :contents
 (tests-utils--multiline
  ""
  "foo '_|_a' baz"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo '_|_' baz"
  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-only*
 :modes
 (c-mode haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/motion-outer-single-quote-1
 :action
 (execute-kbd-macro (kbd ", a '"))
 :contents
 (tests-utils--multiline
  ""
  "foo '_|_a' baz"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo _|_baz"
  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes*
 :name
 vim-tests/motion-inner-double-quote-1
 :action
 (execute-kbd-macro (kbd ", i \""))
 :contents
 (tests-utils--multiline
  ""
  "foo \"b_|_ar\" baz"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo \"_|_\" baz"
  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes*
 :name
 vim-tests/motion-outer-double-quote-1
 :action
 (execute-kbd-macro (kbd ", a \""))
 :contents
 (tests-utils--multiline
  ""
  "foo \"b_|_ar\" baz"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo _|_baz"
  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-only*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/motion-outer-double-quote-2
 :action
 (execute-kbd-macro (kbd ", a \""))
 :contents
 (tests-utils--multiline
  ""
  "-- foo \"b_|_ar\" baz"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "-- foo _|_baz"
  ""))

(vim-tests--default-test-buffer-contents-equivalent-inits-and-commands
    vim-tests/haskell-motion-inner-symbol-value
    (haskell-mode haskell-ts-mode haskell-hsc-mode)
  ((is (execute-kbd-macro (kbd ", i s")))
   (s (execute-kbd-macro (kbd ", s"))))
  ((1 (tests-utils--multiline
       ""
       "foo x = do"
       "  ba_|_r_baz_Quux''' (x + 1) y \"foo\""
       ""))
   (2 (tests-utils--multiline
       ""
       "foo x = do"
       "  Bar_baz_Quux''_|_' (x + 1) y \"foo\""
       ""))
   (3 (tests-utils--multiline
       ""
       "foo x = do"
       "  ba_|_r_baz_Quux# (x + 1) y \"foo\""
       "")))
  (tests-utils--multiline
   ""
   "foo x = do"
   "  _|_ (x + 1) y \"foo\""
   ""))

(vim-tests--default-test-buffer-contents-equivalent-inits-and-commands
    vim-tests/haskell-motion-inner-symbol-number
    (haskell-mode haskell-ts-mode haskell-hsc-mode)
  ((is (execute-kbd-macro (kbd ", i s")))
   (s (execute-kbd-macro (kbd ", s"))))
  ((1 (tests-utils--multiline
       ""
       "foo x = x + _|_100"
       ""))
   (2 (tests-utils--multiline
       ""
       "foo x = x + 10_|_0"
       ""))
   (3 (tests-utils--multiline
       ""
       "foo x = x + 1_|_00"
       "")))
  (tests-utils--multiline
   ""
   "foo x = x +_|_ "
   ""))

(vim-tests--default-test-buffer-contents-equivalent-inits-and-commands
    vim-tests/haskell-motion-inner-symbol-value-after-operator
    (haskell-mode haskell-ts-mode haskell-hsc-mode)
  ((is (execute-kbd-macro (kbd ", i s")))
   (s (execute-kbd-macro (kbd ", s"))))
  ((1 (tests-utils--multiline
       ""
       "foo x = do"
       "  ++ba_|_r_baz_Quux''' (x + 1) y \"foo\""
       ""))
   (2 (tests-utils--multiline
       ""
       "foo x = do"
       "  ++Bar_baz_Quux''_|_' (x + 1) y \"foo\""
       ""))
   (3 (tests-utils--multiline
       ""
       "foo x = do"
       "  ++ba_|_r_baz_Quux# (x + 1) y \"foo\""
       ""))
   (4 (tests-utils--multiline
       ""
       "foo x = do"
       "  ++_|_bar_baz_Quux# (x + 1) y \"foo\""
       "")))
  (tests-utils--multiline
   ""
   "foo x = do"
   "  ++_|_ (x + 1) y \"foo\""
   ""))

(vim-tests--default-test-buffer-contents-equivalent-inits-and-commands
    vim-tests/haskell-motion-inner-symbol-value-before-operator
    (haskell-mode haskell-ts-mode haskell-hsc-mode)
  ((is (execute-kbd-macro (kbd ", i s")))
   (s (execute-kbd-macro (kbd ", s"))))
  ((1 (tests-utils--multiline
       ""
       "foo x = do"
       "  ba_|_r_baz_Quux'''++ (x + 1) y \"foo\""
       ""))
   (2 (tests-utils--multiline
       ""
       "foo x = do"
       "  Bar_baz_Quux''_|_'++ (x + 1) y \"foo\""
       ""))
   (3 (tests-utils--multiline
       ""
       "foo x = do"
       "  ba_|_r_baz_Quux#++ (x + 1) y \"foo\""
       ""))
   (4 (tests-utils--multiline
       ""
       "foo x = do"
       "  _|_bar_baz_Quux#++ (x + 1) y \"foo\""
       "")))
  (tests-utils--multiline
   ""
   "foo x = do"
   "  _|_++ (x + 1) y \"foo\""
   ""))

(vim-tests--default-test-buffer-contents-equivalent-inits-and-commands
    vim-tests/haskell-motion-inner-symbol-value-qualified-names
    (haskell-mode haskell-ts-mode haskell-hsc-mode)
  ((is (execute-kbd-macro (kbd ", i s")))
   (s (execute-kbd-macro (kbd ", s"))))
  ((1 (tests-utils--multiline
       ""
       "foo x = do"
       "  Frobnicator.ba_|_r_baz_Quux''' (x + 1) y \"foo\""
       ""))
   (2 (tests-utils--multiline
       ""
       "foo x = do"
       "  Frobnicator.Bar_baz_Quux''_|_' (x + 1) y \"foo\""
       ""))
   (3 (tests-utils--multiline
       ""
       "foo x = do"
       "  Frobnicator.ba_|_r_baz_Quux# (x + 1) y \"foo\""
       "")))
  (tests-utils--multiline
   ""
   "foo x = do"
   "  Frobnicator._|_ (x + 1) y \"foo\""
   ""))

(vim-tests--default-test-buffer-contents-equivalent-inits-and-commands
    vim-tests/haskell-motion-inner-symbol-value-in-line-comment
    (haskell-mode haskell-ts-mode haskell-hsc-mode)
  ((is (execute-kbd-macro (kbd ", i s")))
   (s (execute-kbd-macro (kbd ", s"))))
  ((1 (tests-utils--multiline
       ""
       "-- foo _|_bar baz"
       "foo x = 1"
       ""))
   (2 (tests-utils--multiline
       ""
       "-- foo ba_|_r baz"
       "foo x = 1"
       ""))
   (3 (tests-utils--multiline
       ""
       "-- foo bar_|_ baz"
       "foo x = 1"
       "")))
  (tests-utils--multiline
   ""
   "-- foo _|_ baz"
   "foo x = 1"
   ""))

(vim-tests--default-test-buffer-contents-equivalent-inits-and-commands
    vim-tests/haskell-motion-outer-symbol-value-in-line-comment
    (haskell-mode haskell-ts-mode haskell-hsc-mode)
  ((as (execute-kbd-macro (kbd ", a s"))))
  ((1 (tests-utils--multiline
       ""
       "-- foo _|_bar baz"
       "foo x = 1"
       ""))
   (2 (tests-utils--multiline
       ""
       "-- foo ba_|_r baz"
       "foo x = 1"
       ""))
   ;; Doesn’t work, not clear whether it should.
   ;; (3 (tests-utils--multiline
   ;;     ""
   ;;     "-- foo bar_|_ baz"
   ;;     "foo x = 1"
   ;;     ""))
   )
  (tests-utils--multiline
   ""
   "-- foo _|_baz"
   "foo x = 1"
   ""))

(vim-tests--default-test-buffer-contents-equivalent-inits-and-commands
    vim-tests/haskell-motion-inner-symbol-value-in-haddock-line-comment
    (haskell-mode haskell-ts-mode haskell-hsc-mode)
  ((is (execute-kbd-macro (kbd ", i s")))
   (s (execute-kbd-macro (kbd ", s"))))
  ((1 (tests-utils--multiline
       ""
       "-- | foo _|_bar baz"
       "foo x = 1"
       ""))
   (2 (tests-utils--multiline
       ""
       "-- | foo ba_|_r baz"
       "foo x = 1"
       ""))
   (3 (tests-utils--multiline
       ""
       "-- | foo bar_|_ baz"
       "foo x = 1"
       "")))
  (tests-utils--multiline
   ""
   "-- | foo _|_ baz"
   "foo x = 1"
   ""))

(vim-tests--default-test-buffer-contents-equivalent-inits-and-commands
    vim-tests/haskell-motion-outer-symbol-value-in-haddock-line-comment
    (haskell-mode haskell-ts-mode haskell-hsc-mode)
  ((as (execute-kbd-macro (kbd ", a s"))))
  ((1 (tests-utils--multiline
       ""
       "-- | foo _|_bar baz"
       "foo x = 1"
       ""))
   (2 (tests-utils--multiline
       ""
       "-- | foo ba_|_r baz"
       "foo x = 1"
       ""))
   ;; Doesn’t work, not clear whether it should.
   ;; (3 (tests-utils--multiline
   ;;     ""
   ;;     "-- | foo bar_|_ baz"
   ;;     "foo x = 1"
   ;;     ""))
   )
  (tests-utils--multiline
   ""
   "-- | foo _|_baz"
   "foo x = 1"
   ""))

(vim-tests--default-test-buffer-contents-equivalent-inits-and-commands
    vim-tests/haskell-motion-inner-symbol-value-in-block-comment
    (haskell-mode haskell-ts-mode haskell-hsc-mode)
  ((is (execute-kbd-macro (kbd ", i s")))
   (s (execute-kbd-macro (kbd ", s"))))
  ((1 (tests-utils--multiline
       ""
       "{- foo _|_bar baz -}"
       "foo x = 1"
       ""))
   (2 (tests-utils--multiline
       ""
       "{- foo ba_|_r baz -}"
       "foo x = 1"
       ""))
   (3 (tests-utils--multiline
       ""
       "{- foo bar_|_ baz -}"
       "foo x = 1"
       "")))
  (tests-utils--multiline
   ""
   "{- foo _|_ baz -}"
   "foo x = 1"
   ""))

(vim-tests--default-test-buffer-contents-equivalent-inits-and-commands
    vim-tests/haskell-motion-outer-symbol-value-in-block-comment
    (haskell-mode haskell-ts-mode haskell-hsc-mode)
  ((as (execute-kbd-macro (kbd ", a s"))))
  ((1 (tests-utils--multiline
       ""
       "{- foo _|_bar baz -}"
       "foo x = 1"
       ""))
   (2 (tests-utils--multiline
       ""
       "{- foo ba_|_r baz -}"
       "foo x = 1"
       ""))
   ;; Doesn’t work, not clear whether it should.
   ;; (3 (tests-utils--multiline
   ;;     ""
   ;;     "{- foo bar_|_ baz -}"
   ;;     "foo x = 1"
   ;;     ""))
   )
  (tests-utils--multiline
   ""
   "{- foo _|_baz -}"
   "foo x = 1"
   ""))

(vim-tests--default-test-buffer-contents-equivalent-inits-and-commands
    vim-tests/haskell-motion-inner-symbol-value-in-string
    (haskell-mode haskell-ts-mode haskell-hsc-mode)
  ((is (execute-kbd-macro (kbd ", i s")))
   (s (execute-kbd-macro (kbd ", s"))))
  ((1 (tests-utils--multiline
       ""
       "foo = \"foo _|_bar baz\""
       ""))
   (2 (tests-utils--multiline
       ""
       "foo = \"foo ba_|_r baz\""
       ""))
   (3 (tests-utils--multiline
       ""
       "foo = \"foo bar_|_ baz\""
       "")))
  (tests-utils--multiline
   ""
   "foo = \"foo _|_ baz\""
   ""))

(vim-tests--default-test-buffer-contents-equivalent-inits-and-commands
    vim-tests/haskell-motion-outer-symbol-value-in-string
    (haskell-mode haskell-ts-mode haskell-hsc-mode)
  ((as (execute-kbd-macro (kbd ", a s"))))
  ((1 (tests-utils--multiline
       ""
       "foo = \"foo _|_bar baz\""
       ""))
   (2 (tests-utils--multiline
       ""
       "foo = \"foo ba_|_r baz\""
       ""))
   ;; Doesn’t work, not clear whether it should.
   ;; (3 (tests-utils--multiline
   ;;     ""
   ;;     "foo = \"foo bar_|_ baz\""
   ;;     ""))
   )
  (tests-utils--multiline
   ""
   "foo = \"foo _|_baz\""
   ""))

(vim-tests--default-test-buffer-contents-equivalent-inits-and-commands
    vim-tests/haskell-motion-inner-symbol-value-in-quasiquoter
    (haskell-mode haskell-ts-mode haskell-hsc-mode)
  ((is (execute-kbd-macro (kbd ", i s")))
   (s (execute-kbd-macro (kbd ", s"))))
  ((1 (tests-utils--multiline
       ""
       "foo = [qq|foo _|_bar baz|]"
       ""))
   (2 (tests-utils--multiline
       ""
       "foo = [qq|foo ba_|_r baz|]"
       ""))
   (3 (tests-utils--multiline
       ""
       "foo = [qq|foo bar_|_ baz|]"
       "")))
  (tests-utils--multiline
   ""
   "foo = [qq|foo _|_ baz|]"
   ""))

(vim-tests--default-test-buffer-contents-equivalent-inits-and-commands
    vim-tests/haskell-motion-outer-symbol-value-in-quasiquoter
    (haskell-mode haskell-ts-mode haskell-hsc-mode)
  ((as (execute-kbd-macro (kbd ", a s"))))
  ((1 (tests-utils--multiline
       ""
       "foo = [qq|foo _|_bar baz|]"
       ""))
   (2 (tests-utils--multiline
       ""
       "foo = [qq|foo ba_|_r baz|]"
       ""))
   ;; Doesn’t work, not clear whether it should.
   ;; (3 (tests-utils--multiline
   ;;     ""
   ;;     "foo = [qq|foo bar_|_ baz|]"
   ;;     ""))
   )
  (tests-utils--multiline
   ""
   "foo = [qq|foo _|_baz|]"
   ""))

(vim-tests--default-test-buffer-contents-equivalent-inits-and-commands
    vim-tests/haskell-motion-inner-symbol-type
    (haskell-mode haskell-ts-mode haskell-hsc-mode)
  ((is (execute-kbd-macro (kbd ", i s")))
   (s (execute-kbd-macro (kbd ", s"))))
  ((1 (tests-utils--multiline
       ""
       "foo :: ValidateM m => Email '_|_Unvalidated -> m (Email 'Validated)"
       "foo x = undefined"
       ""))
   (2 (tests-utils--multiline
       ""
       "foo :: ValidateM m => Email 'Unvalid_|_ated -> m (Email 'Validated)"
       "foo x = undefined"
       "")))
  (tests-utils--multiline
   ""
   "foo :: ValidateM m => Email _|_ -> m (Email 'Validated)"
   "foo x = undefined"
   ""))

(vim-tests--default-test-buffer-contents-equivalent-inits-and-commands
    vim-tests/haskell-motion-outer-symbol-value
    (haskell-mode haskell-ts-mode haskell-hsc-mode)
  ((as (execute-kbd-macro (kbd ", a s"))))
  ((1 (tests-utils--multiline
       ""
       "foo x = do"
       "  ba_|_r_baz_Quux''' (x + 1) y \"foo\""
       ""))
   (2 (tests-utils--multiline
       ""
       "foo x = do"
       "  Bar_baz_Quux''_|_' (x + 1) y \"foo\""
       ""))
   (3 (tests-utils--multiline
       ""
       "foo x = do"
       "  Bar_baz_Quux_|_# (x + 1) y \"foo\""
       ""))
   (4 (tests-utils--multiline
       ""
       "foo x = do"
       "  _|_Bar_baz_Quux# (x + 1) y \"foo\""
       "")))
  (tests-utils--multiline
   ""
   "foo x = do"
   "  _|_(x + 1) y \"foo\""
   ""))

(vim-tests--default-test-buffer-contents-equivalent-inits-and-commands
    vim-tests/haskell-motion-outer-symbol-value-qualified
    (haskell-mode haskell-ts-mode haskell-hsc-mode)
  ((as (execute-kbd-macro (kbd ", a s"))))
  ((1 (tests-utils--multiline
       ""
       "foo x = do"
       "  Frobnicator.ba_|_r_baz_Quux''' (x + 1) y \"foo\""
       ""))
   (2 (tests-utils--multiline
       ""
       "foo x = do"
       "  Frobnicator.Bar_baz_Quux''_|_' (x + 1) y \"foo\""
       ""))
   (3 (tests-utils--multiline
       ""
       "foo x = do"
       "  Frobnicator.Bar_baz_Quux_|_# (x + 1) y \"foo\""
       ""))
   (4 (tests-utils--multiline
       ""
       "foo x = do"
       "  Frobnicator._|_Bar_baz_Quux# (x + 1) y \"foo\""
       "")))
  (tests-utils--multiline
   ""
   "foo x = do"
   "  Frobnicator._|_(x + 1) y \"foo\""
   ""))

(vim-tests--default-test-buffer-contents-equivalent-inits-and-commands
    vim-tests/haskell-motion-inner-qualified-symbol-value
    (haskell-mode haskell-ts-mode haskell-hsc-mode)
  ((iS (execute-kbd-macro (kbd ", i S")))
   (S (execute-kbd-macro (kbd ", S"))))
  ((1 (tests-utils--multiline
       ""
       "foo x = do"
       "  ba_|_r_baz_Quux''' (x + 1) y \"foo\""
       ""))
   (2 (tests-utils--multiline
       ""
       "foo x = do"
       "  Bar_baz_Quux''_|_' (x + 1) y \"foo\""
       ""))
   (3 (tests-utils--multiline
       ""
       "foo x = do"
       "  ba_|_r_baz_Quux# (x + 1) y \"foo\""
       "")))
  (tests-utils--multiline
   ""
   "foo x = do"
   "  _|_ (x + 1) y \"foo\""
   ""))

(vim-tests--default-test-buffer-contents-equivalent-inits-and-commands
    vim-tests/haskell-motion-inner-qualified-symbol-value-qualified-names
    (haskell-mode haskell-ts-mode haskell-hsc-mode)
  ((iS (execute-kbd-macro (kbd ", i S")))
   (S (execute-kbd-macro (kbd ", S"))))
  ((1 (tests-utils--multiline
       ""
       "foo x = do"
       "  Frobnicator.ba_|_r_baz_Quux''' (x + 1) y \"foo\""
       ""))
   (2 (tests-utils--multiline
       ""
       "foo x = do"
       "  Frobnicator.Bar_baz_Quux''_|_' (x + 1) y \"foo\""
       ""))
   (3 (tests-utils--multiline
       ""
       "foo x = do"
       "  Frobnicator.ba_|_r_baz_Quux# (x + 1) y \"foo\""
       ""))
   (4 (tests-utils--multiline
       ""
       "foo x = do"
       "  Żółć.Frobnicator.ba_|_r_baz_Quux# (x + 1) y \"foo\""
       "")))
  (tests-utils--multiline
   ""
   "foo x = do"
   "  _|_ (x + 1) y \"foo\""
   ""))

(vim-tests--default-test-buffer-contents-equivalent-inits-and-commands
    vim-tests/haskell-motion-inner-qualified-symbol-value-qualified-names-after-operator
    (haskell-mode haskell-ts-mode haskell-hsc-mode)
  ((iS (execute-kbd-macro (kbd ", i S")))
   (S (execute-kbd-macro (kbd ", S"))))
  ((1 (tests-utils--multiline
       ""
       "foo x = do"
       "  ++Frobnicator.ba_|_r_baz_Quux''' (x + 1) y \"foo\""
       ""))
   (2 (tests-utils--multiline
       ""
       "foo x = do"
       "  ++Frobnicator.Bar_baz_Quux''_|_' (x + 1) y \"foo\""
       ""))
   (3 (tests-utils--multiline
       ""
       "foo x = do"
       "  ++Frobnicator.ba_|_r_baz_Quux# (x + 1) y \"foo\""
       ""))
   (4 (tests-utils--multiline
       ""
       "foo x = do"
       "  ++Żółć.Frobnicator.ba_|_r_baz_Quux# (x + 1) y \"foo\""
       ""))
   (5 (tests-utils--multiline
       ""
       "foo x = do"
       "  ++_|_Żółć.Frobnicator.bar_baz_Quux# (x + 1) y \"foo\""
       "")))
  (tests-utils--multiline
   ""
   "foo x = do"
   "  ++_|_ (x + 1) y \"foo\""
   ""))

(vim-tests--default-test-buffer-contents-equivalent-inits-and-commands
    vim-tests/haskell-motion-inner-qualified-symbol-value-qualified-names-before-operator
    (haskell-mode haskell-ts-mode haskell-hsc-mode)
  ((iS (execute-kbd-macro (kbd ", i S")))
   (S (execute-kbd-macro (kbd ", S"))))
  ((1 (tests-utils--multiline
       ""
       "foo x = do"
       "  Frobnicator.ba_|_r_baz_Quux'''++ (x + 1) y \"foo\""
       ""))
   (2 (tests-utils--multiline
       ""
       "foo x = do"
       "  Frobnicator.Bar_baz_Quux''_|_'++ (x + 1) y \"foo\""
       ""))
   (3 (tests-utils--multiline
       ""
       "foo x = do"
       "  Frobnicator.ba_|_r_baz_Quux#++ (x + 1) y \"foo\""
       ""))
   (4 (tests-utils--multiline
       ""
       "foo x = do"
       "  Żółć.Frobnicator.ba_|_r_baz_Quux#++ (x + 1) y \"foo\""
       ""))
   (5 (tests-utils--multiline
       ""
       "foo x = do"
       "  _|_Żółć.Frobnicator.bar_baz_Quux#++ (x + 1) y \"foo\""
       "")))
  (tests-utils--multiline
   ""
   "foo x = do"
   "  _|_++ (x + 1) y \"foo\""
   ""))

(vim-tests--default-test-buffer-contents-equivalent-inits-and-commands
    vim-tests/haskell-motion-inner-qualified-symbol-type
    (haskell-mode haskell-ts-mode haskell-hsc-mode)
  ((iS (execute-kbd-macro (kbd ", i S")))
   (S (execute-kbd-macro (kbd ", S"))))
  ((1 (tests-utils--multiline
       ""
       "foo :: ValidateM m => Email '_|_Unvalidated -> m (Email 'Validated)"
       "foo x = undefined"
       ""))
   (2 (tests-utils--multiline
       ""
       "foo :: ValidateM m => Email 'Unvalid_|_ated -> m (Email 'Validated)"
       "foo x = undefined"
       ""))
   (3 (tests-utils--multiline
       ""
       "foo :: ValidateM m => Email 'Żółć.Unvalid_|_ated -> m (Email 'Validated)"
       "foo x = undefined"
       "")))
  (tests-utils--multiline
   ""
   "foo :: ValidateM m => Email _|_ -> m (Email 'Validated)"
   "foo x = undefined"
   ""))

(vim-tests--default-test-buffer-contents-equivalent-inits-and-commands
    vim-tests/haskell-motion-outer-qualified-symbol-value
    (haskell-mode haskell-ts-mode haskell-hsc-mode)
  ((aS (execute-kbd-macro (kbd ", a S"))))
  ((1 (tests-utils--multiline
       ""
       "foo x = do"
       "  ba_|_r_baz_Quux''' (x + 1) y \"foo\""
       ""))
   (2 (tests-utils--multiline
       ""
       "foo x = do"
       "  Bar_baz_Quux''_|_' (x + 1) y \"foo\""
       ""))
   (3 (tests-utils--multiline
       ""
       "foo x = do"
       "  Bar_baz_Quux_|_# (x + 1) y \"foo\""
       ""))
   (4 (tests-utils--multiline
       ""
       "foo x = do"
       "  _|_Bar_baz_Quux# (x + 1) y \"foo\""
       "")))
  (tests-utils--multiline
   ""
   "foo x = do"
   "  _|_(x + 1) y \"foo\""
   ""))

(vim-tests--default-test-buffer-contents-equivalent-inits-and-commands
    vim-tests/haskell-motion-outer-qualified-symbol-value-qualified
    (haskell-mode haskell-ts-mode haskell-hsc-mode)
  ((aS (execute-kbd-macro (kbd ", a S"))))
  ((1 (tests-utils--multiline
       ""
       "foo x = do"
       "  Frobnicator.ba_|_r_baz_Quux''' (x + 1) y \"foo\""
       ""))
   (2 (tests-utils--multiline
       ""
       "foo x = do"
       "  Frobnicator.Bar_baz_Quux''_|_' (x + 1) y \"foo\""
       ""))
   (3 (tests-utils--multiline
       ""
       "foo x = do"
       "  Frobnicator.Bar_baz_Quux_|_# (x + 1) y \"foo\""
       ""))
   (4 (tests-utils--multiline
       ""
       "foo x = do"
       "  Frobnicator._|_Bar_baz_Quux# (x + 1) y \"foo\""
       ""))
   (5 (tests-utils--multiline
       ""
       "foo x = do"
       "  Żółć.Frobnicator._|_Bar_baz_Quux# (x + 1) y \"foo\""
       "")))
  (tests-utils--multiline
   ""
   "foo x = do"
   "  _|_(x + 1) y \"foo\""
   ""))

(vim-tests--default-test-buffer-contents-equivalent-inits-and-commands
    vim-tests/haskell-motion-symbol-value-in-quasiquoter
    (haskell-mode haskell-ts-mode haskell-hsc-mode)
  ((is (execute-kbd-macro (kbd ", i s")))
   (s (execute-kbd-macro (kbd ", s")))
   (as (execute-kbd-macro (kbd ", a s")))
   (iS (execute-kbd-macro (kbd ", i S")))
   (S (execute-kbd-macro (kbd ", S")))
   (aS (execute-kbd-macro (kbd ", a S"))))
  ((1 (tests-utils--multiline
       ""
       "foo x = do"
       "  putStrLn [_|_myosstr|test|]"
       ""))
   (2 (tests-utils--multiline
       ""
       "foo x = do"
       "  putStrLn [myos_|_str|test|]"
       ""))
   (3 (tests-utils--multiline
       ""
       "foo x = do"
       "  putStrLn [myosst_|_r|test|]"
       "")))
  (tests-utils--multiline
   ""
   "foo x = do"
   "  putStrLn [_|_|test|]"
   ""))

(vim-tests--default-test-buffer-contents-equivalent-inits-and-commands
    vim-tests/haskell-motion-symbol-value-in-qualified-quasiquoter
    (haskell-mode haskell-ts-mode haskell-hsc-mode)
  ((is (execute-kbd-macro (kbd ", i s")))
   (s (execute-kbd-macro (kbd ", s")))
   (as (execute-kbd-macro (kbd ", a s"))))
  ((1 (tests-utils--multiline
       ""
       "foo x = do"
       "  putStrLn [Żółć._|_myosstr|test|]"
       ""))
   (2 (tests-utils--multiline
       ""
       "foo x = do"
       "  putStrLn [Żółć.myos_|_str|test|]"
       ""))
   (3 (tests-utils--multiline
       ""
       "foo x = do"
       "  putStrLn [Żółć.myosst_|_r|test|]"
       "")))
  (tests-utils--multiline
   ""
   "foo x = do"
   "  putStrLn [Żółć._|_|test|]"
   ""))

(vim-tests--default-test-buffer-contents-equivalent-inits-and-commands
    vim-tests/haskell-motion-symbol-value-in-qualified-quasiquoter-qualified
    (haskell-mode haskell-ts-mode haskell-hsc-mode)
  ((iS (execute-kbd-macro (kbd ", i S")))
   (S (execute-kbd-macro (kbd ", S")))
   (aS (execute-kbd-macro (kbd ", a S"))))
  ((1 (tests-utils--multiline
       ""
       "foo x = do"
       "  putStrLn [Żółć._|_myosstr|test|]"
       ""))
   (2 (tests-utils--multiline
       ""
       "foo x = do"
       "  putStrLn [Żółć.myos_|_str|test|]"
       ""))
   (3 (tests-utils--multiline
       ""
       "foo x = do"
       "  putStrLn [Żółć.myosst_|_r|test|]"
       ""))
   (4 (tests-utils--multiline
       ""
       "foo x = do"
       "  putStrLn [_|_Żółć.myosstr|test|]"
       "")))
  (tests-utils--multiline
   ""
   "foo x = do"
   "  putStrLn [_|_|test|]"
   ""))

(vim-tests--default-test-buffer-contents-equivalent-inits-and-commands
    vim-tests/haskell-motion-symbol-operator
    (haskell-mode haskell-ts-mode haskell-hsc-mode)
  ((is (execute-kbd-macro (kbd ", i s")))
   (s (execute-kbd-macro (kbd ", s"))))
  ((1 (tests-utils--multiline
       ""
       "foo x = do"
       "  foo |+_|_+| bar"
       "")))
  (tests-utils--multiline
   ""
   "foo x = do"
   "  foo _|_ bar"
   ""))

(vim-tests--default-test-buffer-contents-equivalent-inits-and-commands
    vim-tests/haskell-motion-symbol-operator-qualified
    (haskell-mode haskell-ts-mode haskell-hsc-mode)
  ((iS (execute-kbd-macro (kbd ", i S")))
   (S (execute-kbd-macro (kbd ", S"))))
  ((1 (tests-utils--multiline
       ""
       "foo x = do"
       "  foo Decombobulate.|+_|_+| bar"
       "")))
  (tests-utils--multiline
   ""
   "foo x = do"
   "  foo _|_ bar"
   ""))

(ert-deftest vim-tests/c-motion-inner-symbol-1 ()
  (vim-tests--test-fresh-buffer-contents-init
      (c-mode)
      (execute-kbd-macro (kbd ", i s"))
    (tests-utils--multiline
     ""
     "int foo(int x) {"
     "    int foo_b_|_ar_Baz__ = x + 1;"
     "}"
     "")
    (tests-utils--multiline
     ""
     "int foo(int x) {"
     "    int _|_ = x + 1;"
     "}"
     "")))

(ert-deftest vim-tests/c-motion-outer-symbol-1 ()
  (vim-tests--test-fresh-buffer-contents-init
      (c-mode)
      (execute-kbd-macro (kbd ", a s"))
    (tests-utils--multiline
     ""
     "int foo(int x) {"
     "    int foo_b_|_ar_Baz__ = x + 1;"
     "}"
     "")
    (tests-utils--multiline
     ""
     "int foo(int x) {"
     "    int _|_= x + 1;"
     "}"
     "")))

(ert-deftest vim-tests/emacs-lisp-motion-inner-symbol-1 ()
  (vim-tests--test-fresh-buffer-contents-init
      (emacs-lisp-mode)
      (execute-kbd-macro (kbd ", i s"))
    (tests-utils--multiline
     ""
     "(defun foo (x)"
     "  (+ foo-_|_bar-baz-quux+1 x))"
     "")
    (tests-utils--multiline
     ""
     "(defun foo (x)"
     "  (+ _|_ x))"
     "")))

(ert-deftest vim-tests/emacs-lisp-motion-outer-symbol-1 ()
  (vim-tests--test-fresh-buffer-contents-init
      (emacs-lisp-mode)
      (execute-kbd-macro (kbd ", a s"))
    (tests-utils--multiline
     ""
     "(defun foo (x)"
     "  (+ foo-_|_bar-baz-quux+1 x))"
     "")
    (tests-utils--multiline
     ""
     "(defun foo (x)"
     "  (+ _|_x))"
     "")))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/repeated-search-1
    (execute-kbd-macro (kbd "/ f o o <return>"))
  (tests-utils--multiline
   ""
   "_|_"
   "foo1"
   "bar1"
   "foo2"
   "bar2"
   "foo3"
   "bar3"
   "foo4"
   "bar4"
   "")
  (tests-utils--multiline
   ""
   ""
   "foo_|_1"
   "bar1"
   "foo2"
   "bar2"
   "foo3"
   "bar3"
   "foo4"
   "bar4"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/repeated-search-2
    (execute-kbd-macro (kbd "/ f o o <return> u"))
  (tests-utils--multiline
   ""
   "_|_"
   "foo1"
   "bar1"
   "foo2"
   "bar2"
   "foo3"
   "bar3"
   "foo4"
   "bar4"
   "")
  (tests-utils--multiline
   ""
   ""
   "foo1"
   "bar1"
   "foo_|_2"
   "bar2"
   "foo3"
   "bar3"
   "foo4"
   "bar4"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/repeated-search-3
    (execute-kbd-macro (kbd "/ f o o <return> u u"))
  (tests-utils--multiline
   ""
   "_|_"
   "foo1"
   "bar1"
   "foo2"
   "bar2"
   "foo3"
   "bar3"
   "foo4"
   "bar4"
   "")
  (tests-utils--multiline
   ""
   ""
   "foo1"
   "bar1"
   "foo2"
   "bar2"
   "foo_|_3"
   "bar3"
   "foo4"
   "bar4"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/repeated-search-4
    (execute-kbd-macro (kbd "/ f o o <return> 2 u"))
  (tests-utils--multiline
   ""
   "_|_"
   "foo1"
   "bar1"
   "foo2"
   "bar2"
   "foo3"
   "bar3"
   "foo4"
   "bar4"
   "")
  (tests-utils--multiline
   ""
   ""
   "foo1"
   "bar1"
   "foo2"
   "bar2"
   "foo_|_3"
   "bar3"
   "foo4"
   "bar4"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/repeated-search-5
    (execute-kbd-macro (kbd "/ f o o <return> u u U"))
  (tests-utils--multiline
   ""
   "_|_"
   "foo1"
   "bar1"
   "foo2"
   "bar2"
   "foo3"
   "bar3"
   "foo4"
   "bar4"
   "")
  (tests-utils--multiline
   ""
   ""
   "foo1"
   "bar1"
   "foo2"
   "bar2"
   "_|_foo3"
   "bar3"
   "foo4"
   "bar4"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/search-1
    (execute-kbd-macro (kbd "/ f o o 2 <return>"))
  (tests-utils--multiline
   ""
   "_|_"
   "foo1"
   "bar1"
   "foo2"
   "bar2"
   "foo3"
   "bar3"
   "foo4"
   "bar4"
   "")
  (tests-utils--multiline
   ""
   ""
   "foo1"
   "bar1"
   "foo2_|_"
   "bar2"
   "foo3"
   "bar3"
   "foo4"
   "bar4"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/search-2
    (execute-kbd-macro (kbd "/ f o o \\ n <return>"))
  (tests-utils--multiline
   ""
   "_|_"
   "bar1"
   "foo foo foo"
   "bar2"
   "")
  (tests-utils--multiline
   ""
   ""
   "bar1"
   "foo foo foo"
   "_|_bar2"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/search-2a
    (execute-kbd-macro (kbd "/ f o o <return>"))
  (tests-utils--multiline
   ""
   "_|_"
   "bar1"
   "foo foo foo"
   "bar2"
   "")
  (tests-utils--multiline
   ""
   ""
   "bar1"
   "foo_|_ foo foo"
   "bar2"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/search-3
    (execute-kbd-macro (kbd "/ \\ ( f o o \\ | q u u x \\ ) <return>"))
  (tests-utils--multiline
   ""
   "_|_"
   "bar1"
   "quux"
   "foo foo foo"
   "bar2"
   "")
  (tests-utils--multiline
   ""
   ""
   "bar1"
   "quux_|_"
   "foo foo foo"
   "bar2"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/delete-to-beginning-of-buffer-1
    (execute-kbd-macro (kbd ", g g"))
  (tests-utils--multiline
   ""
   ""
   "foo1"
   "bar1"
   "foo2"
   "ba_|_r2"
   "foo3"
   "bar3"
   "")
  (tests-utils--multiline
   "_|_r2"
   "foo3"
   "bar3"
   ""))

(vim-tests--default-test-buffer-contents*
 :name
 vim-tests/delete-1
 :action
 (execute-kbd-macro (kbd ", ,"))
 :contents
 (tests-utils--multiline
  "foo1"
  "_|_foo2"
  "foo3"
  "foo4"
  "foo5")
 :expected-value
 (tests-utils--multiline
  "foo1"
  "_|_foo3"
  "foo4"
  "foo5"))

(vim-tests--default-test-buffer-contents-many-inputs-and-actions*
 :inputs
 ((:name
   vim-tests/delete-2a
   :action
   (execute-kbd-macro (kbd "2 , ,"))
   :contents
   (tests-utils--multiline
    "foo1"
    "_|_foo2"
    "foo3"
    "foo4"
    "foo5"))
  (:name
   vim-tests/delete-2b
   :action
   (execute-kbd-macro (kbd ", 2 ,"))
   :contents
   (tests-utils--multiline
    "foo1"
    "_|_foo2"
    "foo3"
    "foo4"
    "foo5")))
 :expected-value
 (tests-utils--multiline
  "foo1"
  "_|_foo4"
  "foo5"))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-except
    (rust-ts-mode)
    vim-tests/record-and-execute-macro-1
    (let ((vim--macro-definitions (make-hash-table :test #'equal))
          (name (cons nil 0)))
      (vim-macro--add-new-definition! name
                                      (kbd "i a b c <return> <escape>"))
      (vim-cmd-execute-macro)
      (vim-cmd-execute-macro))
  (tests-utils--multiline
   ""
   "_|_"
   "")
  (tests-utils--multiline
   ""
   "abc"
   "abc"
   "_|_"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/vim:yank-current-line-1
    (execute-kbd-macro (kbd "Y h P"))
  (tests-utils--multiline
   ""
   "a_|_bc"
   "def"
   "xyz"
   "")
  (tests-utils--multiline
   ""
   "abc"
   "d_|_bcef"
   "xyz"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/vim:yank-current-line-2
    (execute-kbd-macro (kbd "y y p"))
  "foo
_|_bar"
  "foo
bar
_|_bar")

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/paste-cycle-with-region-block-paste-1
    (vim-tests--enable-undo
     (execute-kbd-macro (kbd "Y C-v h y P P")))
  (tests-utils--multiline
   ""
   "_|_abc"
   "def"
   "xyz"
   "")
  (tests-utils--multiline
   ""
   "_|_abcabc"
   "def"
   "xyz"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/paste-cycle-with-region-block-paste-2
    (vim-tests--enable-undo
     (execute-kbd-macro (kbd "Y C-v h y Y P P P")))
  (tests-utils--multiline
   ""
   "_|_abc"
   "def"
   "xyz"
   "")
  (tests-utils--multiline
   ""
   "_|_abcabc"
   "def"
   "xyz"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/paste-cycle-with-region-block-paste-3
    (vim-tests--enable-undo
     (execute-kbd-macro (kbd "Y C-v h y Y P P P k")))
  (tests-utils--multiline
   ""
   "_|_abc"
   "def"
   "xyz"
   "")
  (tests-utils--multiline
   ""
   "_|_aabc"
   "ddef"
   "xyz"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/paste-cycle-with-region-block-paste-4
    (vim-tests--enable-undo
     (execute-kbd-macro (kbd "Y C-v h y Y P P P k K")))
  (tests-utils--multiline
   ""
   "_|_abc"
   "def"
   "xyz"
   "")
  (tests-utils--multiline
   ""
   "_|_abcabc"
   "def"
   "xyz"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/linewise-region-paste-cycle-1
    (execute-kbd-macro (kbd "t y f , t 2 y y h h P P"))
  (tests-utils--multiline
   "(progn"
   "  (lsp-isar-font-background-markdown-bullet2 :foreground ,orange)"
   "  (lsp-isar-font-background-markdown-bullet3 :foreground ,blue)"
   "  (lsp-isar-font-background-markdown-bullet4 _|_magenta))")
  (tests-utils--multiline
   "(progn"
   "  (lsp-isar-font-background-markdown-bullet2 :foreground ,orange)"
   "  (lsp-isar-font-background-markdown-bullet3 :foreground ,blue)"
   "  (lsp-isar-font-background-markdown-bullet4 _|_:foreground ,magenta))"))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/linewise-region-paste-check-paste-info-1
    (progn
      (execute-kbd-macro (kbd "t t 2 y y h h P"))
      (should vim--last-paste)
      (should (equal nil (vim-paste-info-count vim--last-paste)))
      (should (equal 138 (vim-paste-info-begin vim--last-paste)))
      (should (equal 268 (vim-paste-info-end vim--last-paste)))
      (should (equal 183 (vim-paste-info-point vim--last-paste))))
  (tests-utils--multiline
   "(progn"
   "  (lsp-isar-font-background-markdown-bullet2 :foreground ,orange)"
   "  (lsp-isar-font-background-markdown-bullet3 :foreground ,blue)"
   "  (lsp-isar-font-background-markdown-bullet4 _|_magenta))")
  (tests-utils--multiline
   "(progn"
   "  (lsp-isar-font-background-markdown-bullet2 :foreground ,orange)"
   "  (lsp-isar-font-background-markdown-bullet3 :foreground ,blue)"
   "  _|_(lsp-isar-font-background-markdown-bullet2 :foreground ,orange)"
   "  (lsp-isar-font-background-markdown-bullet3 :foreground ,blue)"
   "  (lsp-isar-font-background-markdown-bullet4 magenta))"))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-equivalent-commands
    ((vim-tests/splice-sexp-killing-backward-binding-1 (execute-kbd-macro (kbd "M-(")))
     (vim-tests/splice-sexp-killing-backward-binding-2 (execute-kbd-macro (kbd "j M-(")))
     (vim-tests/splice-sexp-killing-backward-binding-3 (execute-kbd-macro (kbd "j ( d"))))
  (tests-utils--multiline
   ""
   "(a _|_(b c) d)"
   "")
  (tests-utils--multiline
   ""
   "_|_(b c) d"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-equivalent-commands
    ((vim-tests/splice-sexp-killing-forward-binding-1 (execute-kbd-macro (kbd "M-)")))
     (vim-tests/splice-sexp-killing-forward-binding-2 (execute-kbd-macro (kbd "j M-)")))
     (vim-tests/splice-sexp-killing-forward-binding-3 (execute-kbd-macro (kbd "j ) d"))))
  (tests-utils--multiline
   ""
   "(a _|_(b c) d)"
   "")
  (tests-utils--multiline
   ""
   "a_|_ "
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-equivalent-commands
    ((vim-tests/raise-binding-1 (execute-kbd-macro (kbd "M-<up>")))
     (vim-tests/raise-binding-2 (execute-kbd-macro (kbd "j M-<up>")))
     (vim-tests/raise-binding-3 (execute-kbd-macro (kbd "j r"))))
  (tests-utils--multiline
   ""
   "(a _|_(b c) d)"
   "")
  (tests-utils--multiline
   ""
   "_|_(b c)"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-equivalent-commands
    ((vim-tests/backward-slurp-sexp-binding-1 (execute-kbd-macro (kbd "C-(")))
     (vim-tests/backward-slurp-sexp-binding-2 (execute-kbd-macro (kbd "j C-(")))
     (vim-tests/backward-slurp-sexp-binding-3 (execute-kbd-macro (kbd "j ( ("))))
  (tests-utils--multiline
   ""
   "(a (b_|_ c) d)"
   "")
  (tests-utils--multiline
   ""
   "((a b_|_ c) d)"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-equivalent-commands
    ((vim-tests/forward-slurp-sexp-binding-1 (execute-kbd-macro (kbd "C-)")))
     (vim-tests/forward-slurp-sexp-binding-2 (execute-kbd-macro (kbd "j C-)")))
     (vim-tests/forward-slurp-sexp-binding-3 (execute-kbd-macro (kbd "j ) )"))))
  (tests-utils--multiline
   ""
   "(a (b_|_ c) d)"
   "")
  (tests-utils--multiline
   ""
   "(a (b_|_ c d))"
   ""))

(ert-deftest vim-tests/vim:cmd-insert-line-below-repeat-complex-insert-command-1/emacs-lisp-mode ()
  (vim-tests--test-fresh-buffer-contents-init
      (emacs-lisp-mode)
      (execute-kbd-macro (kbd "o \( f o o C-\) <escape>"))
    (tests-utils--multiline
     ""
     "a_|_bc"
     "def"
     "xyz"
     "")
    (tests-utils--multiline
     ""
     "abc"
     "(fo_|_o"
     " def)"
     "xyz"
     "")))

(ert-deftest vim-tests/vim:cmd-insert-line-below-repeat-complex-insert-command-2/emacs-lisp-mode ()
  (vim-tests--test-fresh-buffer-contents-init
      (emacs-lisp-mode)
      (execute-kbd-macro (kbd "o \( f o o C-\) <escape> h ."))
    (tests-utils--multiline
     ""
     "a_|_bc"
     "def"
     "xyz"
     "")
    (tests-utils--multiline
     ""
     "abc"
     "(foo"
     " def)"
     "(fo_|_o"
     " xyz)"
     "")))

;; Check that ` prefix is not stripped.
(ert-deftest vim-tests/vim-splice-sexp-killing-backward-1/emacs-lisp-mode ()
  (vim-tests--test-fresh-buffer-contents-init
      (emacs-lisp-mode)
      (progn
        (should (eq paredit-indent-sexp-function #'indent-sexp))
        (execute-kbd-macro (kbd "j \( d")))
    (tests-utils--multiline
     ""
     "(let ((counter '#:counter))"
     " _|_ `(dotimes (_ (or count 1))"
     "     (,func)))"
     "")
    (tests-utils--multiline
     ""
     "_|_`(dotimes (_ (or count 1))"
     "   (,func))"
     "")))

;; Check that ` prefix is not stripped.
(ert-deftest vim-tests/vim-raise-sexp-1/emacs-lisp-mode ()
  (vim-tests--test-fresh-buffer-contents-init
      (emacs-lisp-mode)
      (execute-kbd-macro (kbd "M-<up>"))
    (tests-utils--multiline
     ""
     "(let ((counter '#:counter))"
     " _|_ `(dotimes (_ (or count 1))"
     "     (,func)))"
     "")
    (tests-utils--multiline
     ""
     "_|_`(dotimes (_ (or count 1))"
     "   (,func))"
     "")))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-smart-operators-expand-pragma-pair-1
 :action
 (execute-kbd-macro (kbd "i { - # S C <return> ok <tab> <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "_|_"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "{-# SCC \"ok\" #-_|_}"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/paren-insert-1
 :action
 (execute-kbd-macro (kbd "i \("))
 :contents
 (tests-utils--multiline
  ""
  "foo x = _|_"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x = (_|_)"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/bracket-insert-1
 :action
 (execute-kbd-macro (kbd "i \["))
 :contents
 (tests-utils--multiline
  ""
  "foo x = _|_"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x = [_|_]"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/dquote-insert-1
 :action
 (execute-kbd-macro (kbd "i \""))
 :contents
 (tests-utils--multiline
  ""
  "foo x = _|_"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x = \"_|_\""
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/dquote-insert-2
 :action
 (execute-kbd-macro (kbd "i \""))
 :contents
 (tests-utils--multiline
  ""
  "foo x = bar \"_|_\" baz"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x = bar \"\"_|_ baz"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/dquote-insert-3
 :action
 (execute-kbd-macro (kbd "i \""))
 :contents
 (tests-utils--multiline
  ""
  "foo x = bar \"xxx_|_\" baz"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x = bar \"xxx\"_|_ baz"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/brace-insert-1-haskell
 :action
 (execute-kbd-macro (kbd "i \{"))
 :contents
 (tests-utils--multiline
  ""
  "foo x = _|_"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x = {_|_}"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/wrap-paren-1-haskell
 :action
 (execute-kbd-macro (kbd "i \( C-\) C-\)"))
 :contents
 (tests-utils--multiline
  ""
  "foo x = _|_bar x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x = (_|_bar x)"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/wrap-paren-2-haskell
 :action
 (execute-kbd-macro (kbd "v e e \("))
 :contents
 (tests-utils--multiline
  ""
  "foo x = _|_bar x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x = \(_|_bar x\)"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/wrap-bracket-1-haskell
 :action
 (execute-kbd-macro (kbd "i \[ C-\) C-\)"))
 :contents
 (tests-utils--multiline
  ""
  "foo x = _|_bar x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x = \[_|_bar x\]"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/wrap-bracket-2-haskell
 :action
 (execute-kbd-macro (kbd "v e e \["))
 :contents
 (tests-utils--multiline
  ""
  "foo x = _|_bar x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x = [_|_bar x]"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/wrap-brace-1-haskell
 :action
 (execute-kbd-macro (kbd "i \{ C-\) C-\)"))
 :contents
 (tests-utils--multiline
  ""
  "foo x = _|_bar x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x = \{_|_bar x\}"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/wrap-brace-2-haskell
 :action
 (execute-kbd-macro (kbd "v e e \{"))
 :contents
 (tests-utils--multiline
  ""
  "foo x = _|_bar x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x = \{_|_bar x\}"
  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-only*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/advance-backtick-1-haskell
 :action
 (execute-kbd-macro (kbd "i ` z <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "foo x = y `bar_|_` x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x = y `bar`_|_z x"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/wrap-backtick-1-haskell
 :action
 (execute-kbd-macro (kbd "i y SPC <escape> w v e `"))
 :contents
 (tests-utils--multiline
  ""
  "foo x = _|_bar x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x = y `_|_bar` x"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/wrap-dquotes-1-haskell
 :action
 (execute-kbd-macro (kbd "i y SPC <escape> w v e \""))
 :contents
 (tests-utils--multiline
  ""
  "foo x = _|_bar x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x = y \"_|_bar\" x"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/wrap-dquotes-2-haskell
 :action
 (execute-kbd-macro (kbd "v E E E \""))
 :contents
 (tests-utils--multiline
  ""
  "foo x = baz _|_\"bar x\" quux"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x = baz \"_|_\\\"bar x\\\" quux\""
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-mode-backward-up-indentation-or-sexp-1
 :action
 (execute-kbd-macro (kbd "'"))
 :contents
 (tests-utils--multiline
  ""
  "foo x = do"
  "  bar (x + 1) y"
  "  baz (f y (x + 1))"
  "  where"
  "    baz y = quux (g (h y \"hello \\(Haskell _|_world\\)\" y))"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x = do"
  "  bar (x + 1) y"
  "  baz (f y (x + 1))"
  "  where"
  "    baz y = quux (g (h y _|_\"hello \\(Haskell world\\)\" y))"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-mode-backward-up-indentation-or-sexp-2
 :action
 (execute-kbd-macro (kbd "' '"))
 :contents
 (tests-utils--multiline
  ""
  "foo x = do"
  "  bar (x + 1) y"
  "  baz (f y (x + 1))"
  "  where"
  "    baz y = quux (g (h y \"hello \\(Haskell _|_world\\)\" y))"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x = do"
  "  bar (x + 1) y"
  "  baz (f y (x + 1))"
  "  where"
  "    baz y = quux (g _|_(h y \"hello \\(Haskell world\\)\" y))"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-mode-backward-up-indentation-or-sexp-3
 :action
 (execute-kbd-macro (kbd "' ' '"))
 :contents
 (tests-utils--multiline
  ""
  "foo x = do"
  "  bar (x + 1) y"
  "  baz (f y (x + 1))"
  "  where"
  "    baz y = quux (g (h y \"hello \\(Haskell _|_world\\)\" y))"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x = do"
  "  bar (x + 1) y"
  "  baz (f y (x + 1))"
  "  where"
  "    baz y = quux _|_(g (h y \"hello \\(Haskell world\\)\" y))"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-mode-backward-up-indentation-or-sexp-4
 :action
 (execute-kbd-macro (kbd "' ' ' '"))
 :contents
 (tests-utils--multiline
  ""
  "foo x = do"
  "  bar (x + 1) y"
  "  baz (f y (x + 1))"
  "  where"
  "    baz y = quux (g (h y \"hello \\(Haskell _|_world\\)\" y))"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x = do"
  "  bar (x + 1) y"
  "  baz (f y (x + 1))"
  "  where"
  "    _|_baz y = quux (g (h y \"hello \\(Haskell world\\)\" y))"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-mode-backward-up-indentation-or-sexp-5
 :action
 (execute-kbd-macro (kbd "' ' ' ' '"))
 :contents
 (tests-utils--multiline
  ""
  "foo x = do"
  "  bar (x + 1) y"
  "  baz (f y (x + 1))"
  "  where"
  "    baz y = quux (g (h y \"hello \\(Haskell _|_world\\)\" y))"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x = do"
  "  bar (x + 1) y"
  "  baz (f y (x + 1))"
  "  _|_where"
  "    baz y = quux (g (h y \"hello \\(Haskell world\\)\" y))"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-mode-backward-up-indentation-or-sexp-6
 :action
 (execute-kbd-macro (kbd "' ' ' ' ' '"))
 :contents
 (tests-utils--multiline
  ""
  "foo x = do"
  "  bar (x + 1) y"
  "  baz (f y (x + 1))"
  "  where"
  "    baz y = quux (g (h y \"hello \\(Haskell _|_world\\)\" y))"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "_|_foo x = do"
  "  bar (x + 1) y"
  "  baz (f y (x + 1))"
  "  where"
  "    baz y = quux (g (h y \"hello \\(Haskell world\\)\" y))"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-mode-backward-up-indentation-or-sexp-7
 :action
 (progn
   (execute-kbd-macro (kbd "' ' ' ' ' '"))
   (should-error (execute-kbd-macro (kbd "'"))))
 :contents
 (tests-utils--multiline
  ""
  "foo x = do"
  "  bar (x + 1) y"
  "  baz (f y (x + 1))"
  "  where"
  "    baz y = quux (g (h y \"hello \\(Haskell _|_world\\)\" y))"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "_|_foo x = do"
  "  bar (x + 1) y"
  "  baz (f y (x + 1))"
  "  where"
  "    baz y = quux (g (h y \"hello \\(Haskell world\\)\" y))"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-newline-auto-comment-1
 :action
 (execute-kbd-macro (kbd "i <return> o k <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "-- foobar_|_"
  "foo x = do"
  "  bar ( x + 1) y \"foo\""
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "-- foobar"
  "-- o_|_k"
  "foo x = do"
  "  bar ( x + 1) y \"foo\""
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-newline-auto-comment-2
 :action
 (execute-kbd-macro (kbd "i <return> o k <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "-- foobar_|_"
  "foo x = do"
  "  bar ( x + 1) y \"foo\""
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "-- foobar"
  "-- o_|_k"
  "foo x = do"
  "  bar ( x + 1) y \"foo\""
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-delete-commented-part-1
 :action
 (execute-kbd-macro (kbd "j c d"))
 :contents
 (tests-utils--multiline
  ""
  "foo x = do"
  "  -- important"
  "  -- comment"
  "  -- fo_|_o"
  "  -- bar"
  "  bar (x + 1) y \"foo\""
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x = do"
  "  _|_bar (x + 1) y \"foo\""
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-delete-commented-part-2
 :action
 (execute-kbd-macro (kbd "j c d"))
 :contents
 (tests-utils--multiline
  ""
  "foo x = do"
  "  baz x -- should’ve deleted but couldn’t!"
  "        -- comment"
  "        -- fo_|_o"
  "        -- bar"
  "  bar (x + 1) y \"foo\""
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x = do"
  "  baz x -- should’ve deleted but couldn’t!"
  "  _|_bar (x + 1) y \"foo\""
  ""))

(ert-deftest vim-tests/emacs-lisp-abbrev-1 ()
  (vim-tests--test-fresh-buffer-contents-init
      (emacs-lisp-mode)
      (execute-kbd-macro (kbd "i \( d k f m SPC"))
    (tests-utils--multiline
     ""
     "_|_"
     "")
    (tests-utils--multiline
     ""
     "(def-keys-for-map _|_)"
     "")))

(ert-deftest vim-tests/python-abbrev-1 ()
  (vim-tests--test-fresh-buffer-contents-init
      (python-mode)
      (execute-kbd-macro (kbd "i p r SPC foo <tab> <escape>"))
    (tests-utils--multiline
     ""
     "_|_"
     "")
    (tests-utils--multiline
     ""
     "print(\"foo\"_|_)"
     "")))

(ert-deftest vim-tests/shell-script-abbrev-1 ()
  (vim-tests--test-fresh-buffer-contents-init
      (shell-script-mode)
      (execute-kbd-macro (kbd "i i n f o SPC foo <return> bar <return> <return> <escape>"))
    (tests-utils--multiline
     ""
     "_|_"
     "")
    (tests-utils--multiline
     ""
     "echo \"foo = ${foo}, bar = ${bar}_|_\""
     "")))

(ert-deftest vim-tests/c-abbrev-1 ()
  (vim-tests--test-fresh-buffer-contents-init
      (c-mode)
      (execute-kbd-macro (kbd "i p r f SPC foo <tab> , SPC bar <tab> <escape>"))
    (tests-utils--multiline
     ""
     "_|_"
     "")
    (tests-utils--multiline
     ""
     "printf(\"foo\\n\", bar)_|_;"
     "")))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-only*
 :modes
 (nix-mode)
 :name
 vim-tests/nix-abbrev-1
 :action
 (execute-kbd-macro (kbd "i SPC foo <return> <return>"))
 :contents
 (tests-utils--multiline
  ""
  "trace_|_"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "builtins.trace (\"foo = \" + builtins.toString foo) _|_"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (nix-mode)
 :name
 vim-tests/nix-abbrev-2
 :action
 (execute-kbd-macro (kbd "i SPC foo <return> <return>"))
 :contents
 (tests-utils--multiline
  ""
  "builtins.trace_|_"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "builtins.trace (\"foo = \" + builtins.toString foo) _|_"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-import-1
 :action
 (execute-kbd-macro (kbd "i i m SPC"))
 :contents
 (tests-utils--multiline
  ""
  "_|_"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "import _|_"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-import-2
 :action
 (execute-kbd-macro (kbd "i i SPC"))
 :contents
 (tests-utils--multiline
  ""
  "_|_"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "import _|_"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-import-3
 :action
 (execute-kbd-macro (kbd "i SPC i SPC = i SPC + i <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "foo_|_"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo i = i + _|_i"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-import-4
 :action
 (execute-kbd-macro (kbd "i SPC i m SPC = i m SPC + i m <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "foo_|_"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo im = im + i_|_m"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-import-5
 :action
 (execute-kbd-macro (kbd "i SPC i m p SPC = b a r SPC i m p SPC 1 <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "foo_|_"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo imp = bar imp _|_1"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-import-6a
 :action
 (execute-kbd-macro (kbd "i i q SPC F o o <tab> <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "_|_"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "import qualified Foo as_|_ F"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-import-6b
 :action
 (execute-kbd-macro (kbd "i i q SPC F o o <tab> BB <tab> <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "_|_"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "import qualified Foo as B_|_B"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-import--no-expansion-if-not-on-first-column-1
 :action
 (execute-kbd-macro (kbd "i i q SPC F o o <escape>"))
 :contents
 (tests-utils--multiline
  ""
  " _|_"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  " iq Fo_|_o"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-1
 :action
 (execute-kbd-macro (kbd "i # # SPC u n p a c k <return>"))
 :contents
 (tests-utils--multiline
  ""
  "_|_"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "{-# UNPACK #-}_|_"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-2a
 :action
 (execute-kbd-macro (kbd "i # # SPC u n p a c k <return>"))
 :contents
 (tests-utils--multiline
  ""
  "_|_"
  "foo :: Int -> Int"
  "foo x = x * x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "{-# UNPACK #-}_|_"
  "foo :: Int -> Int"
  "foo x = x * x"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-2b
 :action
 (execute-kbd-macro (kbd "i # # SPC u n p a c k <return>"))
 :contents
 (tests-utils--multiline
  ""
  "_|_"
  "-- | A function with haddoc docs"
  "foo :: Int -> Int"
  "foo x = x * x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "{-# UNPACK #-}_|_"
  "-- | A function with haddoc docs"
  "foo :: Int -> Int"
  "foo x = x * x"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-2c
 :action
 (execute-kbd-macro (kbd "i # # SPC i n l i n e <return> <tab>"))
 :contents
 (tests-utils--multiline
  ""
  "bar root ="
  "  myFold"
  "    Nothing"
  "    (\\absPath _ _ -> pure (Just absPath))"
  "    (Just root)"
  ""
  "_|_"
  "-- | A function with haddoc docs"
  "--"
  "-- more docs"
  "foo :: Int -> Int"
  "foo x = x * x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "bar root ="
  "  myFold"
  "    Nothing"
  "    (\\absPath _ _ -> pure (Just absPath))"
  "    (Just root)"
  ""
  "{-# INLINE foo #-}_|_"
  "-- | A function with haddoc docs"
  "--"
  "-- more docs"
  "foo :: Int -> Int"
  "foo x = x * x"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-2d
 :action
 (execute-kbd-macro (kbd "i # # SPC i n l i n e <return> <tab>"))
 :contents
 (tests-utils--multiline
  ""
  "_|_"
  "-- | General form of gathering directory contents."
  "--"
  "-- Treats symlinks the same as regular files and directories. Folding functions can"
  "-- decide how to handle symlinks."
  "listContentsRecFold"
  "  :: forall f a. Foldable f"
  "  => Maybe Int"
  "  -- ^ Depth limit if specified, negative values treated the same as positive ones."
  "  -> (OsPath -> Rel OsPath -> Streaming.FileType -> (IO [a] -> IO [a]) -> IO [a] -> IO [a])"
  "  -- ^ Fold directory by running passed IO action that will scan its contents."
  "  -- Can ignore the action to avoid traversing the directory."
  "  -> (OsPath -> Rel OsPath -> Streaming.FileType -> IO (Maybe a))"
  "  -- ^ What to do with file"
  "  -> f OsPath"
  "  -- ^ Roots to search in, either absolute or relative"
  "  -> IO [a]"
  "listContentsRecFold depthLimit foldDir filePred = undefined")
 :expected-value
 (tests-utils--multiline
  ""
  "{-# INLINE listContentsRecFold #-}_|_"
  "-- | General form of gathering directory contents."
  "--"
  "-- Treats symlinks the same as regular files and directories. Folding functions can"
  "-- decide how to handle symlinks."
  "listContentsRecFold"
  "  :: forall f a. Foldable f"
  "  => Maybe Int"
  "  -- ^ Depth limit if specified, negative values treated the same as positive ones."
  "  -> (OsPath -> Rel OsPath -> Streaming.FileType -> (IO [a] -> IO [a]) -> IO [a] -> IO [a])"
  "  -- ^ Fold directory by running passed IO action that will scan its contents."
  "  -- Can ignore the action to avoid traversing the directory."
  "  -> (OsPath -> Rel OsPath -> Streaming.FileType -> IO (Maybe a))"
  "  -- ^ What to do with file"
  "  -> f OsPath"
  "  -- ^ Roots to search in, either absolute or relative"
  "  -> IO [a]"
  "listContentsRecFold depthLimit foldDir filePred = undefined"))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-3
 :action
 (execute-kbd-macro (kbd "i # s c c SPC 1 2 3 <tab> <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "foo x = do"
  "  bar (_|_ x + 1) y \"foo\""
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x = do"
  "  bar ({-# SCC \"123\" #-_|_} x + 1) y \"foo\""
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-4
 :action
 (execute-kbd-macro (kbd "i h p l n SPC"))
 :contents
 (tests-utils--multiline
  ""
  "foo x = do"
  "  bar (_|_ x + 1) y \"foo\""
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x = do"
  "  bar (hPutStrLn_|_ x + 1) y \"foo\""
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-5
 :action
 (execute-kbd-macro (kbd "i h p l n SPC"))
 :contents
 (tests-utils--multiline
  ""
  "foo x = do"
  "  bar (x + 1) y \"foo\""
  "  _|_"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x = do"
  "  bar (x + 1) y \"foo\""
  "  hPutStrLn _|_"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-6
 :action
 (execute-kbd-macro (kbd "i p n SPC $"))
 :contents
 (tests-utils--multiline
  ""
  "foo x = _|_do"
  "  bar (x + 1) y \"foo\""
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x = putStrLn $ _|_do"
  "  bar (x + 1) y \"foo\""
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-7
 :action
 (execute-kbd-macro (kbd "i i m p o r t s SPC"))
 :contents
 (tests-utils--multiline
  ""
  "_|_"
  "foo x = do"
  "  bar (x + 1) y \"foo\""
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "import Data.Set (Set)"
  "import qualified Data.Set as S_|_"
  "foo x = do"
  "  bar (x + 1) y \"foo\""
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-7a
 :action
 (progn
   (haskell-ext-tracking-mode +1)
   (should (haskell-ext-tracking-have-import-qualified-post?))
   (execute-kbd-macro (kbd "i i m p o r t s SPC")))
 :contents
 (tests-utils--multiline
  ""
  "{-# LANGUAGE ImportQualifiedPost #-}"
  "_|_"
  "foo x = do"
  "  bar (x + 1) y \"foo\""
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "{-# LANGUAGE ImportQualifiedPost #-}"
  "import Data.Set (Set)"
  "import Data.Set qualified as S_|_"
  "foo x = do"
  "  bar (x + 1) y \"foo\""
  "")
 :fresh-buffer t)

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-8
 :action
 (execute-kbd-macro (kbd "i # # SPC i n l i n <return> \( + + + <tab> <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "_|_"
  "(+++) :: Int -> Int"
  "(+++) x y = x + y"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "{-# INLINE (+++) #-_|_}"
  "(+++) :: Int -> Int"
  "(+++) x y = x + y"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-9
 :action
 (execute-kbd-macro (kbd "i p p i n f o SPC h e a d e r <return> x <return> y <return> <return>"))
 :contents
 (tests-utils--multiline
  ""
  "foo x = do"
  "  _|_"
  "  bar x"
  "")
 :expected-value
 (tests-utils--multiline
  "{-# LANGUAGE OverloadedStrings #-}"
  ""
  "import qualified Debug.Trace"
  "import qualified Prettyprinter.Combinators as PP"
  "import Prettyprinter.Instances ()"
  ""
  "foo x = do"
  "  (\\result ->"
  "    Debug.Trace.trace"
  "      (PP.renderString $ PP.ppDictHeader \"header\""
  "        [ \"x\"      PP.--> x"
  "        , \"y\"      PP.--> y"
  "        , \"result\" PP.--> result"
  "        ])"
  "      result) $_|_"
  "  bar x"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-9a
 :action
 (execute-kbd-macro (kbd "i p p i n f o SPC h e a d e r <return> x <return> y <return> <return>"))
 :contents
 (tests-utils--multiline
  "import Data.List"
  ""
  "foo x = do"
  "  _|_"
  "  bar x"
  "")
 :expected-value
 (tests-utils--multiline
  "{-# LANGUAGE OverloadedStrings #-}"
  ""
  "import qualified Debug.Trace"
  "import qualified Prettyprinter.Combinators as PP"
  "import Prettyprinter.Instances ()"
  ""
  "import Data.List"
  ""
  "foo x = do"
  "  (\\result ->"
  "    Debug.Trace.trace"
  "      (PP.renderString $ PP.ppDictHeader \"header\""
  "        [ \"x\"      PP.--> x"
  "        , \"y\"      PP.--> y"
  "        , \"result\" PP.--> result"
  "        ])"
  "      result) $_|_"
  "  bar x"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-10
 :action
 (execute-kbd-macro (kbd "i p p i n f o SPC h e a d e r <return> x <return> y <return> <return>"))
 :contents
 (tests-utils--multiline
  "{-# LANGUAGE OverloadedStrings #-}"
  ""
  "import Prettyprinter.Combinators"
  "import Debug.Trace"
  ""
  "foo x = do"
  "  _|_"
  "  bar x"
  "")
 :expected-value
 (tests-utils--multiline
  "{-# LANGUAGE OverloadedStrings #-}"
  ""
  "import qualified Debug.Trace"
  "import qualified Prettyprinter.Combinators as PP"
  "import Prettyprinter.Instances ()"
  ""
  "import Prettyprinter.Combinators"
  "import Debug.Trace"
  ""
  "foo x = do"
  "  (\\result ->"
  "    Debug.Trace.trace"
  "      (PP.renderString $ PP.ppDictHeader \"header\""
  "        [ \"x\"      PP.--> x"
  "        , \"y\"      PP.--> y"
  "        , \"result\" PP.--> result"
  "        ])"
  "      result) $_|_"
  "  bar x"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-11
 :action
 (execute-kbd-macro (kbd "i p p i n f o m SPC h e a d e r <return> x <return> y <return> <return>"))
 :contents
 (tests-utils--multiline
  "{-# LANGUAGE OverloadedStrings #-}"
  ""
  "import Prettyprinter.Combinators"
  "import Debug.Trace"
  ""
  "foo x = do"
  "  _|_"
  "  bar x"
  "")
 :expected-value
 (tests-utils--multiline
  "{-# LANGUAGE OverloadedStrings #-}"
  ""
  "import qualified Debug.Trace"
  "import qualified Prettyprinter.Combinators as PP"
  "import Prettyprinter.Instances ()"
  ""
  "import Prettyprinter.Combinators"
  "import Debug.Trace"
  ""
  "foo x = do"
  "  Debug.Trace.traceM $ PP.renderString $ PP.ppDictHeader \"header\""
  "    [ \"x\" PP.--> x"
  "    , \"y\" PP.--> y"
  "    ]_|_"
  "  bar x"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-12
 :action
 (execute-kbd-macro (kbd "i t r a c e SPC x <return> y <return> <return>"))
 :contents
 (tests-utils--multiline
  "{-# LANGUAGE OverloadedStrings #-}"
  ""
  "import Debug.Trace"
  ""
  "foo x = do"
  "  _|_"
  "  bar x"
  "")
 :expected-value
 (tests-utils--multiline
  "{-# LANGUAGE OverloadedStrings #-}"
  ""
  "import qualified Debug.Trace"
  ""
  "import Debug.Trace"
  ""
  "foo x = do"
  "  Debug.Trace.trace (\"x = \" ++ show x ++ \", y = \" ++ show y) $ _|_"
  "  bar x"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-13
 :action
 (execute-kbd-macro (kbd "i t r a c e m SPC x <return> y <return> <return>"))
 :contents
 (tests-utils--multiline
  "{-# LANGUAGE OverloadedStrings #-}"
  ""
  "import Debug.Trace"
  ""
  "foo x = do"
  "  _|_"
  "  bar x"
  "")
 :expected-value
 (tests-utils--multiline
  "{-# LANGUAGE OverloadedStrings #-}"
  ""
  "import qualified Debug.Trace"
  ""
  "import Debug.Trace"
  ""
  "foo x = do"
  "  Debug.Trace.traceM $ \"x = \" ++ show x ++ \", y = \" ++ show y_|_"
  "  bar x"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode)
 :name
 vim-tests/haskell-abbrev-14a
 :action
 (execute-kbd-macro (kbd "i i n f o m SPC x <return> y <return> <return>"))
 :contents
 (tests-utils--multiline
  "{-# LANGUAGE OverloadedStrings #-}"
  ""
  "foo x = do"
  "  _|_"
  "  bar x"
  "")
 :expected-value
 (tests-utils--multiline
  "{-# LANGUAGE OverloadedStrings #-}"
  ""
  "foo x = do"
  "  putStrLn $ \"x = \" ++ show x ++ \", y = \" ++ show y_|_"
  "  bar x"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-14b
 :action
 (execute-kbd-macro (kbd "i i n f o m SPC x <return> y <return> <return>"))
 :contents
 (tests-utils--multiline
  "{-# LANGUAGE OverloadedStrings #-}"
  ""
  "foo x = do"
  "  _|_"
  "  bar x"
  "")
 :expected-value
 (tests-utils--multiline
  "{-# LANGUAGE OverloadedStrings #-}"
  ""
  "foo x = do"
  "  putStrLn $ \"x = \" ++ show x ++ \", y = \" ++ show y_|_"
  "  bar x"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-15
 :action
 (execute-kbd-macro (kbd "i SPC - W n o - o r p h a <return> <tab>"))
 :contents
 (tests-utils--multiline
  ""
  "foo :: a -> a"
  "foo x = x"
  ""
  "#o_|_"
  ""
  "-- Comment 1"
  ""
  "-- Comment 2"
  ""
  "(>>=) :: a -> a"
  "(>>=) x = x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo :: a -> a"
  "foo x = x"
  ""
  "{-# OPTIONS_GHC -Wno-orphans #-}_|_"
  ""
  "-- Comment 1"
  ""
  "-- Comment 2"
  ""
  "(>>=) :: a -> a"
  "(>>=) x = x"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-should-expand-only-on-full-abbrev-1
 :action
 (execute-kbd-macro (kbd "i SPC = b a r <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "foo pinfo_|_"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo pinfo = ba_|_r"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-should-expand-only-on-full-abbrev-2
 :action
 (execute-kbd-macro (kbd "i SPC = b a r <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "foo myppinfo_|_"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo myppinfo = ba_|_r"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-pragma-1
 :action
 (execute-kbd-macro (kbd "i SPC S C C <return> f o o b a r <tab>"))
 :contents
 (tests-utils--multiline
  ""
  "##_|_"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "{-# SCC \"foobar\" #-}_|_"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-pragma-2
 :action
 (execute-kbd-macro (kbd "i SPC unpack <return>"))
 :contents
 (tests-utils--multiline
  ""
  "##_|_"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "{-# UNPACK #-}_|_"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-pragma-3
 :action
 (execute-kbd-macro (kbd "i SPC i n line <return> foobar <tab>"))
 :contents
 (tests-utils--multiline
  ""
  "##_|_"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "{-# INLINE foobar #-}_|_"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-pragma-4a
 :action
 (execute-kbd-macro (kbd "i SPC language <return> overstr <return> <tab>"))
 :contents
 (tests-utils--multiline
  ""
  "##_|_"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "{-# LANGUAGE OverloadedStrings #-}_|_"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-pragma-4b
 :action
 (execute-kbd-macro (kbd "i SPC overstr <return> <tab>"))
 :contents
 (tests-utils--multiline
  ""
  "#l_|_"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "{-# LANGUAGE OverloadedStrings #-}_|_"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-pragma-4c
 :action
 (execute-kbd-macro (kbd "i SPC overstr <return> <tab>"))
 :contents
 (tests-utils--multiline
  "#l_|_"
  "")
 :expected-value
 (tests-utils--multiline
  "{-# LANGUAGE OverloadedStrings #-}_|_"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-pragma-5
 :action
 (execute-kbd-macro (kbd "i SPC i n l <return> <tab>"))
 :contents
 (tests-utils--multiline
  ""
  "##_|_"
  "foo :: a -> a"
  "foo x = x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "{-# INLINE foo #-}_|_"
  "foo :: a -> a"
  "foo x = x"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-pragma-5a
 :action
 (execute-kbd-macro (kbd "i SPC i n l <return> <tab>"))
 :contents
 (tests-utils--multiline
  ""
  "  ##_|_"
  "foo :: a -> a"
  "foo x = x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "  {-# INLINE foo #-}_|_"
  "foo :: a -> a"
  "foo x = x"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-pragma-5b
 :action
 (execute-kbd-macro (kbd "i SPC i n l <return> <tab>"))
 :contents
 (tests-utils--multiline
  ""
  "\t\t##_|_"
  "foo :: a -> a"
  "foo x = x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "\t\t{-# INLINE foo #-}_|_"
  "foo :: a -> a"
  "foo x = x"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-pragma-5c
 :action
 (execute-kbd-macro (kbd "i SPC i n l <return> <tab>"))
 :contents
 (tests-utils--multiline
  ""
  "##_|_"
  "-- Comment"
  "foo :: a -> a"
  "foo x = x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "{-# INLINE foo #-}_|_"
  "-- Comment"
  "foo :: a -> a"
  "foo x = x"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-pragma-5d
 :action
 (execute-kbd-macro (kbd "i SPC i n l <return> <tab>"))
 :contents
 (tests-utils--multiline
  ""
  "##_|_"
  "-- Comment 1"
  "-- Comment 2"
  "foo :: a -> a"
  "foo x = x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "{-# INLINE foo #-}_|_"
  "-- Comment 1"
  "-- Comment 2"
  "foo :: a -> a"
  "foo x = x"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-pragma-5e
 :action
 (execute-kbd-macro (kbd "i SPC i n l <return> <tab>"))
 :contents
 (tests-utils--multiline
  ""
  "##_|_"
  "-- | Haddock docs 1"
  "foo :: a -> a"
  "foo x = x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "{-# INLINE foo #-}_|_"
  "-- | Haddock docs 1"
  "foo :: a -> a"
  "foo x = x"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-pragma-5f
 :action
 (execute-kbd-macro (kbd "i SPC i n l <return> <tab>"))
 :contents
 (tests-utils--multiline
  ""
  "##_|_"
  "-- | Haddock docs 1"
  "-- Haddock docs 2"
  "foo :: a -> a"
  "foo x = x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "{-# INLINE foo #-}_|_"
  "-- | Haddock docs 1"
  "-- Haddock docs 2"
  "foo :: a -> a"
  "foo x = x"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-pragma-5g
 :action
 (execute-kbd-macro (kbd "i SPC i n l <return> <tab>"))
 :contents
 (tests-utils--multiline
  ""
  "##_|_"
  "-- | Haddock docs 1"
  "-- Haddock docs 2"
  ""
  "foo :: a -> a"
  "foo x = x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "{-# INLINE foo #-}_|_"
  "-- | Haddock docs 1"
  "-- Haddock docs 2"
  ""
  "foo :: a -> a"
  "foo x = x"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-pragma-5h
 :action
 (execute-kbd-macro (kbd "i SPC i n l <return> <tab>"))
 :contents
 (tests-utils--multiline
  ""
  "##_|_"
  ""
  "-- Comment 1"
  ""
  "-- Comment 2"
  ""
  "foo :: a -> a"
  "foo x = x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "{-# INLINE foo #-}_|_"
  ""
  "-- Comment 1"
  ""
  "-- Comment 2"
  ""
  "foo :: a -> a"
  "foo x = x"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-pragma-6a
 :action
 (execute-kbd-macro (kbd "i # # SPC <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "-- Glushkov construction of glob patterns."
  "data PatternF a"
  "  = Star"
  "  | Sym _|_!Char"
  "  | Or a a"
  "  | Seq a a"
  "  deriving (Eq, Ord, Show, Foldable, Traversable, Generic, Generic1)"
  "  deriving Pretty via PPGeneric (PatternF a)"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "-- Glushkov construction of glob patterns."
  "data PatternF a"
  "  = Star"
  "  | Sym {-# UNPACK #-_|_} !Char"
  "  | Or a a"
  "  | Seq a a"
  "  deriving (Eq, Ord, Show, Foldable, Traversable, Generic, Generic1)"
  "  deriving Pretty via PPGeneric (PatternF a)"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-pragma-6b
 :action
 (execute-kbd-macro (kbd "i SPC <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "-- Glushkov construction of glob patterns."
  "data PatternF a"
  "  = Star"
  "  | Sym ##_|_ !Char"
  "  | Or a a"
  "  | Seq a a"
  "  deriving (Eq, Ord, Show, Foldable, Traversable, Generic, Generic1)"
  "  deriving Pretty via PPGeneric (PatternF a)"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "-- Glushkov construction of glob patterns."
  "data PatternF a"
  "  = Star"
  "  | Sym {-# UNPACK #-_|_} !Char"
  "  | Or a a"
  "  | Seq a a"
  "  deriving (Eq, Ord, Show, Foldable, Traversable, Generic, Generic1)"
  "  deriving Pretty via PPGeneric (PatternF a)"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-pragma-6c
 :action
 (execute-kbd-macro (kbd "i SPC <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "-- Glushkov construction of glob patterns."
  "data PatternF a"
  "  = Star"
  "  | Sym##_|_ !Char"
  "  | Or a a"
  "  | Seq a a"
  "  deriving (Eq, Ord, Show, Foldable, Traversable, Generic, Generic1)"
  "  deriving Pretty via PPGeneric (PatternF a)"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "-- Glushkov construction of glob patterns."
  "data PatternF a"
  "  = Star"
  "  | Sym##_|_  !Char"
  "  | Or a a"
  "  | Seq a a"
  "  deriving (Eq, Ord, Show, Foldable, Traversable, Generic, Generic1)"
  "  deriving Pretty via PPGeneric (PatternF a)"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-pragma-7a
 :action
 (execute-kbd-macro (kbd "i SPC <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "data Foo = Foo"
  "  { bar      :: Int"
  "  , baz##_|_ :: Map String Double"
  "  , decombobulate :: Colour"
  "  }"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "data Foo = Foo"
  "  { bar      :: Int"
  "  , baz##_|_  :: Map String Double"
  "  , decombobulate :: Colour"
  "  }"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-pragma-7b
 :action
 (execute-kbd-macro (kbd "i # SPC <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "data Foo = Foo"
  "  { bar      :: Int"
  "  , baz#_|_ :: Map String Double"
  "  , decombobulate :: Colour"
  "  }"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "data Foo = Foo"
  "  { bar      :: Int"
  "  , baz# #_|_  :: Map String Double"
  "  , decombobulate :: Colour"
  "  }"
  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-only*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-pragma-7c
 :action
 (progn
   (haskell-ext-tracking--update!)
   (should (haskell-ext-tracking-have-magic-hash?))
   (execute-kbd-macro (kbd "i # SPC <escape>")))
 :contents
 (tests-utils--multiline
  "{-# LANGUAGE MagicHash #-}"
  ""
  "data Foo = Foo"
  "  { bar      :: Int"
  "  , baz#_|_ :: Map String Double"
  "  , decombobulate :: Colour"
  "  }"
  "")
 :expected-value
 (tests-utils--multiline
  "{-# LANGUAGE MagicHash #-}"
  ""
  "data Foo = Foo"
  "  { bar      :: Int"
  "  , baz##_|_  :: Map String Double"
  "  , decombobulate :: Colour"
  "  }"
  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-only*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-pragma-8a
 :action
 (execute-kbd-macro (kbd "i SPC i n l <return> <tab>"))
 :contents
 (tests-utils--multiline
  ""
  "##_|_"
  ""
  "-- Comment 1"
  ""
  "-- Comment 2"
  ""
  "(>>=) :: a -> a"
  "(>>=) x = x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "{-# INLINE (>>=) #-}_|_"
  ""
  "-- Comment 1"
  ""
  "-- Comment 2"
  ""
  "(>>=) :: a -> a"
  "(>>=) x = x"
  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-only*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-pragma-8b
 :action
 (execute-kbd-macro (kbd "i SPC i n l <return> <tab>"))
 :contents
 (tests-utils--multiline
  ""
  "foo :: a -> a"
  "foo x = x"
  ""
  "##_|_"
  ""
  "-- Comment 1"
  ""
  "-- Comment 2"
  ""
  "(>>=) :: a -> a"
  "(>>=) x = x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo :: a -> a"
  "foo x = x"
  ""
  "{-# INLINE (>>=) #-}_|_"
  ""
  "-- Comment 1"
  ""
  "-- Comment 2"
  ""
  "(>>=) :: a -> a"
  "(>>=) x = x"
  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-only*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-pragma-9
 :action
 (execute-kbd-macro (kbd "i SPC o p a q <return> <tab>"))
 :contents
 (tests-utils--multiline
  ""
  "##_|_"
  "foo :: a -> a"
  "foo x = x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "{-# OPAQUE foo #-}_|_"
  "foo :: a -> a"
  "foo x = x"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-pragma--no-expansion-if-not-on-empty-line-1
 :action
 (execute-kbd-macro (kbd "i SPC <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "-- ##_|_"
  "foo :: a -> a"
  "foo x = x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "-- ##_|_ "
  "foo :: a -> a"
  "foo x = x"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-pragma--no-expansion-if-not-on-empty-line-1a
 :action
 (execute-kbd-macro (kbd "i SPC <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "x = y ##_|_"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "x = y ##_|_ "
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-pragma--no-expansion-if-not-on-empty-line-1b
 :action
 (execute-kbd-macro (kbd "i SPC"))
 :contents
 (tests-utils--multiline
  ""
  "test = decombobulate"
  "   ##_|_ baz"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "test = decombobulate"
  "   ## _|_ baz"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-pragma--no-expansion-if-not-on-empty-line-2
 :action
 (execute-kbd-macro (kbd "i # # p r e t t y SPC f o o <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "foo :: a -> a"
  "foo x = x_|_"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo :: a -> a"
  "foo x = x ## pretty fo_|_o"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-pragma--expands-in-instance-1
 :action
 (execute-kbd-macro (kbd "i # # SPC o v e r l a p p i n g <return>"))
 :contents
 (tests-utils--multiline
  ""
  "instance _|_ Pretty a => PPGenericOverride a where"
  "  ppGenericOverride = compositeMetaDoc . pretty"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "instance {-# OVERLAPPING #-}_|_ Pretty a => PPGenericOverride a where"
  "  ppGenericOverride = compositeMetaDoc . pretty"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-pragma--expands-in-data-1a
 :action
 (execute-kbd-macro (kbd "i SPC"))
 :contents
 (tests-utils--multiline
  ""
  "data DirStream = DirStream"
  "  { dsHandle   :: ##_|_ !Raw.DirStream"
  "  , dsIsClosed :: !Counter"
  "  , dsPath     :: OsPath"
  "  }"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "data DirStream = DirStream"
  "  { dsHandle   :: {-# UNPACK #-}_|_ !Raw.DirStream"
  "  , dsIsClosed :: !Counter"
  "  , dsPath     :: OsPath"
  "  }"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode)
 :name
 vim-tests/haskell-abbrev-pragma--expands-in-data-1b
 :action
 (execute-kbd-macro (kbd "i SPC u n p a c k <return>"))
 :contents
 (tests-utils--multiline
  ""
  "data DirStream = DirStream"
  "  { dsHandle   ::"
  "      ##_|_ !Raw.DirStream"
  "  , dsIsClosed :: !Counter"
  "  , dsPath     :: OsPath"
  "  }"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "data DirStream = DirStream"
  "  { dsHandle   ::"
  "      {-# UNPACK #-}_|_ !Raw.DirStream"
  "  , dsIsClosed :: !Counter"
  "  , dsPath     :: OsPath"
  "  }"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-pragma--expands-in-data-1b
 :action
 (execute-kbd-macro (kbd "i SPC"))
 :contents
 (tests-utils--multiline
  ""
  "data DirStream = DirStream"
  "  { dsHandle   ::"
  "      ##_|_ !Raw.DirStream"
  "  , dsIsClosed :: !Counter"
  "  , dsPath     :: OsPath"
  "  }"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "data DirStream = DirStream"
  "  { dsHandle   ::"
  "      {-# UNPACK #-}_|_ !Raw.DirStream"
  "  , dsIsClosed :: !Counter"
  "  , dsPath     :: OsPath"
  "  }"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-pragma--expands-in-import-1a
 :action
 (execute-kbd-macro (kbd "i SPC"))
 :contents
 (tests-utils--multiline
  ""
  "import ##_|_ Foo"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "import {-# SOURCE #-}_|_ Foo"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-pragma--expands-in-import-1b
 :action
 (execute-kbd-macro (kbd "i SPC"))
 :contents
 (tests-utils--multiline
  ""
  "import ## _|_Foo"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "import {-# SOURCE #-}_|_ Foo"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-abbrev-pragma--expands-in-import-1c
 :action
 (execute-kbd-macro (kbd "i SPC"))
 :contents
 (tests-utils--multiline
  ""
  "import ##_|_Foo"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "import {-# SOURCE #-}_|_ Foo"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-insert-single-quote-1
 :action
 (execute-kbd-macro (kbd "i '"))
 :contents
 (tests-utils--multiline
  ""
  "foo x_|_ = do"
  "  bar (x + 1) y"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x'_|_ = do"
  "  bar (x + 1) y"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-insert-single-quote-2
 :action
 (execute-kbd-macro (kbd "i '"))
 :contents
 (tests-utils--multiline
  ""
  "foo x = do"
  "  bar (x + 1) y _|_"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x = do"
  "  bar (x + 1) y '_|_'"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-insert-single-quote-3a
 :action
 (execute-kbd-macro (kbd "i '"))
 :contents
 (tests-utils--multiline
  ""
  "foo x = do"
  "  bar (x + 1) y \"_|_\""
  "")
 :expected-value
 (if (platform-use? 'home)
     (tests-utils--multiline
      ""
      "foo x = do"
      "  bar (x + 1) y \"’_|_\""
      "")
   (tests-utils--multiline
      ""
      "foo x = do"
      "  bar (x + 1) y \"'_|_\""
      "")))

(vim-tests--default-test-buffer-contents-many-inputs-and-actions*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :inputs
 ((:name
   vim-tests/haskell-insert-single-quote-3b
   :action
   (execute-kbd-macro (kbd "i C-'"))
   :contents
   (tests-utils--multiline
    ""
    "foo x = do"
    "  bar (x + 1) y \"_|_\""
    ""))
  (:name
   vim-tests/haskell-insert-single-quote-3c
   :action
   (execute-kbd-macro (kbd "i C-u '"))
   :contents
   (tests-utils--multiline
    ""
    "foo x = do"
    "  bar (x + 1) y \"_|_\""
    "")))
 :expected-value
 (tests-utils--multiline
  ""
  "foo x = do"
  "  bar (x + 1) y \"'_|_\""
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-insert-single-quote-4a
 :action
 (execute-kbd-macro (kbd "i '"))
 :contents
 (tests-utils--multiline
  ""
  "-- _|_"
  "foo x = do"
  "  bar (x + 1) y \"foo\""
  "")
 :expected-value
 (if (platform-use? 'home)
     (tests-utils--multiline
      ""
      "-- ‘_|_"
      "foo x = do"
      "  bar (x + 1) y \"foo\""
      "")
   (tests-utils--multiline
    ""
    "-- '_|_"
    "foo x = do"
    "  bar (x + 1) y \"foo\""
    "")))

(vim-tests--default-test-buffer-contents-many-inputs-and-actions*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :inputs
 ((:name
   vim-tests/haskell-insert-single-quote-4b
   :action
   (execute-kbd-macro (kbd "i C-'"))
   :contents
   (tests-utils--multiline
    ""
    "-- _|_"
    "foo x = do"
    "  bar (x + 1) y \"foo\""
    ""))
  (:name
   vim-tests/haskell-insert-single-quote-4c
   :action
   (execute-kbd-macro (kbd "i C-u '"))
   :contents
   (tests-utils--multiline
    ""
    "-- _|_"
    "foo x = do"
    "  bar (x + 1) y \"foo\""
    "")))
 :expected-value
 (tests-utils--multiline
  ""
  "-- '_|_"
  "foo x = do"
  "  bar (x + 1) y \"foo\""
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-insert-single-quote-in-comment-5a
 :action
 (execute-kbd-macro (kbd "i ' f o o ' SPC b a r <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "-- _|_"
  "foo x = do"
  "  bar (x + 1) y \"foo\""
  "")
 :expected-value
 (if (platform-use? 'home)
     (tests-utils--multiline
      ""
      "-- ‘foo’ ba_|_r"
      "foo x = do"
      "  bar (x + 1) y \"foo\""
      "")
   (tests-utils--multiline
    ""
    "-- 'foo' ba_|_r"
    "foo x = do"
    "  bar (x + 1) y \"foo\""
    "")))

(vim-tests--default-test-buffer-contents-many-inputs-and-actions*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :inputs
 ((:name
   vim-tests/haskell-insert-single-quote-in-comment-5b
   :action
   (execute-kbd-macro (kbd "i C-' f o o C-' SPC b a r <escape>"))
   :contents
   (tests-utils--multiline
    ""
    "-- _|_"
    "foo x = do"
    "  bar (x + 1) y \"foo\""
    ""))
  (:name
   vim-tests/haskell-insert-single-quote-in-comment-5c
   :action
   (execute-kbd-macro (kbd "i C-u ' f o o C-u ' SPC b a r <escape>"))
   :contents
   (tests-utils--multiline
    ""
    "-- _|_"
    "foo x = do"
    "  bar (x + 1) y \"foo\""
    "")))
 :expected-value
 (tests-utils--multiline
  ""
  "-- 'foo' ba_|_r"
  "foo x = do"
  "  bar (x + 1) y \"foo\""
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-insert-single-quote-in-string-6a
 :action
 (execute-kbd-macro (kbd "i ' f o o ' SPC b a r <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "xxx = \"foo _|_ bar\""
  "")
 :expected-value
 (if (platform-use? 'home)
     (tests-utils--multiline
      ""
      "xxx = \"foo ‘foo’ ba_|_r bar\""
      "")
   (tests-utils--multiline
    ""
    "xxx = \"foo 'foo' ba_|_r bar\""
    "")))

(vim-tests--default-test-buffer-contents-many-inputs-and-actions*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :inputs
 ((:name
   vim-tests/haskell-insert-single-quote-in-string-6b
   :action
   (execute-kbd-macro (kbd "i C-' f o o C-' SPC b a r <escape>"))
   :contents
   (tests-utils--multiline
    ""
    "xxx = \"foo _|_ bar\""
    ""))
  (:name
   vim-tests/haskell-insert-single-quote-in-string-6c
   :action
   (execute-kbd-macro (kbd "i C-u ' f o o C-u ' SPC b a r <escape>"))
   :contents
   (tests-utils--multiline
    ""
    "xxx = \"foo _|_ bar\""
    "")))
 :expected-value
 (tests-utils--multiline
  ""
  "xxx = \"foo 'foo' ba_|_r bar\""
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-insert-double-quote-1a
 :action
 (execute-kbd-macro (kbd "i \" f o o \" SPC b a r <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "xxx = \"foo _|_ bar\""
  "")
 :expected-value
 (if (platform-use? 'home)
     (tests-utils--multiline
      ""
      "xxx = \"foo “foo” ba_|_r bar\""
      "")
   (tests-utils--multiline
    ""
    "xxx = \"foo \\\"foo\\\" ba_|_r bar\""
    "")))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-insert-double-quote-1b
 :action
 (execute-kbd-macro (kbd "i C-\" f o o C-\" SPC b a r <escape>"))
 :contents
 (tests-utils--multiline
  ""
    "xxx = \"foo _|_ bar\""
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "xxx = \"foo \\\"foo\\\" ba_|_r bar\""
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-insert-double-quote-1c
 :action
 (execute-kbd-macro (kbd "i C-u \" f o o C-u \" SPC b a r <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "xxx = \"foo _|_ bar\""
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "xxx = \"foo \"foo\" ba_|_r bar\""
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-insert-double-quote-1d
 :action
 (execute-kbd-macro (kbd "i C-u C-\" f o o C-u C-\" SPC b a r <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "xxx = \"foo _|_ bar\""
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "xxx = \"foo “foo” ba_|_r bar\""
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-insert-paren-1
 :action
 (execute-kbd-macro (kbd "i \( x , y \) - > z <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "foo | any (\\_|_) = _"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo | any (\\(x, y) -> _|_z) = _"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-insert-paren-2
 :action
 (execute-kbd-macro (kbd "i \( \\ \( x , y <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "foo | any _|_ = _"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo | any (\\(x, _|_y)) = _"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-move-to-topmost-end-1
 :action
 (execute-kbd-macro (kbd "g h"))
 :contents
 (tests-utils--multiline
  ""
  "foo _|_x ="
  "  bar + 1 +"
  "    baz (quux x)"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x ="
  "  bar + 1 +"
  "    baz (quux x)_|_"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-move-to-topmost-end-2
 :action
 (execute-kbd-macro (kbd "g h"))
 :contents
 (tests-utils--multiline
  ""
  "foo :: Int -> _|_Int"
  "foo x ="
  "  bar + 1 +"
  "    baz (quux x)"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo :: Int -> Int"
  "foo x ="
  "  bar + 1 +"
  "    baz (quux x)_|_"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-move-to-topmost-end-3
 :action
 (execute-kbd-macro (kbd "g h"))
 :contents
 (tests-utils--multiline
  ""
  "foo :: Int -> _|_Int"
  "foo x ="
  ""
  "  bar + 1 +"
  ""
  "    baz (quux x)"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo :: Int -> Int"
  "foo x ="
  ""
  "  bar + 1 +"
  ""
  "    baz (quux x)_|_"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode)
 :name
 vim-tests/haskell-move-to-topmost-end-3a
 :action
 (execute-kbd-macro (kbd "g h"))
 :contents
 (tests-utils--multiline
  ""
  "foo :: Int -> _|_Int"
  ""
  "foo x ="
  ""
  "  bar + 1 +"
  ""
  "    baz (quux x)"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo :: Int -> Int_|_"
  ""
  "foo x ="
  ""
  "  bar + 1 +"
  ""
  "    baz (quux x)"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-move-to-topmost-end-3b
 :action
 (execute-kbd-macro (kbd "g h"))
 :contents
 (tests-utils--multiline
  ""
  "foo :: Int -> _|_Int"
  ""
  "foo x ="
  ""
  "  bar + 1 +"
  ""
  "    baz (quux x)"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo :: Int -> Int"
  ""
  "foo x ="
  ""
  "  bar + 1 +"
  ""
  "    baz (quux x)_|_"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-move-to-topmost-end-4
 :action
 (execute-kbd-macro (kbd "g h"))
 :contents
 (tests-utils--multiline
  ""
  "foo :: Int -> _|_Int"
  "foo x ="
  "#if FOO"
  "  bar + 1 +"
  "#else"
  "  bar + 2 +"
  "#endif"
  "    baz (quux x)"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo :: Int -> Int"
  "foo x ="
  "#if FOO"
  "  bar + 1 +"
  "#else"
  "  bar + 2 +"
  "#endif"
  "    baz (quux x)_|_"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode)
 :name
 vim-tests/haskell-move-to-topmost-start-1a
 :action
 (execute-kbd-macro (kbd "g t"))
 :contents
 (tests-utils--multiline
  ""
  "foo :: Int -> Int"
  "foo x ="
  "#if FOO"
  "  bar + 1 +"
  "#else"
  "  bar + 2 +_|_"
  "#endif"
  "    baz (quux x)"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo :: Int -> Int"
  "_|_foo x ="
  "#if FOO"
  "  bar + 1 +"
  "#else"
  "  bar + 2 +"
  "#endif"
  "    baz (quux x)"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-move-to-topmost-start-1b
 :action
 (execute-kbd-macro (kbd "g t"))
 :contents
 (tests-utils--multiline
  ""
  "foo :: Int -> Int"
  "foo x ="
  "#if FOO"
  "  bar + 1 +"
  "#else"
  "  bar + 2 +_|_"
  "#endif"
  "    baz (quux x)"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "_|_foo :: Int -> Int"
  "foo x ="
  "#if FOO"
  "  bar + 1 +"
  "#else"
  "  bar + 2 +"
  "#endif"
  "    baz (quux x)"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode)
 :name
 vim-tests/haskell-move-to-topmost-start-2a
 :action
 (execute-kbd-macro (kbd "g t"))
 :contents
 (tests-utils--multiline
  ""
  "foo :: Int -> Int"
  ""
  "foo x ="
  ""
  "  bar + 1 +"
  ""
  "    baz (quux _|_x)"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo :: Int -> Int"
  ""
  "_|_foo x ="
  ""
  "  bar + 1 +"
  ""
  "    baz (quux x)"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-move-to-topmost-start-2b
 :action
 (execute-kbd-macro (kbd "g t"))
 :contents
 (tests-utils--multiline
  ""
  "foo :: Int -> Int"
  ""
  "foo x ="
  ""
  "  bar + 1 +"
  ""
  "    baz (quux _|_x)"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "_|_foo :: Int -> Int"
  ""
  "foo x ="
  ""
  "  bar + 1 +"
  ""
  "    baz (quux x)"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-move-to-topmost-end-position-saving-1
 :action
 (execute-kbd-macro (kbd "g h M"))
 :contents
 (tests-utils--multiline
  ""
  "foo _|_x ="
  "  bar + 1 +"
  "    baz (quux x)"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo _|_x ="
  "  bar + 1 +"
  "    baz (quux x)"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-move-to-topmost-start-position-saving-1
 :action
 (execute-kbd-macro (kbd "g t M"))
 :contents
 (tests-utils--multiline
  ""
  "foo x ="
  "  bar + 1 +"
  "    baz (quux _|_x)"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x ="
  "  bar + 1 +"
  "    baz (quux _|_x)"
  ""))

(ert-deftest vim-tests/c-open-paren-1 ()
  (vim-tests--test-fresh-buffer-contents-init
      (c-mode)
      (execute-kbd-macro (kbd "i ( f o o + 1 ) ; <escape>"))
    (tests-utils--multiline
     ""
     "int main() {"
     "    int foo = 1;"
     "    int bar = baz_|_"
     "}"
     "")
    (tests-utils--multiline
     ""
     "int main() {"
     "    int foo = 1;"
     "    int bar = baz(foo+1)_|_;"
     "}"
     "")))

(ert-deftest vim-tests/rust-open-paren-1 ()
  (vim-tests--test-fresh-buffer-contents-init
      (rust-ts-mode)
      (execute-kbd-macro (kbd "i ( f o o + 1 ) ; <escape>"))
    (tests-utils--multiline
     ""
     "fn main() {"
     "    let foo = 1;"
     "    let bar = baz_|_"
     "}"
     "")
    (tests-utils--multiline
     ""
     "fn main() {"
     "    let foo = 1;"
     "    let bar = baz(foo + 1)_|_;"
     "}"
     "")))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-open-paren-in-export
 :action
 (execute-kbd-macro (kbd "i ( <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "module Foo"
  "  ( Bar_|_"
  "  , Baz"
  "  ) where"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "module Foo"
  "  ( Bar_|_()"
  "  , Baz"
  "  ) where"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-open-paren-in-import
 :action
 (execute-kbd-macro (kbd "i ( <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "import Foo (Bar_|_, Baz)"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "import Foo (Bar_|_(), Baz)"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-cmd-insert-line-below-1
 :action
 (execute-kbd-macro (kbd "o f o o <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "import Control.Monad"
  "import Data._|_List"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "import Control.Monad"
  "import Data.List"
  "fo_|_o"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-cmd-insert-line-below-2
 :action
 (execute-kbd-macro (kbd "o f o o <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "import Control.Monad"
  "-- import Data._|_List"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "import Control.Monad"
  "-- import Data.List"
  "-- fo_|_o"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-cmd-insert-line-below-3
 :action
 (execute-kbd-macro (kbd "o f o o <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "import Control.Monad"
  "--_|_ import Data.List"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "import Control.Monad"
  "-- import Data.List"
  "-- fo_|_o"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-cmd-insert-line-below-4
 :action
 (execute-kbd-macro (kbd "o f o o <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "import Control.Monad"
  "-_|_- import Data.List"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "import Control.Monad"
  "-- import Data.List"
  "-- fo_|_o"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-cmd-insert-line-below-5
 :action
 (execute-kbd-macro (kbd "o f o o <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "import Control.Monad"
  "_|_-- import Data.List"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "import Control.Monad"
  "-- import Data.List"
  "-- fo_|_o"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-cmd-insert-line-above-1
 :action
 (execute-kbd-macro (kbd "O f o o <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "import Control.Monad"
  "import Data._|_List"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "import Control.Monad"
  "fo_|_o"
  "import Data.List"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-cmd-insert-line-above-2
 :action
 (execute-kbd-macro (kbd "O f o o <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "import Control.Monad"
  "-- import Data._|_List"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "import Control.Monad"
  "-- fo_|_o"
  "-- import Data.List"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-cmd-insert-line-above-3
 :action
 (execute-kbd-macro (kbd "O f o o <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "import Control.Monad"
  "--_|_ import Data.List"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "import Control.Monad"
  "-- fo_|_o"
  "-- import Data.List"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-cmd-insert-line-above-4
 :action
 (execute-kbd-macro (kbd "O f o o <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "import Control.Monad"
  "-_|_- import Data.List"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "import Control.Monad"
  "-- fo_|_o"
  "-- import Data.List"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-cmd-insert-line-above-5
 :action
 (execute-kbd-macro (kbd "O f o o <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "import Control.Monad"
  "_|_-- import Data.List"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "import Control.Monad"
  "-- fo_|_o"
  "-- import Data.List"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-uncomment-region-1
 :action
 (execute-kbd-macro (kbd "j c u"))
 :contents
 (tests-utils--multiline
  ""
  "-- abc"
  ""
  "-- def"
  "--  xyz"
  "-- fo_|_o"
  "-- bar"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "-- abc"
  ""
  "def"
  " xyz"
  "fo_|_o"
  "bar"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-uncomment-region-2
 :action
 (execute-kbd-macro (kbd "j c u"))
 :contents
 (tests-utils--multiline
  ""
  "  -- abc"
  ""
  "  -- def"
  "  --  xyz"
  "  -- fo_|_o"
  "  -- bar"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "  -- abc"
  ""
  "  def"
  "   xyz"
  "  fo_|_o"
  "  bar"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-uncomment-selected-region-1
 :action
 (execute-kbd-macro (kbd "h V h h j c u"))
 :contents
 (tests-utils--multiline
  ""
  "-- _|_abc"
  "--  def"
  "-- xyz"
  "-- foo"
  "-- bar"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "-- abc"
  " def"
  "xyz"
  "_|_foo"
  "-- bar"
  "")
 :fresh-buffer t)

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-uncomment-selected-region-2
 :action
 (execute-kbd-macro (kbd "h V h h j c u"))
 :contents
 (tests-utils--multiline
  ""
  "  -- _|_abc"
  "  --  def"
  "  -- xyz"
  "  -- foo"
  "  -- bar"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "  -- abc"
  "   def"
  "  xyz"
  "  _|_foo"
  "  -- bar"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/pseudoparedit-1
 :action
 (execute-kbd-macro (kbd "i \("))
 :contents
 (tests-utils--multiline "" "foo_|_bar" "")
 :expected-value
 (tests-utils--multiline "" "foo (_|_) bar" ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/pseudoparedit-1a
 :action
 (execute-kbd-macro (kbd "i \("))
 :contents
 (tests-utils--multiline "" "foo _|_bar" "")
 :expected-value
 (tests-utils--multiline "" "foo (_|_) bar" ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/pseudoparedit-1b
 :action
 (execute-kbd-macro (kbd "i \("))
 :contents
 (tests-utils--multiline "" "foo_|_ bar" "")
 :expected-value
 (tests-utils--multiline "" "foo (_|_) bar" ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/pseudoparedit-1c
 :action
 (execute-kbd-macro (kbd "i \("))
 :contents
 (tests-utils--multiline "" "foo _|_ bar" "")
 :expected-value
 (tests-utils--multiline "" "foo (_|_) bar" ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode emacs-lisp-mode)
 :name
 vim-tests/pseudoparedit-2
 :action
 (execute-kbd-macro (kbd "i \["))
 :contents
 (tests-utils--multiline "" "foo_|_bar" "")
 :expected-value
 (tests-utils--multiline "" "foo [_|_] bar" ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode emacs-lisp-mode)
 :name
 vim-tests/pseudoparedit-2a
 :action
 (execute-kbd-macro (kbd "i \["))
 :contents
 (tests-utils--multiline "" "foo _|_bar" "")
 :expected-value
 (tests-utils--multiline "" "foo [_|_] bar" ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode emacs-lisp-mode)
 :name
 vim-tests/pseudoparedit-2b
 :action
 (execute-kbd-macro (kbd "i \["))
 :contents
 (tests-utils--multiline "" "foo_|_ bar" "")
 :expected-value
 (tests-utils--multiline "" "foo [_|_] bar" ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode emacs-lisp-mode)
 :name
 vim-tests/pseudoparedit-2c
 :action
 (execute-kbd-macro (kbd "i \["))
 :contents
 (tests-utils--multiline "" "foo _|_ bar" "")
 :expected-value
 (tests-utils--multiline "" "foo [_|_] bar" ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode c-mode rust-ts-mode emacs-lisp-mode)
 :name
 vim-tests/pseudoparedit-3
 :action
 (execute-kbd-macro (kbd "i \{"))
 :contents
 (tests-utils--multiline "" "foo_|_bar" "")
 :expected-value
 (tests-utils--multiline "" "foo{_|_}bar" ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode c-mode rust-ts-mode emacs-lisp-mode)
 :name
 vim-tests/pseudoparedit-3a
 :action
 (execute-kbd-macro (kbd "i \{"))
 :contents
 (tests-utils--multiline "" "foo _|_bar" "")
 :expected-value
 (tests-utils--multiline "" "foo {_|_}bar" ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode c-mode rust-ts-mode emacs-lisp-mode)
 :name
 vim-tests/pseudoparedit-3b
 :action
 (execute-kbd-macro (kbd "i \{"))
 :contents
 (tests-utils--multiline "" "foo_|_ bar" "")
 :expected-value
 (tests-utils--multiline "" "foo{_|_} bar" ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode c-mode rust-ts-mode emacs-lisp-mode)
 :name
 vim-tests/pseudoparedit-3c
 :action
 (execute-kbd-macro (kbd "i \{"))
 :contents
 (tests-utils--multiline "" "foo _|_ bar" "")
 :expected-value
 (tests-utils--multiline "" "foo {_|_} bar" ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/pseudoparedit-3
 :action
 (execute-kbd-macro (kbd "i \{"))
 :contents
 (tests-utils--multiline "" "foo_|_bar" "")
 :expected-value
 (tests-utils--multiline "" "foo {_|_} bar" ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/pseudoparedit-3a
 :action
 (execute-kbd-macro (kbd "i \{"))
 :contents
 (tests-utils--multiline "" "foo _|_bar" "")
 :expected-value
 (tests-utils--multiline "" "foo {_|_} bar" ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/pseudoparedit-3b
 :action
 (execute-kbd-macro (kbd "i \{"))
 :contents
 (tests-utils--multiline "" "foo_|_ bar" "")
 :expected-value
 (tests-utils--multiline "" "foo {_|_} bar" ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/pseudoparedit-3c
 :action
 (execute-kbd-macro (kbd "i \{"))
 :contents
 (tests-utils--multiline "" "foo _|_ bar" "")
 :expected-value
 (tests-utils--multiline "" "foo {_|_} bar" ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode emacs-lisp-mode)
 :name
 vim-tests/pseudoparedit-4
 :action
 (execute-kbd-macro (kbd "i \""))
 :contents
 (tests-utils--multiline "" "foo_|_bar" "")
 :expected-value
 (tests-utils--multiline "" "foo \"_|_\" bar" ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode emacs-lisp-mode)
 :name
 vim-tests/pseudoparedit-4a
 :action
 (execute-kbd-macro (kbd "i \""))
 :contents
 (tests-utils--multiline "" "foo _|_bar" "")
 :expected-value
 (tests-utils--multiline "" "foo \"_|_\" bar" ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode emacs-lisp-mode)
 :name
 vim-tests/pseudoparedit-4b
 :action
 (execute-kbd-macro (kbd "i \""))
 :contents
 (tests-utils--multiline "" "foo_|_ bar" "")
 :expected-value
 (tests-utils--multiline "" "foo \"_|_\" bar" ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode emacs-lisp-mode)
 :name
 vim-tests/pseudoparedit-4c
 :action
 (execute-kbd-macro (kbd "i \""))
 :contents
 (tests-utils--multiline "" "foo _|_ bar" "")
 :expected-value
 (tests-utils--multiline "" "foo \"_|_\" bar" ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/pseudoparedit-5
 :action
 (execute-kbd-macro (kbd "i \("))
 :contents
 (tests-utils--multiline "" "foo_|_bar" "")
 :expected-value
 (tests-utils--multiline "" "foo (_|_) bar" ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/pseudoparedit-5a
 :action
 (execute-kbd-macro (kbd "i \("))
 :contents
 (tests-utils--multiline "" "foo _|_bar" "")
 :expected-value
 (tests-utils--multiline "" "foo (_|_) bar" ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/pseudoparedit-5b
 :action
 (execute-kbd-macro (kbd "i \("))
 :contents
 (tests-utils--multiline "" "foo_|_ bar" "")
 :expected-value
 (tests-utils--multiline "" "foo (_|_) bar" ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/pseudoparedit-5c
 :action
 (execute-kbd-macro (kbd "i \("))
 :contents
 (tests-utils--multiline "" "foo _|_ bar" "")
 :expected-value
 (tests-utils--multiline "" "foo (_|_) bar" ""))


(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode c-mode rust-ts-mode)
 :name
 vim-tests/pseudoparedit-6
 :action
 (execute-kbd-macro (kbd "i \["))
 :contents
 (tests-utils--multiline "" "foo_|_bar" "")
 :expected-value
 (tests-utils--multiline "" "foo[_|_]bar" ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode c-mode rust-ts-mode)
 :name
 vim-tests/pseudoparedit-6a
 :action
 (execute-kbd-macro (kbd "i \["))
 :contents
 (tests-utils--multiline "" "foo _|_bar" "")
 :expected-value
 (tests-utils--multiline "" "foo [_|_]bar" ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode c-mode rust-ts-mode)
 :name
 vim-tests/pseudoparedit-6b
 :action
 (execute-kbd-macro (kbd "i \["))
 :contents
 (tests-utils--multiline "" "foo_|_ bar" "")
 :expected-value
 (tests-utils--multiline "" "foo[_|_] bar" ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode c-mode rust-ts-mode)
 :name
 vim-tests/pseudoparedit-6c
 :action
 (execute-kbd-macro (kbd "i \["))
 :contents
 (tests-utils--multiline "" "foo _|_ bar" "")
 :expected-value
 (tests-utils--multiline "" "foo [_|_] bar" ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode c-mode rust-ts-mode)
 :name
 vim-tests/pseudoparedit-8
 :action
 (execute-kbd-macro (kbd "i \""))
 :contents
 (tests-utils--multiline "" "foo_|_bar" "")
 :expected-value
 (tests-utils--multiline "" "foo\"_|_\"bar" ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode c-mode rust-ts-mode)
 :name
 vim-tests/pseudoparedit-8a
 :action
 (execute-kbd-macro (kbd "i \""))
 :contents
 (tests-utils--multiline "" "foo _|_bar" "")
 :expected-value
 (tests-utils--multiline "" "foo \"_|_\"bar" ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode c-mode rust-ts-mode)
 :name
 vim-tests/pseudoparedit-8b
 :action
 (execute-kbd-macro (kbd "i \""))
 :contents
 (tests-utils--multiline "" "foo_|_ bar" "")
 :expected-value
 (tests-utils--multiline "" "foo\"_|_\" bar" ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode c-mode rust-ts-mode)
 :name
 vim-tests/pseudoparedit-8c
 :action
 (execute-kbd-macro (kbd "i \""))
 :contents
 (tests-utils--multiline "" "foo _|_ bar" "")
 :expected-value
 (tests-utils--multiline "" "foo \"_|_\" bar" ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode c-mode rust-ts-mode)
 :name
 vim-tests/pseudoparedit-8d
 :action
 (execute-kbd-macro (kbd "i \" x \""))
 :contents
 (tests-utils--multiline "" "foo _|_ bar" "")
 :expected-value
 (tests-utils--multiline "" "foo \"x\"_|_ bar" ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/pseudoparedit-backspace-deletes-pairs-1
 :action
 (pseudoparedit-backspace)
 :contents
 (tests-utils--multiline "" "foo (_|_) bar" "")
 :expected-value
 (tests-utils--multiline "" "foo _|_ bar" ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/pseudoparedit-backspace-deletes-pairs-2
 :action
 (pseudoparedit-backspace)
 :contents
 (tests-utils--multiline "" "foo (_|_ ) bar" "")
 :expected-value
 (tests-utils--multiline "" "foo _|_ bar" ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/pseudoparedit-backspace-deletes-pairs-3
 :action
 (pseudoparedit-backspace)
 :contents
 (tests-utils--multiline "" "foo [_|_] bar" "")
 :expected-value
 (tests-utils--multiline "" "foo _|_ bar" ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/pseudoparedit-backspace-deletes-pairs-4
 :action
 (pseudoparedit-backspace)
 :contents
 (tests-utils--multiline "" "foo {_|_} bar" "")
 :expected-value
 (tests-utils--multiline "" "foo _|_ bar" ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/pseudoparedit-backspace-deletes-pairs-5
 :action
 (pseudoparedit-backspace)
 :contents
 (tests-utils--multiline "" "foo \"_|_\" bar" "")
 :expected-value
 (tests-utils--multiline "" "foo _|_ bar" ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/increment-at-point-1
 :action
 (execute-kbd-macro (kbd "+"))
 :contents
 (tests-utils--multiline "" "foo = _|_0 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = 1_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/increment-at-point-2
 :action
 (execute-kbd-macro (kbd "+"))
 :contents
 (tests-utils--multiline "" "foo = _|_0 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = 1_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/increment-at-point-3
 :action
 (execute-kbd-macro (kbd "+"))
 :contents
 (tests-utils--multiline "" "foo = 0_|_0 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = 01_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/increment-at-point-4
 :action
 (execute-kbd-macro (kbd "+"))
 :contents
 (tests-utils--multiline "" "foo = 0_|_1 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = 02_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/increment-at-point-5
 :action
 (execute-kbd-macro (kbd "+"))
 :contents
 (tests-utils--multiline "" "foo = _|_11 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = 12_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/increment-at-point-6
 :action
 (execute-kbd-macro (kbd "+"))
 :contents
 (tests-utils--multiline "" "foo = 1_|_1 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = 12_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/increment-at-point-7
 :action
 (execute-kbd-macro (kbd "+"))
 :contents
 (tests-utils--multiline "" "foo = 11_|_ + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = 12_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/increment-at-point-8
 :action
 (execute-kbd-macro (kbd "+"))
 :contents
 (tests-utils--multiline "" "foo = -11_|_ + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = -10_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/increment-at-point-9
 :action
 (execute-kbd-macro (kbd "+"))
 :contents
 (tests-utils--multiline "" "foo = -1_|_1 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = -10_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/increment-at-point-10
 :action
 (execute-kbd-macro (kbd "+"))
 :contents
 (tests-utils--multiline "" "foo = -_|_11 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = -10_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/increment-at-point-11a
 :action
 (execute-kbd-macro (kbd "+"))
 :contents
 (tests-utils--multiline "" "foo = _|_-11 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = -10_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/increment-at-point-11b
 :action
 (execute-kbd-macro (kbd "+"))
 :contents
 (tests-utils--multiline "" "foo = _|_-011 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = -010_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/increment-at-point-12
 :action
 (execute-kbd-macro (kbd "+"))
 :contents
 (tests-utils--multiline "" "foo = +11_|_ + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = +12_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/increment-at-point-13
 :action
 (execute-kbd-macro (kbd "+"))
 :contents
 (tests-utils--multiline "" "foo = +1_|_1 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = +12_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/increment-at-point-14
 :action
 (execute-kbd-macro (kbd "+"))
 :contents
 (tests-utils--multiline "" "foo = +_|_11 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = +12_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/increment-at-point-15
 :action
 (execute-kbd-macro (kbd "+"))
 :contents
 (tests-utils--multiline "" "foo = _|_+11 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = +12_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/increment-at-point-16
 :action
 (execute-kbd-macro (kbd "+"))
 :contents
 (tests-utils--multiline "" "foo = _|_+11.2e-5 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = +12_|_.2e-5 + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/increment-at-point-17
 :action
 (execute-kbd-macro (kbd "+"))
 :contents
 (tests-utils--multiline "" "foo = +11_|_.2e-5 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = +12_|_.2e-5 + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/increment-at-point-18
 :action
 (execute-kbd-macro (kbd "+"))
 :contents
 (tests-utils--multiline "" "foo = 2026-01-0_|_1 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = 2026-01-02_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/increment-at-point-is-repeatable-1
 :action
 (execute-kbd-macro (kbd "+ ."))
 :contents
 (tests-utils--multiline "" "foo = 1_|_1 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = 13_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/increment-at-point-takes-numeric-arg-1
 :action
 (execute-kbd-macro (kbd "5 +"))
 :contents
 (tests-utils--multiline "" "foo = 1_|_1 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = 16_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/increment-at-point-takes-numeric-arg-2
 :action
 (execute-kbd-macro (kbd "5 + ."))
 :contents
 (tests-utils--multiline "" "foo = 1_|_1 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = 21_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/increment-at-point-takes-numeric-arg-3
 :action
 (execute-kbd-macro (kbd "5 + 4 ."))
 :contents
 (tests-utils--multiline "" "foo = 1_|_1 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = 36_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/increment-region-1
 :action
 (execute-kbd-macro (kbd "v +"))
 :contents
 (tests-utils--multiline "" "foo = 1_|_9 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = 110_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/increment-region-2
 :action
 (execute-kbd-macro (kbd "v n +"))
 :contents
 (tests-utils--multiline "" "foo = foo-_|_19 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = foo-20_|_ + bar"  ""))



(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/decrement-at-point-1
 :action
 (execute-kbd-macro (kbd "="))
 :contents
 (tests-utils--multiline "" "foo = _|_0 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = -1_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/decrement-at-point-2
 :action
 (execute-kbd-macro (kbd "="))
 :contents
 (tests-utils--multiline "" "foo = _|_0 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = -1_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/decrement-at-point-3
 :action
 (execute-kbd-macro (kbd "="))
 :contents
 (tests-utils--multiline "" "foo = 0_|_0 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = -1_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/decrement-at-point-4
 :action
 (execute-kbd-macro (kbd "="))
 :contents
 (tests-utils--multiline "" "foo = 0_|_1 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = 00_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/decrement-at-point-5
 :action
 (execute-kbd-macro (kbd "="))
 :contents
 (tests-utils--multiline "" "foo = _|_11 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = 10_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/decrement-at-point-6
 :action
 (execute-kbd-macro (kbd "="))
 :contents
 (tests-utils--multiline "" "foo = 1_|_1 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = 10_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/decrement-at-point-7
 :action
 (execute-kbd-macro (kbd "="))
 :contents
 (tests-utils--multiline "" "foo = 11_|_ + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = 10_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/decrement-at-point-8
 :action
 (execute-kbd-macro (kbd "="))
 :contents
 (tests-utils--multiline "" "foo = -11_|_ + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = -12_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/decrement-at-point-9
 :action
 (execute-kbd-macro (kbd "="))
 :contents
 (tests-utils--multiline "" "foo = -1_|_1 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = -12_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/decrement-at-point-10
 :action
 (execute-kbd-macro (kbd "="))
 :contents
 (tests-utils--multiline "" "foo = -_|_11 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = -12_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/decrement-at-point-11a
 :action
 (execute-kbd-macro (kbd "="))
 :contents
 (tests-utils--multiline "" "foo = _|_-11 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = -12_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/decrement-at-point-11b
 :action
 (execute-kbd-macro (kbd "="))
 :contents
 (tests-utils--multiline "" "foo = _|_-011 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = -012_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/decrement-at-point-12
 :action
 (execute-kbd-macro (kbd "="))
 :contents
 (tests-utils--multiline "" "foo = +11_|_ + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = +10_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/decrement-at-point-13
 :action
 (execute-kbd-macro (kbd "="))
 :contents
 (tests-utils--multiline "" "foo = +1_|_1 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = +10_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/decrement-at-point-14
 :action
 (execute-kbd-macro (kbd "="))
 :contents
 (tests-utils--multiline "" "foo = +_|_11 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = +10_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/decrement-at-point-15
 :action
 (execute-kbd-macro (kbd "="))
 :contents
 (tests-utils--multiline "" "foo = _|_+11 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = +10_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/decrement-at-point-16
 :action
 (execute-kbd-macro (kbd "="))
 :contents
 (tests-utils--multiline "" "foo = _|_+11.2e-5 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = +10_|_.2e-5 + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/decrement-at-point-17
 :action
 (execute-kbd-macro (kbd "="))
 :contents
 (tests-utils--multiline "" "foo = +11_|_.2e-5 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = +10_|_.2e-5 + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/decrement-at-point-18
 :action
 (execute-kbd-macro (kbd "="))
 :contents
 (tests-utils--multiline "" "foo = 2026-01-0_|_1 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = 2026-01-00_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/decrement-at-point-is-repeatable-1
 :action
 (execute-kbd-macro (kbd "= ."))
 :contents
 (tests-utils--multiline "" "foo = 1_|_1 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = 9_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/decrement-at-point-takes-numeric-arg-1
 :action
 (execute-kbd-macro (kbd "5 ="))
 :contents
 (tests-utils--multiline "" "foo = 1_|_1 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = 6_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/decrement-at-point-takes-numeric-arg-2
 :action
 (execute-kbd-macro (kbd "5 = ."))
 :contents
 (tests-utils--multiline "" "foo = 1_|_1 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = 1_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/decrement-at-point-takes-numeric-arg-3
 :action
 (execute-kbd-macro (kbd "5 = 4 ."))
 :contents
 (tests-utils--multiline "" "foo = 1_|_1 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = -14_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/decrement-region-1
 :action
 (execute-kbd-macro (kbd "v ="))
 :contents
 (tests-utils--multiline "" "foo = 1_|_9 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = 18_|_ + bar"  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/decrement-region-2
 :action
 (execute-kbd-macro (kbd "v n ="))
 :contents
 (tests-utils--multiline "" "foo = foo-_|_19 + bar" "")
 :expected-value
 (tests-utils--multiline "" "foo = foo-18_|_ + bar"  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/ex-align-1
    (execute-kbd-macro (kbd "V h h s a / = <return>"))
  (tests-utils--multiline
   ""
   "a     = 1_|_ = 10"
   "bar = 2        = 20"
   "quux = 3=30"
   "")
  (tests-utils--multiline
   ""
   "a    = 1 = 10"
   "bar  = 2 = 20"
   "quux = 3 =_|_30"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-equivalent-commands
    ((vim-tests/ex-align-2 (execute-kbd-macro (kbd "V h h s a / = / n <return>")))
     (vim-tests/ex-align-3 (execute-kbd-macro (kbd "V h h s a / \\ ( SPC * \\ ) = / n <return>"))))
  (tests-utils--multiline
   ""
   "_|_a     = 1 = 10"
   "bar = 2        = 20"
   "quux = 3=30"
   "")
  (tests-utils--multiline
   ""
   "a    = 1 = 10"
   "bar  = 2        = 20"
   "_|_quux = 3=30"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/ex-align-4
    (execute-kbd-macro (kbd "V h h s a / = \\ ( SPC * \\ ) / <return>"))
  (tests-utils--multiline
   ""
   "_|_a     = 1 = 10"
   "bar = 2        = 20"
   "quux = 3=30"
   "")
  (tests-utils--multiline
   ""
   "a     = 1 =        10"
   "bar =   2        = 20"
   "_|_quux =  3=         30"
   ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/cmd-shift-right-1
 :action
 (execute-kbd-macro (kbd "> >"))
 :contents
 (tests-utils--multiline
  ""
  "foo"
  " bar"
  "_|_  baz"
  " quux"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo"
  " bar"
  "_|_    baz"
  " quux"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/cmd-shift-right-2
 :action
 (execute-kbd-macro (kbd "h v h >"))
 :contents
 (tests-utils--multiline
  ""
  "_|_foo"
  " bar"
  "  baz"
  " quux"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo"
  "   bar"
  "_|_    baz"
  " quux"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/cmd-shift-right-3
 :action
 (execute-kbd-macro (kbd "h v h > > >"))
 :contents
 (tests-utils--multiline
  ""
  "_|_foo"
  " bar"
  "  baz"
  " quux"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo"
  "       bar"
  "_|_        baz"
  " quux"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/cmd-shift-left-1
 :action
 (execute-kbd-macro (kbd "< <"))
 :contents
 (tests-utils--multiline
  ""
  "foo"
  "_|_       bar"
  "        baz"
  " quux"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo"
  "_|_     bar"
  "        baz"
  " quux"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/cmd-shift-left-2
 :action
 (execute-kbd-macro (kbd "V h <"))
 :contents
 (tests-utils--multiline
  ""
  "foo"
  "_|_       bar"
  "        baz"
  " quux"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo"
  "     bar"
  "_|_      baz"
  " quux"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/cmd-shift-left-3
 :action
 (execute-kbd-macro (kbd "V h < <"))
 :contents
 (tests-utils--multiline
  ""
  "foo"
  "_|_       bar"
  "        baz"
  " quux"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo"
  "   bar"
  "_|_    baz"
  " quux"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (text-mode)
 :name
 vim-tests/motion-down-1
 :action
 (execute-kbd-macro (kbd "h"))
 :contents
 (tests-utils--multiline
  ""
  "\t\t_|_foo"
  "\t\tbar"
  "\t\tbaz"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "\t\tfoo"
  "\t\t_|_bar"
  "\t\tbaz"
  "")
 :fresh-buffer t)

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-hsc-mode)
 :name
 vim-tests/haskell-hsc-pragma-insertion
 :action
 (execute-kbd-macro (kbd "i # \{ c o n s t"))
 :contents
 (tests-utils--multiline "" "foo _|_ bar" "")
 :expected-value
 (tests-utils--multiline "" "foo #{const_|_} bar" ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode)
 :name
 vim-tests/regular-haskell-pragma-insertion
 :action
 (execute-kbd-macro (kbd "i # \{ c o n s t"))
 :contents
 (tests-utils--multiline "" "foo _|_ bar" "")
 :expected-value
 (tests-utils--multiline "" "foo # {const_|_} bar" ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell--search-for-haskell-symbol-at-point-1
 :action
 (execute-kbd-macro (kbd "*"))
 :contents
 (tests-utils--multiline
  ""
  "foo _|_bar = putStrLn $ bar ++ \"... OK\" "
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo bar = putStrLn $ bar_|_ ++ \"... OK\" "
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell--search-for-haskell-symbol-at-point-2
 :action
 (execute-kbd-macro (kbd "*"))
 :contents
 (tests-utils--multiline
  ""
  "foo _|_bar = putStrLn $ bar' ++ bar ++ \"... OK\" "
  "  where"
  "    bar' = \"decombobulate\""
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo bar = putStrLn $ bar' ++ bar_|_ ++ \"... OK\" "
  "  where"
  "    bar' = \"decombobulate\""
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell--search-for-haskell-symbol-at-point-3
 :action
 (execute-kbd-macro (kbd "*"))
 :contents
 (tests-utils--multiline
  ""
  "foo _|_x=x:Node(x-1)"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x=x_|_:Node(x-1)"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell--search-for-haskell-symbol-at-point-4
 :action
 (execute-kbd-macro (kbd "* u"))
 :contents
 (tests-utils--multiline
  ""
  "foo _|_x=x:Node(x-1)"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x=x:Node(x_|_-1)"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell--search-for-haskell-symbol-at-point-5
 :action
 (execute-kbd-macro (kbd "*"))
 :contents
 (tests-utils--multiline
  ""
  "data Node = N_|_ode Int"
  ""
  "foo x=x:Node(x-1)"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "data Node = Node Int"
  ""
  "foo x=x:Node_|_(x-1)"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell--search-for-haskell-symbol-at-point-6
 :action
 (execute-kbd-macro (kbd "#"))
 :contents
 (tests-utils--multiline
  ""
  "data Node = Node Int"
  ""
  "foo x=x:No_|_de(x-1)"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "data Node = _|_Node Int"
  ""
  "foo x=x:Node(x-1)"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell--search-for-haskell-symbol-at-point-7
 :action
 (execute-kbd-macro (kbd "*"))
 :contents
 (tests-utils--multiline
  ""
  "foo x=x_|_:Node(x:xs)"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x=x:Node(x:_|_xs)"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell--search-for-haskell-symbol-at-point-8
 :action
 (execute-kbd-macro (kbd "*"))
 :contents
 (tests-utils--multiline
  ""
  "foo x = Foo.Bar.de_|_combobulate x + decombobulate y"
  "  where"
  "    y = Foo.Bar.decombobulate (x + x)"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x = Foo.Bar.decombobulate x + decombobulate y"
  "  where"
  "    y = Foo.Bar.decombobulate_|_ (x + x)"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell--search-for-haskell-symbol-at-point-9
 :action
 (execute-kbd-macro (kbd "*"))
 :contents
 (tests-utils--multiline
  ""
  "import Codec.CBOR.Read qualified as _|_CBOR"
  ""
  "foo :: CBOR.DeserialiseFailure -> IO a"
  "foo = undefined"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "import Codec.CBOR.Read qualified as CBOR"
  ""
  "foo :: CBOR_|_.DeserialiseFailure -> IO a"
  "foo = undefined"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell--search-for-haskell-symbol-at-point-9a
 :action
 (execute-kbd-macro (kbd "* u"))
 :contents
 (tests-utils--multiline
  ""
  "import Codec.CBOR.Read qualified as _|_CBOR"
  ""
  "foo :: CBOR.DeserialiseFailure -> IO a"
  "foo = undefined"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "import Codec.CBOR_|_.Read qualified as CBOR"
  ""
  "foo :: CBOR.DeserialiseFailure -> IO a"
  "foo = undefined"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell--search-for-haskell-symbol-at-point-10
 :action
 (execute-kbd-macro (kbd "*"))
 :contents
 (tests-utils--multiline
  ""
  "foo :: Id 'Fo_|_o -> Int"
  "foo = undefined"
  ""
  "bar :: Id 'Foo -> Int"
  "bar = undefined"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo :: Id 'Foo -> Int"
  "foo = undefined"
  ""
  "bar :: Id 'Foo_|_ -> Int"
  "bar = undefined"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell--search-for-haskell-symbol-at-point-10a
 :action
 (execute-kbd-macro (kbd "*"))
 :contents
 (tests-utils--multiline
  ""
  "foo :: Id Fo_|_o' -> Int"
  "foo = undefined"
  ""
  "baz :: Foo -> Int"
  "baz = undefined"
  ""
  "bar :: Id Foo' -> Int"
  "bar = undefined"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo :: Id Foo' -> Int"
  "foo = undefined"
  ""
  "baz :: Foo -> Int"
  "baz = undefined"
  ""
  "bar :: Id Foo'_|_ -> Int"
  "bar = undefined"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell--search-for-haskell-symbol-at-point-10b
 :action
 (execute-kbd-macro (kbd "*"))
 :contents
 (tests-utils--multiline
  ""
  "foo :: Id 'Fo_|_o -> Int"
  "foo = undefined"
  ""
  "bar :: Foo -> Int"
  "bar = undefined"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo :: Id 'Foo -> Int"
  "foo = undefined"
  ""
  "bar :: Foo_|_ -> Int"
  "bar = undefined"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell--search-for-haskell-symbol-at-point-10c
 :action
 (execute-kbd-macro (kbd "*"))
 :contents
 (tests-utils--multiline
  ""
  "foo :: Id 'Fo_|_o -> Int"
  "foo = undefined"
  ""
  "baz :: Foo' -> Int"
  "baz = undefined"
  ""
  "bar :: Foo -> Int"
  "bar = undefined"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo :: Id 'Foo -> Int"
  "foo = undefined"
  ""
  "baz :: Foo' -> Int"
  "baz = undefined"
  ""
  "bar :: Foo_|_ -> Int"
  "bar = undefined"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell--search-for-haskell-symbol-at-point-10d
 :action
 (execute-kbd-macro (kbd "*"))
 :contents
 (tests-utils--multiline
  ""
  "foo :: Id ''Fo_|_o -> Int"
  "foo = undefined"
  ""
  "bar :: Id ''Foo -> Int"
  "bar = undefined"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo :: Id ''Foo -> Int"
  "foo = undefined"
  ""
  "bar :: Id ''Foo_|_ -> Int"
  "bar = undefined"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell--search-for-haskell-symbol-at-point-10e
 :action
 (execute-kbd-macro (kbd "*"))
 :contents
 (tests-utils--multiline
  ""
  "foo :: Id ''Fo_|_o -> Int"
  "foo = undefined"
  ""
  "bar :: Id 'Foo -> Int"
  "bar = undefined"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo :: Id ''Foo -> Int"
  "foo = undefined"
  ""
  "bar :: Id 'Foo_|_ -> Int"
  "bar = undefined"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell--search-for-haskell-symbol-at-point-11
 :action
 (execute-kbd-macro (kbd "*"))
 :contents
 (tests-utils--multiline
  ""
  "foo :: XXX -> Int"
  "foo x = x + _|_1000"
  ""
  "bar :: Int"
  "bar = 1000"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo :: XXX -> Int"
  "foo x = x + 1000"
  ""
  "bar :: Int"
  "bar = 1000_|_"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell--search-for-haskell-symbol-at-point-12
 :action
 (execute-kbd-macro (kbd "*"))
 :contents
 (tests-utils--multiline
  ""
  "foo :: XXX -> Int"
  "foo _|_foo' = foo'' + foo'"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo :: XXX -> Int"
  "foo foo' = foo'' + foo'_|_"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell--change-symbol-at-point-1
 :action
 (execute-kbd-macro (kbd "c s foo <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "foo :: XXX -> Int"
  "foo x = x + _|_1000"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo :: XXX -> Int"
  "foo x = x + fo_|_o"
  ""))

(vim-tests--default-test-buffer-contents-many-inputs*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :action
 (execute-kbd-macro (kbd "c s foo <escape>"))
 :inputs
 ((:name
   vim-tests/haskell--change-symbol-at-point-2a
   :contents
   (tests-utils--multiline
    ""
    "foo :: XXX -> Int"
    "foo x = sum [0.._|_xyz]"
    ""))
  (:name
   vim-tests/haskell--change-symbol-at-point-2b
   :contents
   (tests-utils--multiline
    ""
    "foo :: XXX -> Int"
    "foo x = sum [0..xy_|_z]"
    "")))
 :expected-value
 (tests-utils--multiline
  ""
  "foo :: XXX -> Int"
  "foo x = sum [0..fo_|_o]"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell--change-symbol-at-point-3
 :action
 (execute-kbd-macro (kbd "c s foo <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "foo :: _|_forall a. a -> Int"
  "foo x = x + 1000"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo :: fo_|_o a. a -> Int"
  "foo x = x + 1000"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell--change-symbol-at-point-4
 :action
 (execute-kbd-macro (kbd "c s foo <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "foo :: forall a. a _|_-> Int"
  "foo x = x + 1000"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo :: forall a. a fo_|_o Int"
  "foo x = x + 1000"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell--change-symbol-at-point-5
 :action
 (execute-kbd-macro (kbd "c s foo <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "foo _|_:: forall a. a -> Int"
  "foo x = x + 1000"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo fo_|_o forall a. a -> Int"
  "foo x = x + 1000"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell--change-symbol-at-point-6
 :action
 (execute-kbd-macro (kbd "c s foo <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "foo :: _|_Bar -> Int"
  "foo x = x + 1000"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo :: fo_|_o -> Int"
  "foo x = x + 1000"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell--change-symbol-at-point-7
 :action
 (execute-kbd-macro (kbd "c s foo <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "foo :: Quux._|_Bar -> Int"
  "foo x = x + 1000"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo :: Quux.fo_|_o -> Int"
  "foo x = x + 1000"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell--change-symbol-at-point-8
 :action
 (execute-kbd-macro (kbd "c S foo <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "foo :: Quux._|_Bar -> Int"
  "foo x = x + 1000"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo :: fo_|_o -> Int"
  "foo x = x + 1000"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell--motion-jump-item-pragma-1
 :action
 (execute-kbd-macro (kbd "m"))
 :contents
 (tests-utils--multiline
  ""
  "_|_{-# INLINE foo #-}"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "{-# INLINE foo #-_|_}"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell--motion-jump-item-pragma-2
 :action
 (execute-kbd-macro (kbd "m"))
 :contents
 (tests-utils--multiline
  ""
  "data AlexInput = AlexInput"
  "  { aiInput    :: !Text"
  "  , aiPrevChar :: _|_{-# UNPACK #-} !Char"
  "  , aiBytes    :: [Word8]"
  "  , aiLine     :: {-# UNPACK #-} !Line"
  "  , aiColumn   :: {-# UNPACK #-} !Column"
  "  } deriving (Show, Eq, Ord)"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "data AlexInput = AlexInput"
  "  { aiInput    :: !Text"
  "  , aiPrevChar :: {-# UNPACK #-_|_} !Char"
  "  , aiBytes    :: [Word8]"
  "  , aiLine     :: {-# UNPACK #-} !Line"
  "  , aiColumn   :: {-# UNPACK #-} !Column"
  "  } deriving (Show, Eq, Ord)"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell--motion-jump-item-quoting-char-1
 :action
 (execute-kbd-macro (kbd "m"))
 :contents
 (tests-utils--multiline
  ""
  "foo x = _|_(bar ')' + 1)"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x = (bar ')' + 1_|_)"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell--motion-jump-item-quoting-string-1
 :action
 (execute-kbd-macro (kbd "m"))
 :contents
 (tests-utils--multiline
  ""
  "foo x = _|_(bar \")\" + 1)"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x = (bar \")\" + 1_|_)"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell--motion-jump-item-quoting-multiline-string-1
 :action
 (execute-kbd-macro (kbd "m"))
 :contents
 (tests-utils--multiline
  ""
  "foo = _|_(bar 41 \" )bb\\"
  "              \\ aa\" + 1)"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo = (bar 41 \" )bb\\"
  "              \\ aa\" + 1_|_)"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell--motion-jump-item-quoting-multiline-string-2
 :action
 (execute-kbd-macro (kbd "m"))
 :contents
 (tests-utils--multiline
  ""
  "foo = _|_(bar 41 \" bb\\"
  "              \\ )aa\" + 1)"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo = (bar 41 \" bb\\"
  "              \\ )aa\" + 1_|_)"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell--motion-jump-item-quoting-comment-1
 :action
 (execute-kbd-macro (kbd "m"))
 :contents
 (tests-utils--multiline
  ""
  "foo x = _|_(bar 41 {- ) -} + 1)"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x = (bar 41 {- ) -} + 1_|_)"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell--motion-jump-item-quoting-comment-2
 :action
 (execute-kbd-macro (kbd "m"))
 :contents
 (tests-utils--multiline
  ""
  "foo x = _|_(bar 41 -- )"
  "              + 1)"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x = (bar 41 -- )"
  "              + 1_|_)"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell--motion-jump-item-quoting-comment-3
 :action
 (execute-kbd-macro (kbd "m"))
 :contents
 (tests-utils--multiline
  ""
  "-- _|_(foo bar)"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "-- (foo bar_|_)"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell--motion-jump-item-quoting-comment-4
 :action
 (execute-kbd-macro (kbd "m"))
 :contents
 (tests-utils--multiline
  ""
  "-- (foo bar_|_)"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "-- _|_(foo bar)"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell--motion-jump-item-quoting-comment-5
 :action
 (execute-kbd-macro (kbd "m"))
 :contents
 (tests-utils--multiline
  ""
  "test3 x = () (bar 41 -- )"
  "               + 1)"
  ""
  "  {-# INLINE foo #-_|_}"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "test3 x = () (bar 41 -- )"
  "               + 1)"
  ""
  "  _|_{-# INLINE foo #-}"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell--motion-jump-item-quoting-quasiquote-1
 :action
 (execute-kbd-macro (kbd "m"))
 :contents
 (tests-utils--multiline
  ""
  "foo x = _|_(bar [megachar| ) |] + 1)"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x = (bar [megachar| ) |] + 1_|_)"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-mode haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell--motion-jump-item-quoting-quasiquote-2
 :action
 (execute-kbd-macro (kbd "m"))
 :contents
 (tests-utils--multiline
  ""
  "foo x = _|_[f| 1 + x|] + 1"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x = [f| 1 + x|_|_] + 1"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-1
 :action
 (execute-kbd-macro (kbd "C-r y z <return>"))
 :contents
 (tests-utils--multiline
  ""
  "test :: forall a. [a] -> [(a, a)]"
  "test _|_x = do"
  "  y <- frobnicator"
  "  pure $ x + y + x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "test :: forall a. [a] -> [(a, a)]"
  "test xyz_|_ = do"
  "  y <- frobnicator"
  "  pure $ xyz + y + xyz"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-1a
 :action
 (execute-kbd-macro (kbd "C-r y z <return>"))
 :contents
 (tests-utils--multiline
  ""
  "test :: forall a. [a] -> [(a, a)]"
  "test = \\_|_x -> do"
  "  y <- frobnicator"
  "  pure $ x + y + x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "test :: forall a. [a] -> [(a, a)]"
  "test = \\xyz_|_ -> do"
  "  y <- frobnicator"
  "  pure $ xyz + y + xyz"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-2
 :action
 (execute-kbd-macro (kbd "C-r C-w a b c <return>"))
 :contents
 (tests-utils--multiline
  ""
  "test :: forall a. [a] -> [(a, a)]"
  "test _|_x = do"
  "  y <- frobnicator"
  "  pure $ x + y + x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "test :: forall a. [a] -> [(a, a)]"
  "test abc_|_ = do"
  "  y <- frobnicator"
  "  pure $ abc + y + abc"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-2a
 :action
 (execute-kbd-macro (kbd "C-r C-w a b c <return>"))
 :contents
 (tests-utils--multiline
  ""
  "test :: forall a. [a] -> [(a, a)]"
  "test = \\_|_x -> do"
  "  y <- frobnicator"
  "  pure $ x + y + x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "test :: forall a. [a] -> [(a, a)]"
  "test = \\abc_|_ -> do"
  "  y <- frobnicator"
  "  pure $ abc + y + abc"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-3
 :action
 (execute-kbd-macro (kbd "C-r b c <return>"))
 :contents
 (tests-utils--multiline
  ""
  "test :: forall a. [a] -> [(a, a)]"
  "test x = do"
  "  y <- frobnicator"
  "  pure $ (x :: _|_a) + y + x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "test :: forall abc. [abc] -> [(abc, abc)]"
  "test x = do"
  "  y <- frobnicator"
  "  pure $ (x :: abc_|_) + y + x"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-3a
 :action
 (execute-kbd-macro (kbd "C-r b c <return>"))
 :contents
 (tests-utils--multiline
  ""
  "test :: forall a. [a] -> [(a, a)]"
  "test = \\x -> do"
  "  y <- frobnicator"
  "  pure $ (x :: _|_a) + y + x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "test :: forall abc. [abc] -> [(abc, abc)]"
  "test = \\x -> do"
  "  y <- frobnicator"
  "  pure $ (x :: abc_|_) + y + x"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-4
 :action
 (execute-kbd-macro (kbd "C-r b c <return>"))
 :contents
 (tests-utils--multiline
  ""
  "test :: forall a. [a] -> [(a, a)]"
  "-- inconvenient comment"
  "test x = do"
  "  y <- frobnicator"
  "  pure $ (x :: _|_a) + y + x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "test :: forall abc. [abc] -> [(abc, abc)]"
  "-- inconvenient comment"
  "test x = do"
  "  y <- frobnicator"
  "  pure $ (x :: abc_|_) + y + x"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-4a
 :action
 (execute-kbd-macro (kbd "C-r b c <return>"))
 :contents
 (tests-utils--multiline
  ""
  "test :: forall a. [a] -> [(a, a)]"
  "-- inconvenient comment"
  "test = \\x -> do"
  "  y <- frobnicator"
  "  pure $ (x :: _|_a) + y + x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "test :: forall abc. [abc] -> [(abc, abc)]"
  "-- inconvenient comment"
  "test = \\x -> do"
  "  y <- frobnicator"
  "  pure $ (x :: abc_|_) + y + x"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-5
 :action
 (execute-kbd-macro (kbd "C-r b c <return>"))
 :contents
 (tests-utils--multiline
  ""
  "test :: forall a. [_|_a] -> [(a, a)]"
  "-- inconvenient comment"
  "test x = do"
  "  y <- frobnicator"
  "  pure $ (x :: a) + y + x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "test :: forall abc. [abc_|_] -> [(abc, abc)]"
  "-- inconvenient comment"
  "test x = do"
  "  y <- frobnicator"
  "  pure $ (x :: abc) + y + x"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-5a
 :action
 (execute-kbd-macro (kbd "C-r b c <return>"))
 :contents
 (tests-utils--multiline
  ""
  "test :: forall a. [_|_a] -> [(a, a)]"
  "-- inconvenient comment"
  "test = \\x -> do"
  "  y <- frobnicator"
  "  pure $ (x :: a) + y + x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "test :: forall abc. [abc_|_] -> [(abc, abc)]"
  "-- inconvenient comment"
  "test = \\x -> do"
  "  y <- frobnicator"
  "  pure $ (x :: abc) + y + x"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-5b
 :action
 (execute-kbd-macro (kbd "C-r b c <return>"))
 :contents
 (tests-utils--multiline
  ""
  "test :: forall a. [_|_a] -> [(a, a)]"
  "-- inconvenient comment 1"
  "-- inconvenient comment 2"
  "test = \\x -> do"
  "  y <- frobnicator"
  "  pure $ (x :: a) + y + x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "test :: forall abc. [abc_|_] -> [(abc, abc)]"
  "-- inconvenient comment 1"
  "-- inconvenient comment 2"
  "test = \\x -> do"
  "  y <- frobnicator"
  "  pure $ (x :: abc) + y + x"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-5c
 :action
 (execute-kbd-macro (kbd "C-r b c <return>"))
 :contents
 (tests-utils--multiline
  ""
  "test :: forall a. [_|_a] -> [(a, a)]"
  "-- inconvenient comment 1"
  "#ifdef FOO"
  "-- nothing yet"
  "#endif"
  "-- inconvenient comment 2"
  "test = \\x -> do"
  "  y <- frobnicator"
  "  pure $ (x :: a) + y + x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "test :: forall abc. [abc_|_] -> [(abc, abc)]"
  "-- inconvenient comment 1"
  "#ifdef FOO"
  "-- nothing yet"
  "#endif"
  "-- inconvenient comment 2"
  "test = \\x -> do"
  "  y <- frobnicator"
  "  pure $ (x :: abc) + y + x"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-6
 :action
 (execute-kbd-macro (kbd "C-r b c <return>"))
 :contents
 (tests-utils--multiline
  ""
  "data Foo a = Foo"
  "  { foo :: (Bar Int)"
  "  , bar :: (_|_a, Double)"
  "  , baz :: {-# UNPACK #-} !Double"
  "  }"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "data Foo abc = Foo"
  "  { foo :: (Bar Int)"
  "  , bar :: (abc_|_, Double)"
  "  , baz :: {-# UNPACK #-} !Double"
  "  }"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-7
 :action
 (execute-kbd-macro (kbd "C-r <backspace> x x x <return>"))
 :contents
 (tests-utils--multiline
  ""
  "class Eq x => Foo a x where"
  "  foo :: x -> _|_a -> b -> (a, b)"
  "  bar :: x -> b -> a -> (b, a)"
  "  bar x b a = case foo x a b of"
  "    (a', b') -> (b', a')"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "class Eq x => Foo xxx x where"
  "  foo :: x -> xxx_|_ -> b -> (xxx, b)"
  "  bar :: x -> b -> xxx -> (b, xxx)"
  "  bar x b xxx = case foo x xxx b of"
  "    (a', b') -> (b', a')"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-7a
 :action
 (execute-kbd-macro (kbd "C-r <backspace> x x x <return>"))
 :contents
 (tests-utils--multiline
  ""
  "class Eq x => Foo a x where"
  "  foo :: x -> a -> _|_b -> (a, b)"
  "  bar :: x -> b -> a -> (b, a)"
  "  bar x b a = case foo x a b of"
  "    (a', b') -> (b', a')"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "class Eq x => Foo a x where"
  "  foo :: x -> a -> xxx_|_ -> (a, xxx)"
  "  bar :: x -> xxx -> a -> (xxx, a)"
  "  bar x xxx a = case foo x a xxx of"
  "    (a', b') -> (b', a')"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-7b
 :action
 (execute-kbd-macro (kbd "C-r C-w x x x <return>"))
 :contents
 (tests-utils--multiline
  ""
  "class Eq x => Foo a x where"
  "  _|_foo :: x -> a -> b -> (a, b)"
  "  bar :: x -> b -> a -> (b, a)"
  "  bar x b a = case foo x a b of"
  "    (a', b') -> (b', a')"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "class Eq x => Foo a x where"
  "  xxx_|_ :: x -> a -> b -> (a, b)"
  "  bar :: x -> b -> a -> (b, a)"
  "  bar x b a = case xxx x a b of"
  "    (a', b') -> (b', a')"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-8
 :action
 (execute-kbd-macro (kbd "C-r <backspace> x x x <return>"))
 :contents
 (tests-utils--multiline
  ""
  "class Eq x => a `Foo` x where"
  "  foo :: x -> _|_a -> b -> (a, b)"
  "  bar :: x -> b -> a -> (b, a)"
  "  bar x b a = case foo x a b of"
  "    (a', b') -> (b', a')"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "class Eq x => xxx `Foo` x where"
  "  foo :: x -> xxx_|_ -> b -> (xxx, b)"
  "  bar :: x -> b -> xxx -> (b, xxx)"
  "  bar x b xxx = case foo x xxx b of"
  "    (a', b') -> (b', a')"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-8a
 :action
 (execute-kbd-macro (kbd "C-r <backspace> x x x <return>"))
 :contents
 (tests-utils--multiline
  ""
  "class Eq x => a `Foo` x where"
  "  foo :: x -> a -> _|_b -> (a, b)"
  "  bar :: x -> b -> a -> (b, a)"
  "  bar x b a = case foo x a b of"
  "    (a', b') -> (b', a')"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "class Eq x => a `Foo` x where"
  "  foo :: x -> a -> xxx_|_ -> (a, xxx)"
  "  bar :: x -> xxx -> a -> (xxx, a)"
  "  bar x xxx a = case foo x a xxx of"
  "    (a', b') -> (b', a')"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-8b
 :action
 (execute-kbd-macro (kbd "C-r C-w x x x <return>"))
 :contents
 (tests-utils--multiline
  ""
  "class Eq x => a `Foo` x where"
  "  _|_foo :: x -> a -> b -> (a, b)"
  "  bar :: x -> b -> a -> (b, a)"
  "  bar x b a = case foo x a b of"
  "    (a', b') -> (b', a')"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "class Eq x => a `Foo` x where"
  "  xxx_|_ :: x -> a -> b -> (a, b)"
  "  bar :: x -> b -> a -> (b, a)"
  "  bar x b a = case xxx x a b of"
  "    (a', b') -> (b', a')"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-9
 :action
 (execute-kbd-macro (kbd "C-r <backspace> x x x <return>"))
 :contents
 (tests-utils--multiline
  ""
  "instance Eq x => Foo Int x_|_ where"
  "  foo :: x -> Int -> b -> (Int, b)"
  "  foo _ a b = (a, b)"
  "  bar :: x -> b -> Int -> (b, Int)"
  "  bar _ b a = (b, a)"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "instance Eq xxx => Foo Int xxx_|_ where"
  "  foo :: xxx -> Int -> b -> (Int, b)"
  "  foo _ a b = (a, b)"
  "  bar :: xxx -> b -> Int -> (b, Int)"
  "  bar _ b a = (b, a)"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-9a
 :action
 (execute-kbd-macro (kbd "C-r <backspace> x x x <return>"))
 :contents
 (tests-utils--multiline
  ""
  "instance Eq x => Foo Int x where"
  "  foo :: x -> Int -> b -> (Int, _|_b)"
  "  foo _ a b = (a, b)"
  "  bar :: x -> b -> Int -> (b, Int)"
  "  bar _ b a = (b, a)"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "instance Eq x => Foo Int x where"
  "  foo :: x -> Int -> xxx -> (Int, xxx_|_)"
  "  foo _ a xxx = (a, xxx)"
  "  bar :: x -> xxx -> Int -> (xxx, Int)"
  "  bar _ xxx a = (xxx, a)"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-9b
 :action
 (execute-kbd-macro (kbd "C-r C-w x x x <return>"))
 :contents
 (tests-utils--multiline
  ""
  "instance Eq x => Foo Int x where"
  "  _|_foo :: x -> Int -> b -> (Int, b)"
  "  foo _ a b = (a, b)"
  "  bar x b a = case foo x a b of"
  "    (a', b') -> (b', a')"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "instance Eq x => Foo Int x where"
  "  xxx_|_ :: x -> Int -> b -> (Int, b)"
  "  xxx _ a b = (a, b)"
  "  bar x b a = case xxx x a b of"
  "    (a', b') -> (b', a')"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-10
 :action
 (execute-kbd-macro (kbd "C-r C-w F o o <return>"))
 :contents
 (tests-utils--multiline
  ""
  "type family _|_RemoveFrom (xs :: [k]) (ys :: [k]) :: [k] where"
  "  RemoveFrom '[]       ys = ys"
  "  RemoveFrom (x ': xs) ys = RemoveFrom xs (Remove x ys)"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "type family Foo_|_ (xs :: [k]) (ys :: [k]) :: [k] where"
  "  Foo '[]       ys = ys"
  "  Foo (x ': xs) ys = Foo xs (Remove x ys)"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-11aa
 :action
 (execute-kbd-macro (kbd "C-r C-w b a r <return>"))
 :contents
 (tests-utils--multiline
  ""
  "{-# INLINE foo #-}"
  "foo :: Int -> Int"
  "_|_foo x = x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "{-# INLINE bar #-}"
  "bar :: Int -> Int"
  "bar_|_ x = x"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-11ab
 :action
 (execute-kbd-macro (kbd "C-r C-w b a r <return>"))
 :contents
 (tests-utils--multiline
  ""
  "baz x = x"
  ""
  "{-# INLINE foo #-}"
  "foo :: Int -> Int"
  "_|_foo x = x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "baz x = x"
  ""
  "{-# INLINE bar #-}"
  "bar :: Int -> Int"
  "bar_|_ x = x"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-11ba
 :action
 (execute-kbd-macro (kbd "C-r C-w b a r <return>"))
 :contents
 (tests-utils--multiline
  ""
  "{-# INLINE _|_foo #-}"
  "foo :: Int -> Int"
  "foo x = x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "{-# INLINE bar_|_ #-}"
  "bar :: Int -> Int"
  "bar x = x"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-11bb
 :action
 (execute-kbd-macro (kbd "C-r C-w b a r <return>"))
 :contents
 (tests-utils--multiline
  ""
  "{-# _|_INLINE foo #-}"
  "foo :: Int -> Int"
  "foo x = x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "{-# INLINE bar_|_ #-}"
  "bar :: Int -> Int"
  "bar x = x"
  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-only*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-11bc
 :action
 (execute-kbd-macro (kbd "C-r C-w b a r <return>"))
 :contents
 (tests-utils--multiline
  ""
  "module Test where"
  ""
  "{-# _|_INLINE foo #-}"
  "foo :: Int -> Int"
  "foo x = x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "module Test where"
  ""
  "{-# INLINE bar_|_ #-}"
  "bar :: Int -> Int"
  "bar x = x"
  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-only*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-11bd
 :action
 (execute-kbd-macro (kbd "C-r C-w b a r <return>"))
 :contents
 (tests-utils--multiline
  ""
  "module Test where"
  ""
  "quux x = x"
  ""
  "{-# _|_INLINE foo #-}"
  "foo :: Int -> Int"
  "foo x = x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "module Test where"
  ""
  "quux x = x"
  ""
  "{-# INLINE bar_|_ #-}"
  "bar :: Int -> Int"
  "bar x = x"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-11c
 :action
 (execute-kbd-macro (kbd "C-r C-w b a r <return>"))
 :contents
 (tests-utils--multiline
  ""
  "{-# INLINE foo #-}"
  "_|_foo :: Int -> Int"
  "foo x = x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "{-# INLINE bar #-}"
  "bar_|_ :: Int -> Int"
  "bar x = x"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-11d
 :action
 (execute-kbd-macro (kbd "C-r C-w b a r <return>"))
 :contents
 (tests-utils--multiline
  ""
  "{-# INLINE foo #-}"
  "foo :: Int -> Int"
  "_|_foo 1 = 2"
  "foo x = x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "{-# INLINE bar #-}"
  "bar :: Int -> Int"
  "bar_|_ 1 = 2"
  "bar x = x"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-11e
 :action
 (execute-kbd-macro (kbd "C-r C-w b a r <return>"))
 :contents
 (tests-utils--multiline
  ""
  "foo :: Int -> Int"
  "_|_foo 1 = 2"
  "foo x = x"
  "{-# INLINE foo #-}"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "bar :: Int -> Int"
  "bar_|_ 1 = 2"
  "bar x = x"
  "{-# INLINE bar #-}"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-11f
 :action
 (execute-kbd-macro (kbd "C-r C-w b a r <return>"))
 :contents
 (tests-utils--multiline
  ""
  "_|_foo :: Int -> Int"
  "foo 1 = 2"
  "foo x = x"
  "{-# INLINE foo #-}"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "bar_|_ :: Int -> Int"
  "bar 1 = 2"
  "bar x = x"
  "{-# INLINE bar #-}"
  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-only*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-12
 :action
 (execute-kbd-macro (kbd "C-r C-w f o o <return>"))
 :contents
 (tests-utils--multiline
  ""
  "known :: Text -> PathFragment -> Int -> Type -> SearchResult"
  "known _|_sym file line typ = Known (s sym) file line typ Nothing"
  ""
  "known' :: Text -> PathFragment -> Int -> Type -> Maybe ParentTag -> SearchResult"
  "known' sym file line typ = Known (s sym) file line typ . Just"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "known :: Text -> PathFragment -> Int -> Type -> SearchResult"
  "known foo_|_ file line typ = Known (s foo) file line typ Nothing"
  ""
  "known' :: Text -> PathFragment -> Int -> Type -> Maybe ParentTag -> SearchResult"
  "known' sym file line typ = Known (s sym) file line typ . Just"
  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-only*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-13a
 :action
 (execute-kbd-macro (kbd "C-r <backspace> <backspace> <backspace> + + + <return>"))
 :contents
 (tests-utils--multiline
  ""
  "{-# _|_INLINE (>>=) #-}"
  "(>>=) :: forall s (a :: TYPE ('TupleRep '[LiftedRep, 'IntRep])) b. ST# s a -> (a -> ST# s b) -> ST# s b"
  "(>>=) ma f ="
  "  \s1 ->"
  "    case ma s1 of"
  "      (# s2, a #) ->"
  "        f a s2"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "{-# INLINE (+++_|_) #-}"
  "(+++) :: forall s (a :: TYPE ('TupleRep '[LiftedRep, 'IntRep])) b. ST# s a -> (a -> ST# s b) -> ST# s b"
  "(+++) ma f ="
  "  \s1 ->"
  "    case ma s1 of"
  "      (# s2, a #) ->"
  "        f a s2"
  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-only*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-13b
 :action
 (execute-kbd-macro (kbd "C-r <backspace> <backspace> <backspace> + + + <return>"))
 :contents
 (tests-utils--multiline
  ""
  "{-# INLINE (>>=) #-}"
  "_|_(>>=) :: forall s (a :: TYPE ('TupleRep '[LiftedRep, 'IntRep])) b. ST# s a -> (a -> ST# s b) -> ST# s b"
  "(>>=) ma f ="
  "  \s1 ->"
  "    case ma s1 of"
  "      (# s2, a #) ->"
  "        f a s2"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "{-# INLINE (+++) #-}"
  "(+++_|_) :: forall s (a :: TYPE ('TupleRep '[LiftedRep, 'IntRep])) b. ST# s a -> (a -> ST# s b) -> ST# s b"
  "(+++) ma f ="
  "  \s1 ->"
  "    case ma s1 of"
  "      (# s2, a #) ->"
  "        f a s2"
  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-only*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-14a
 :action
 (execute-kbd-macro (kbd "C-r C-w b a r <return>"))
 :contents
 (tests-utils--multiline
  ""
  "instance Foo Int where"
  "  {-# INLINE foo #-}"
  "  _|_foo :: Int -> Int"
  "  foo x = x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "instance Foo Int where"
  "  {-# INLINE bar #-}"
  "  bar_|_ :: Int -> Int"
  "  bar x = x"
  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-only*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-14b
 :action
 (execute-kbd-macro (kbd "C-r C-w b a r <return>"))
 :contents
 (tests-utils--multiline
  ""
  "instance Foo Int where"
  "  {-# _|_INLINE foo #-}"
  "  foo :: Int -> Int"
  "  foo x = x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "instance Foo Int where"
  "  {-# INLINE bar_|_ #-}"
  "  bar :: Int -> Int"
  "  bar x = x"
  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-only*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-14c
 :action
 (execute-kbd-macro (kbd "C-r C-w b a r <return>"))
 :contents
 (tests-utils--multiline
  ""
  "instance Foo Int where"
  "  _|_foo :: Int -> Int"
  "  foo x = x"
  "  {-# INLINE foo #-}"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "instance Foo Int where"
  "  bar_|_ :: Int -> Int"
  "  bar x = x"
  "  {-# INLINE bar #-}"
  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-only*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-15
 :action
 (execute-kbd-macro (kbd "C-r C-w b a z <return>"))
 :contents
 (tests-utils--multiline
  ""
  "foo x = _|_bar x + Baz.bar x * y"
  "  where"
  "    y = bar (x * x)"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x = baz_|_ x + Baz.bar x * y"
  "  where"
  "    y = baz (x * x)"
  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-only*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-16a
 :action
 (execute-kbd-macro (kbd "C-r C-w C-w B a z . b a z <return>"))
 :contents
 (tests-utils--multiline
  ""
  "foo x = _|_Bar.bar x + Baz.bar x * y"
  "  where"
  "    y = Bar.bar (x * x) + bar z"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x = Baz.baz_|_ x + Baz.bar x * y"
  "  where"
  "    y = Baz.baz (x * x) + bar z"
  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-only*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-16b
 :action
 (execute-kbd-macro (kbd "C-r C-w C-w B a z . b a z <return>"))
 :contents
 (tests-utils--multiline
  ""
  "foo x = Bar_|_.bar x + Baz.bar x * y"
  "  where"
  "    y = Bar.bar (x * x) + bar z"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x = Baz.baz_|_ x + Baz.bar x * y"
  "  where"
  "    y = Baz.baz (x * x) + bar z"
  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-only*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-16c
 :action
 (execute-kbd-macro (kbd "C-r C-w C-w B a z . b a z <return>"))
 :contents
 (tests-utils--multiline
  ""
  "foo x = Bar.bar_|_ x + Baz.bar x * y"
  "  where"
  "    y = Bar.bar (x * x) + bar z"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo x = Baz.baz_|_ x + Baz.bar x * y"
  "  where"
  "    y = Baz.baz (x * x) + bar z"
  ""))

;; Test the scenario where we copied just the signature and intend
;; to rename old definition to a new name.
(vim-tests--test-fresh-buffer-contents-init-standard-modes-only*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-17aa
 :action
 (execute-kbd-macro (kbd "C-r C-w b a r <return>"))
 :contents
 (tests-utils--multiline
  ""
  "foo :: Int -> Int"
  "foo_|_ :: Int -> Int"
  "foo x = x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo :: Int -> Int"
  "bar_|_ :: Int -> Int"
  "bar x = x"
  ""))

;; Complement to vim-tests/haskell-ts-rename-at-point-17aa to not
;; rename past signature boundary.
(vim-tests--test-fresh-buffer-contents-init-standard-modes-only*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-17ab
 :action
 (execute-kbd-macro (kbd "C-r C-w b a r <return>"))
 :contents
 (tests-utils--multiline
  ""
  "foo_|_ :: Int -> Int"
  "foo :: Int -> Int"
  "foo x = x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "bar_|_ :: Int -> Int"
  "foo :: Int -> Int"
  "foo x = x"
  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-only*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-17ba
 :action
 (execute-kbd-macro (kbd "C-r C-w b a r <return>"))
 :contents
 (tests-utils--multiline
  ""
  "{-# INLINE foo #-}"
  "foo :: Int -> Int"
  "{-# INLINE foo #-}"
  "foo_|_ :: Int -> Int"
  "foo x = x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "{-# INLINE foo #-}"
  "foo :: Int -> Int"
  "{-# INLINE bar #-}"
  "bar_|_ :: Int -> Int"
  "bar x = x"
  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-only*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-17bb
 :action
 (execute-kbd-macro (kbd "C-r C-w b a r <return>"))
 :contents
 (tests-utils--multiline
  ""
  "{-# INLINE foo_|_ #-}"
  "foo :: Int -> Int"
  "{-# INLINE foo #-}"
  "foo :: Int -> Int"
  "foo x = x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "{-# INLINE bar_|_ #-}"
  "bar :: Int -> Int"
  "{-# INLINE bar #-}"
  "foo :: Int -> Int"
  "foo x = x"
  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-only*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-17c
 :action
 (execute-kbd-macro (kbd "C-r C-w b a r <return>"))
 :contents
 (tests-utils--multiline
  ""
  "foo :: Int -> Int"
  "foo_|_ 0 = 2"
  "foo x = x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "bar :: Int -> Int"
  "bar_|_ 0 = 2"
  "bar x = x"
  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-only*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-rename-at-point-17d
 :action
 (execute-kbd-macro (kbd "C-r C-w b a r <return>"))
 :contents
 (tests-utils--multiline
  ""
  "foo :: Int -> Int"
  "foo x = x"
  "foo_|_ :: Int -> Int"
  "foo x = x"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "foo :: Int -> Int"
  "foo x = x"
  "bar_|_ :: Int -> Int"
  "bar x = x"
  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-only*
 :modes
 (haskell-ts-mode haskell-hsc-mode)
 :name
 vim-tests/haskell-ts-insert-bang-1a
 :action
 (execute-kbd-macro (kbd "C-v h h h h I ! <escape>"))
 :contents
 (tests-utils--multiline
  ""
  "data Component = Component"
  "  { cType       :: _|_ComponentType"
  "  , cName       :: C8.ByteString"
  "  , cModulePath :: Maybe C8.ByteString"
  "  , cModules    :: [ModuleName]"
  "  , cSourceDirs :: [UnixFilepath]"
  "  }"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "data Component = Component"
  "  { cType       :: _|_!ComponentType"
  "  , cName       :: !C8.ByteString"
  "  , cModulePath :: !(Maybe C8.ByteString)"
  "  , cModules    :: ![ModuleName]"
  "  , cSourceDirs :: ![UnixFilepath]"
  "  }"
  ""))

(vim-tests--test-fresh-buffer-contents-equivalent-inits-and-commands-all-known-inits
    vim-tests/substitute-1
  ((yes-confirm (execute-kbd-macro (kbd "s % s / f o o / d e c o m b o b u l a t e / c <return> y y y")))
   (no-confirm (execute-kbd-macro (kbd "s % s / f o o / d e c o m b o b u l a t e / <return>"))))
  ((a
    (tests-utils--multiline
     "_|_foo foo"
     "bar"
     "baz"
     "quux"
     "foo"))
   (b
    (tests-utils--multiline
     "foo_|_ foo"
     "bar"
     "baz"
     "quux"
     "foo"))
   (c
    (tests-utils--multiline
     "foo foo"
     "_|_bar"
     "baz"
     "quux"
     "foo"))
   (d
    (tests-utils--multiline
     "foo foo"
     "bar"
     "baz"
     "_|_quux"
     "foo"))
   (e
    (tests-utils--multiline
     "foo foo"
     "bar"
     "baz"
     "quux_|_"
     "foo")
    (f
     (tests-utils--multiline
      "foo foo"
      "bar"
      "baz"
      "quux"
      "_|_foo"))
    (g
     (tests-utils--multiline
      "foo foo"
      "bar"
      "baz"
      "quux"
      "foo_|_"))))
  (tests-utils--multiline
   "decombobulate decombobulate"
   "bar"
   "baz"
   "quux"
   "decombobulate_|_"))

(vim-tests--test-fresh-buffer-contents-equivalent-inits-and-commands-all-known-inits
    vim-tests/substitute-2
  ((yes-confirm (execute-kbd-macro (kbd "s % s / f o o / d e c o m b o b u l a t e / c n <return> y y")))
   (no-confirm (execute-kbd-macro (kbd "s % s / f o o / d e c o m b o b u l a t e / n <return>"))))
  ((a
    (tests-utils--multiline
     "_|_foo foo"
     "bar"
     "baz"
     "quux"
     "foo"))
   (b
    (tests-utils--multiline
     "foo_|_ foo"
     "bar"
     "baz"
     "quux"
     "foo"))
   (c
    (tests-utils--multiline
     "foo foo"
     "_|_bar"
     "baz"
     "quux"
     "foo"))
   (d
    (tests-utils--multiline
     "foo foo"
     "bar"
     "baz"
     "_|_quux"
     "foo"))
   (e
    (tests-utils--multiline
     "foo foo"
     "bar"
     "baz"
     "quux_|_"
     "foo")
    (f
     (tests-utils--multiline
      "foo foo"
      "bar"
      "baz"
      "quux"
      "_|_foo"))
    (g
     (tests-utils--multiline
      "foo foo"
      "bar"
      "baz"
      "quux"
      "foo_|_"))))
  (tests-utils--multiline
   "decombobulate foo"
   "bar"
   "baz"
   "quux"
   "decombobulate_|_"))

(vim-tests--test-fresh-buffer-contents-equivalent-inits-and-commands-all-known-inits
    vim-tests/substitute-3
  ((yes-confirm (execute-kbd-macro (kbd "s % s / e / X X X / c n <return> y y")))
   (no-confirm (execute-kbd-macro (kbd "s % s / e / X X X / n <return>"))))
  ((a
    (tests-utils--multiline
     "_|_e e"
     "bar"
     "baz"
     "quux"
     "e"))
   (b
    (tests-utils--multiline
     "e _|_e"
     "bar"
     "baz"
     "quux"
     "e"))
   (c
    (tests-utils--multiline
     "e e_|_"
     "bar"
     "baz"
     "quux"
     "e"))
   (d
    (tests-utils--multiline
     "e e"
     "bar_|_"
     "baz"
     "quux"
     "e")))
  (tests-utils--multiline
   "XXX e"
   "bar"
   "baz"
   "quux"
   "XXX_|_"))

(vim-tests--test-fresh-buffer-contents-equivalent-inits-and-commands-all-known-inits
    vim-tests/substitute-4
  ((yes-confirm (execute-kbd-macro (kbd "s % s / e / X X X / c <return> y y y")))
   (no-confirm (execute-kbd-macro (kbd "s % s / e / X X X / <return>"))))
  ((a
    (tests-utils--multiline
     "_|_e e"
     "bar"
     "baz"
     "quux"
     "e"))
   (b
    (tests-utils--multiline
     "e _|_e"
     "bar"
     "baz"
     "quux"
     "e"))
   (c
    (tests-utils--multiline
     "e e_|_"
     "bar"
     "baz"
     "quux"
     "e"))
   (d
    (tests-utils--multiline
     "e e"
     "bar_|_"
     "baz"
     "quux"
     "e")))
  (tests-utils--multiline
   "XXX XXX"
   "bar"
   "baz"
   "quux"
   "XXX_|_"))

(vim-tests--test-fresh-buffer-contents-equivalent-inits-and-commands-all-known-inits
    vim-tests/substitute-5
  ((no-confirm (execute-kbd-macro (kbd "V 4 h s s / \\ ( . * <right> <right> / \" \\ 1 \" <return>"))))
  ((a
    (tests-utils--multiline
     ""
     "_|_e e"
     "bar"
     ""
     "quux"
     "e"
     "")))
  (tests-utils--multiline
     ""
     "\"e e\""
     "\"bar\""
     "\"\""
     "\"quux\""
     "\"e\"_|_"
     ""))

(vim-tests--test-fresh-buffer-contents-equivalent-inits-and-commands-all-known-inits
 vim-tests/substitute-6
 ((no-confirm
   (condition-case nil
       (execute-kbd-macro (kbd "s % s / U 1 / P a r 1 / <escape>"))
     (quit t))))
 ((a
   (tests-utils--multiline
    "_|_"
    "- | @since base-4.21.0.0"
    "instance Eq1 U1 where"
    "  liftEq _ = \_ _ -> True"
    ""
    "-- | @since base-4.21.0.0"
    "instance Ord1 U1 where"
    "  liftCompare _ = \_ _ -> EQ"
    ""
    "-- | @since base-4.21.0.0"
    "instance Show1 U1 where"
    "  liftShowsPrec _ _ _ U1 = showString U1"
    ""
    "-- | @since base-4.21.0.0"
    ""
    "instance Read1 U1 where"
    "  liftReadPrec _ _ ="
    "    parens (expectP (Ident U1) *> pure U1)"
    ""
    "  liftReadListPrec  = liftReadListPrecDefault"
    "  liftReadList      = liftReadListDefault"
    "")))
 (tests-utils--multiline
  "_|_"
  "- | @since base-4.21.0.0"
  "instance Eq1 U1 where"
  "  liftEq _ = \_ _ -> True"
  ""
  "-- | @since base-4.21.0.0"
  "instance Ord1 U1 where"
  "  liftCompare _ = \_ _ -> EQ"
  ""
  "-- | @since base-4.21.0.0"
  "instance Show1 U1 where"
  "  liftShowsPrec _ _ _ U1 = showString U1"
  ""
  "-- | @since base-4.21.0.0"
  ""
  "instance Read1 U1 where"
  "  liftReadPrec _ _ ="
  "    parens (expectP (Ident U1) *> pure U1)"
  ""
  "  liftReadListPrec  = liftReadListPrecDefault"
  "  liftReadList      = liftReadListDefault"
  ""))

(vim-tests--test-fresh-buffer-contents-equivalent-inits-and-commands-all-known-inits
    vim-tests/substitute-7
  ((no-confirm (execute-kbd-macro (kbd "s % s / U 1 / P a r 1 / <return>"))))
  ((a
    (tests-utils--multiline
     "_|_"
     "- | @since base-4.21.0.0"
     "instance Eq1 U1 where"
     "  liftEq _ = \\_ _ -> True"
     ""
     "-- | @since base-4.21.0.0"
     "instance Ord1 U1 where"
     "  liftCompare _ = \\_ _ -> EQ"
     ""
     "-- | @since base-4.21.0.0"
     "instance Show1 U1 where"
     "  liftShowsPrec _ _ _ U1 = showString U1"
     ""
     "-- | @since base-4.21.0.0"
     ""
     "instance Read1 U1 where"
     "  liftReadPrec _ _ ="
     "    parens (expectP (Ident U1) *> pure U1)"
     ""
     "  liftReadListPrec  = liftReadListPrecDefault"
     "  liftReadList      = liftReadListDefault"
     "")))
  (tests-utils--multiline
   ""
   "- | @since base-4.21.0.0"
   "instance Eq1 Par1 where"
   "  liftEq _ = \\_ _ -> True"
   ""
   "-- | @since base-4.21.0.0"
   "instance Ord1 Par1 where"
   "  liftCompare _ = \\_ _ -> EQ"
   ""
   "-- | @since base-4.21.0.0"
   "instance Show1 Par1 where"
   "  liftShowsPrec _ _ _ Par1 = showString Par1"
   ""
   "-- | @since base-4.21.0.0"
   ""
   "instance Read1 Par1 where"
   "  liftReadPrec _ _ ="
   "    parens (expectP (Ident Par1) *> pure Par1_|_)"
   ""
   "  liftReadListPrec  = liftReadListPrecDefault"
   "  liftReadList      = liftReadListDefault"
   ""))

(vim-tests--test-fresh-buffer-contents-equivalent-inits-and-commands-all-known-inits
    vim-tests/substitute-8
  ((regular  (execute-kbd-macro (kbd "v <down> s s / foo / bar <return>")))
   (linewise (execute-kbd-macro (kbd "V <down> s s / foo / bar <return>"))))
  ((a
    (tests-utils--multiline
     ""
     "foo"
     "_|_"
     "foo"
     "foo"
     ""
     "quux"
     "")))
  (tests-utils--multiline
   ""
   "foo"
   ""
   "bar"
   "bar_|_"
   ""
   "quux"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/substitute-adjacent-1
    (execute-kbd-macro (kbd "s % s / f o o / b a r <return>"))
  (tests-utils--multiline
   "_|_"
   "foofoo")
  (tests-utils--multiline
   ""
   "barbar_|_"))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/substitute-adjacent-2
    (execute-kbd-macro (kbd "s % s / f o o / b a r <return>"))
  (tests-utils--multiline
   "_|_foofoo")
  (tests-utils--multiline
   "barbar_|_"))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/substitute-adjacent-2a
    (execute-kbd-macro (kbd "s s / f o o / b a r <return>"))
  (tests-utils--multiline
   "_|_foofoo")
  (tests-utils--multiline
   "barbar_|_"))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/substitute-adjacent-3
    (execute-kbd-macro (kbd "s % s / f o o / b a r <return>"))
  (tests-utils--multiline
   "_|_foofoo"
   "")
  (tests-utils--multiline
   "barbar_|_"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/substitute-adjacent-4
    (execute-kbd-macro (kbd "s % s / o / x <return>"))
  (tests-utils--multiline
   "_|_"
   "foofoo"
   "")
  (tests-utils--multiline
   ""
   "fxxfxx_|_"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/substitute-adjacent-5
    (execute-kbd-macro (kbd "s s / o ? / x <return>"))
  (tests-utils--multiline
   ""
   "_|_foofoo"
   "")
  (tests-utils--multiline
   ""
   "xfxxfxx_|_"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/substitute-adjacent-6
    (execute-kbd-macro (kbd "s % s / \\ ( . * <right> <right> / \" \\ 1 \" <return>"))
  (tests-utils--multiline
   "_|_"
   ""
   ""
   "foo"
   ""
   ""
   "")
  (tests-utils--multiline
   "\"\""
   "\"\""
   "\"\""
   "\"foo\""
   "\"\""
   "\"\"_|_"
   ""))

(ert-deftest vim-tests/indent-region/c-mode-1 ()
  (vim-tests--test-fresh-buffer-contents-init
      (c-mode)
      (execute-kbd-macro (kbd "V m <tab>"))
    (tests-utils--multiline
     ""
     "foo() {"
     "while (1) _|_{"
     "if (condition()) {"
     "break;"
     "}"
     "process();"
     "}"
     "}"
     "")
    (tests-utils--multiline
     ""
     "foo() {"
     "    while (1) {"
     "        if (condition()) {"
     "            break;"
     "        }"
     "        process();"
     "_|_    }"
     "}"
     "")))

(ert-deftest vim-tests/indent-region/c-mode-2 ()
  (vim-tests--test-fresh-buffer-contents-init
      (progn
        (c-mode)
        (indent-tabs-mode +1)
        (setq-local tab-width 4
                    c-basic-offset 4))
      (execute-kbd-macro (kbd "V m <tab>"))
    (tests-utils--multiline
     ""
     "foo() {"
     "while (1) _|_{"
     "if (condition()) {"
     "break;"
     "}"
     "process();"
     "}"
     "}"
     "")
    (tests-utils--multiline
     ""
     "foo() {"
     "\twhile (1) {"
     "\t\tif (condition()) {"
     "\t\t\tbreak;"
     "\t\t}"
     "\t\tprocess();"
     "_|_\t}"
     "}"
     "")))

(vim-tests--default-test-buffer-contents*
 :modes
 (nix-mode)
 :name
 vim-tests/search-for-nix-symbol-at-point-1
 :action
 (execute-kbd-macro (kbd "*"))
 :contents
 (tests-utils--multiline
  ""
  "let b_|_ar = 1;"
  "in bar"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "let bar = 1;"
  "in bar_|_"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (nix-mode)
 :name
 vim-tests/search-for-nix-symbol-at-point-2a
 :action
 (execute-kbd-macro (kbd "*"))
 :contents
 (tests-utils--multiline
  ""
  "let b_|_ar' = 1;"
  "in bar + bar'"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "let bar' = 1;"
  "in bar + bar'_|_"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (nix-mode)
 :name
 vim-tests/search-for-nix-symbol-at-point-2b
 :action
 (execute-kbd-macro (kbd "*"))
 :contents
 (tests-utils--multiline
  ""
  "let b_|_ar' = 1;"
  "in bar'' + bar'"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "let bar' = 1;"
  "in bar'' + bar'_|_"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (nix-mode)
 :name
 vim-tests/search-for-nix-symbol-at-point-3
 :action
 (execute-kbd-macro (kbd "*"))
 :contents
 (tests-utils--multiline
  ""
  "let f_|_oo = 1;"
  "in foo-bar + foo + baz"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "let foo = 1;"
  "in foo-bar + foo_|_ + baz"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (nix-mode)
 :name
 vim-tests/search-for-nix-symbol-at-point-4
 :action
 (execute-kbd-macro (kbd "* u"))
 :contents
 (tests-utils--multiline
  ""
  "let b_|_ar' = 1;"
  "in bar'' + bar' + bar'' + bar'"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "let bar' = 1;"
  "in bar'' + bar' + bar'' + bar'_|_"
  ""))

(vim-tests--default-test-buffer-contents*
 :modes
 (nix-mode)
 :name
 vim-tests/search-for-nix-symbol-at-point-5
 :action
 (execute-kbd-macro (kbd "*"))
 :contents
 (tests-utils--multiline
  ""
  "let b_|_ar = 1;"
  "in bar' + foo-bar + bar + foo"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "let bar = 1;"
  "in bar' + foo-bar + bar_|_ + foo"
  ""))

(vim-tests--test-fresh-buffer-contents-equivalent-commands*
 :modes (nix-mode)
 :names-and-actions
 ((vim-tests/search-for-nix-symbol-at-point-6a (execute-kbd-macro (kbd "*")))
  (vim-tests/search-for-nix-symbol-at-point-6b (search-for-nix-symbol-at-point-forward 1)))
 :contents
 (tests-utils--multiline
  "{"
  "  _|_lib = pkgs.foo;"
  "  bar = pkgs.lib.quux;"
  "}")
 :expected-value
 (tests-utils--multiline
  "{"
  "  lib = pkgs.foo;"
  "  bar = pkgs.lib_|_.quux;"
  "}"))

(vim-tests--default-test-buffer-contents*
 :modes
 (nix-mode)
 :name
 vim-tests/search-for-nix-symbol-at-point-7
 :action
 (execute-kbd-macro (kbd "*"))
 :contents
 (tests-utils--multiline
  ""
  "let f_|_oo-bar = 1;"
  "in foo + foo-bar + baz"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "let foo-bar = 1;"
  "in foo + foo-bar_|_ + baz"
  ""))

(vim-tests--test-fresh-buffer-contents-equivalent-commands*
 :modes (nix-mode)
 :names-and-actions
 ((vim-tests/search-for-nix-symbol-at-point-8a (execute-kbd-macro (kbd "*")))
  (vim-tests/search-for-nix-symbol-at-point-8b (search-for-nix-symbol-at-point-forward 1)))
 :contents
 (tests-utils--multiline
  "de_|_bug: {"
  "  lib = debug_info pkgs.foo;"
  "  bar = pkgs.lib.quux debug;"
  "}")
 :expected-value
 (tests-utils--multiline
  "debug: {"
  "  lib = debug_info pkgs.foo;"
  "  bar = pkgs.lib.quux debug_|_;"
  "}"))

(vim-tests--test-fresh-buffer-contents-equivalent-inits-and-commands-all-known-inits
    vim-tests/shell-command-on-region-1a
  ((default (execute-kbd-macro (kbd "v E s ! e c h o SPC - n SPC q u u x <return>"))))
  ((a
    (tests-utils--multiline
     "foo _|_bar baz")))
  (tests-utils--multiline
   "foo _|_quux baz"))

(vim-tests--test-fresh-buffer-contents-equivalent-inits-and-commands-all-known-inits
    vim-tests/shell-command-on-region-1b
  ((default (execute-kbd-macro (kbd "v E s ! e c h o SPC - n SPC q u u x <return>"))))
  ((a
    (tests-utils--multiline
     ""
     "foo _|_bar baz")))
  (tests-utils--multiline
   ""
   "foo _|_quux baz"))

(vim-tests--test-fresh-buffer-contents-equivalent-inits-and-commands-all-known-inits
    vim-tests/shell-command-on-region-1c
  ((default (execute-kbd-macro (kbd "v E s ! e c h o SPC - n SPC q u u x <return>"))))
  ((a
    (tests-utils--multiline
     "foo _|_bar baz"
     "")))
  (tests-utils--multiline
   "foo _|_quux baz"
   ""))

(vim-tests--test-fresh-buffer-contents-equivalent-inits-and-commands-all-known-inits
    vim-tests/shell-command-on-region-1d
  ((default (execute-kbd-macro (kbd "v E s ! e c h o SPC - n SPC q u u x <return>"))))
  ((a
    (tests-utils--multiline
     ""
     "foo _|_bar baz"
     "")))
  (tests-utils--multiline
   ""
   "foo _|_quux baz"
   ""))

(vim-tests--test-fresh-buffer-contents-equivalent-inits-and-commands-all-known-inits
    vim-tests/shell-command-on-region-2a
  ((default (execute-kbd-macro (kbd "V s ! e c h o SPC - n SPC q u u x <return>"))))
  ((a
    (tests-utils--multiline
     "foo _|_bar baz")))
  (tests-utils--multiline
   "_|_quux"))

(vim-tests--test-fresh-buffer-contents-equivalent-inits-and-commands-all-known-inits
    vim-tests/shell-command-on-region-2b
  ((default (execute-kbd-macro (kbd "V s ! e c h o SPC - n SPC q u u x <return>"))))
  ((a
    (tests-utils--multiline
     ""
     "foo _|_bar baz")))
  (tests-utils--multiline
   ""
   "_|_quux"))

(vim-tests--test-fresh-buffer-contents-equivalent-inits-and-commands-all-known-inits
    vim-tests/shell-command-on-region-2c
  ((default (execute-kbd-macro (kbd "V s ! e c h o SPC - n SPC q u u x <return>"))))
  ((a
    (tests-utils--multiline
     "foo _|_bar baz"
     "")))
  (tests-utils--multiline
   "_|_quux"
   ""))

(vim-tests--test-fresh-buffer-contents-equivalent-inits-and-commands-all-known-inits
    vim-tests/shell-command-on-region-2d
  ((default (execute-kbd-macro (kbd "V s ! e c h o SPC - n SPC q u u x <return>"))))
  ((a
    (tests-utils--multiline
     ""
     "foo _|_bar baz"
     "")))
  (tests-utils--multiline
   ""
   "_|_quux"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/insert-1
    (execute-kbd-macro (kbd "i f o o <escape>"))
  (tests-utils--multiline
   ""
   "_|_"
   "")
  (tests-utils--multiline
   ""
   "fo_|_o"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/insert-2
    (execute-kbd-macro (kbd "i f o o <escape>"))
  (tests-utils--multiline
   ""
   "x_|_y"
   "")
  (tests-utils--multiline
   ""
   "xfo_|_oy"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/insert-3
    (execute-kbd-macro (kbd "i f o o <escape> ."))
  (tests-utils--multiline
   ""
   "x_|_y"
   "")
  (tests-utils--multiline
   ""
   "xfofo_|_ooy"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes
    vim-tests/insert-4
    (execute-kbd-macro (kbd "2 i f o o <escape>"))
  (tests-utils--multiline
   ""
   "x_|_y"
   "")
  (tests-utils--multiline
   ""
   "xfoofo_|_oy"
   ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-only*
 :modes
 (nix-mode)
 :name
 vim-tests/nix-backward-up-indentation-or-sexp-1a
 :action
 (nix-backward-up-indentation-or-sexp)
 :contents
 (tests-utils--multiline
  ""
  "{"
  "  inputs = {"
  "    nixpkgs-stable = {"
  "      url _|_= \"nixpkgs/nixos-25.11\";"
  "    };"
  "  };"
  "}"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "{"
  "  inputs = {"
  "    nixpkgs-stable = {"
  "      _|_url = \"nixpkgs/nixos-25.11\";"
  "    };"
  "  };"
  "}"
  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-only*
 :modes
 (nix-mode)
 :name
 vim-tests/nix-backward-up-indentation-or-sexp-1b
 :action
 (nix-backward-up-indentation-or-sexp)
 :contents
 (tests-utils--multiline
  ""
  "{"
  "  inputs = {"
  "    nixpkgs-stable = {"
  "      _|_url = \"nixpkgs/nixos-25.11\";"
  "    };"
  "  };"
  "}"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "{"
  "  inputs = {"
  "    nixpkgs-stable = _|_{"
  "      url = \"nixpkgs/nixos-25.11\";"
  "    };"
  "  };"
  "}"
  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-only*
 :modes
 (nix-mode)
 :name
 vim-tests/nix-backward-up-indentation-or-sexp-1c
 :action
 (nix-backward-up-indentation-or-sexp)
 :contents
 (tests-utils--multiline
  ""
  "{"
  "  inputs = {"
  "    nixpkgs-stable = _|_{"
  "      url = \"nixpkgs/nixos-25.11\";"
  "    };"
  "  };"
  "}"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "{"
  "  inputs = {"
  "    _|_nixpkgs-stable = {"
  "      url = \"nixpkgs/nixos-25.11\";"
  "    };"
  "  };"
  "}"
  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-only*
 :modes
 (nix-mode)
 :name
 vim-tests/nix-backward-up-indentation-or-sexp-1d
 :action
 (nix-backward-up-indentation-or-sexp)
 :contents
 (tests-utils--multiline
  ""
  "{"
  "  inputs = {"
  "    _|_nixpkgs-stable = {"
  "      url = \"nixpkgs/nixos-25.11\";"
  "    };"
  "  };"
  "}"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "{"
  "  inputs = _|_{"
  "    nixpkgs-stable = {"
  "      url = \"nixpkgs/nixos-25.11\";"
  "    };"
  "  };"
  "}"
  ""))

(vim-tests--test-fresh-buffer-contents-init-standard-modes-only*
 :modes
 (nix-mode)
 :name
 vim-tests/nix-backward-up-indentation-or-sexp-1e
 :action
 (nix-backward-up-indentation-or-sexp)
 :contents
 (tests-utils--multiline
  ""
  "{"
  "  inputs = _|_{"
  "    nixpkgs-stable = {"
  "      url = \"nixpkgs/nixos-25.11\";"
  "    };"
  "  };"
  "}"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "{"
  "  _|_inputs = {"
  "    nixpkgs-stable = {"
  "      url = \"nixpkgs/nixos-25.11\";"
  "    };"
  "  };"
  "}"
  ""))

(vim-tests--test-fresh-buffer-contents-equivalent-commands*
 :modes
 (nix-mode)
 :names-and-actions
 ((vim-tests/nix-up-sexp-1a (skip-if-no-treesitter!) (execute-kbd-macro (kbd "q")))
  (vim-tests/nix-up-sexp-1b (skip-if-no-treesitter!) (nix-up-sexp)))
 :contents
 (tests-utils--multiline
  "pkgs.runCommand (\"wrapped-\" + source) {"
  "  nativeBuildInputs = [];"
  "} ''"
  "  mkdir -p \"$out/bin\""
  "  _|_bar = 1"
  "  ${if builtins.isList dests"
  "    then builtins.concatStringsSep \"\\n\" (builtins.map f dests)"
  "    else f dests}"
  "''")
 :expected-value
 (tests-utils--multiline
  "pkgs.runCommand (\"wrapped-\" + source) {"
  "  nativeBuildInputs = [];"
  "} ''"
  "  mkdir -p \"$out/bin\""
  "  bar = 1"
  "  ${if builtins.isList dests"
  "    then builtins.concatStringsSep \"\\n\" (builtins.map f dests)"
  "    else f dests}"
  "''_|_"))

(vim-tests--test-fresh-buffer-contents-equivalent-commands*
 :modes
 (nix-mode)
 :names-and-actions
 ((vim-tests/nix-up-sexp-1c (skip-if-no-treesitter!) (execute-kbd-macro (kbd "q")))
  (vim-tests/nix-up-sexp-1d (skip-if-no-treesitter!) (nix-up-sexp)))
 :contents
 (tests-utils--multiline
  "pkgs.runCommand (\"wrapped-\" + source) {"
  "  nativeBuildInputs = [];"
  "} ''"
  "  mkdir -p \"$out/bin\""
  "  bar = 1"
  "  ${if builtins.isList dests"
  "    then _|_builtins.concatStringsSep \"\\n\" (builtins.map f dests)"
  "    else f dests}"
  "''")
 :expected-value
 (tests-utils--multiline
  "pkgs.runCommand (\"wrapped-\" + source) {"
  "  nativeBuildInputs = [];"
  "} ''"
  "  mkdir -p \"$out/bin\""
  "  bar = 1"
  "  ${if builtins.isList dests"
  "    then builtins.concatStringsSep \"\\n\" (builtins.map f dests)"
  "    else f dests}_|_"
  "''"))

(vim-tests--test-fresh-buffer-contents-equivalent-commands*
 :modes
 (nix-mode)
 :names-and-actions
 ((vim-tests/nix-up-sexp-1e (skip-if-no-treesitter!) (execute-kbd-macro (kbd "q")))
  (vim-tests/nix-up-sexp-1f (skip-if-no-treesitter!) (nix-up-sexp)))
 :contents
 (tests-utils--multiline
  "pkgs.runCommand (\"wrapped-\" + source) {"
  "  nativeBuildInputs = [];"
  "} ''"
  "  mkdir -p \"$out/bin\""
  "  bar = 1"
  "  ${if builtins.isList dests"
  "    then builtins.concatStringsSep \"\\n\" (builtins.map _|_f dests)"
  "    else f dests}"
  "''")
 :expected-value
 (tests-utils--multiline
  "pkgs.runCommand (\"wrapped-\" + source) {"
  "  nativeBuildInputs = [];"
  "} ''"
  "  mkdir -p \"$out/bin\""
  "  bar = 1"
  "  ${if builtins.isList dests"
  "    then builtins.concatStringsSep \"\\n\" (builtins.map f dests)_|_"
  "    else f dests}"
  "''"))

(vim-tests--test-fresh-buffer-contents-equivalent-commands*
 :modes
 (nix-mode)
 :names-and-actions
 ((vim-tests/nix-up-sexp-1g (skip-if-no-treesitter!) (execute-kbd-macro (kbd "q")))
  (vim-tests/nix-up-sexp-1h (skip-if-no-treesitter!) (nix-up-sexp)))
 :contents
 (tests-utils--multiline
  "pkgs.runCommand (\"wrapped-\" + source) {"
  "  nativeBuildInputs = [];"
  "} ''"
  "  mkdir -p \"$out/bin\""
  "  bar = 1"
  "  ${if builtins.isList dests"
  "    then builtins.concatStringsSep \"\\n\" (builtins.map f dests)_|_"
  "    else f dests}"
  "''")
 :expected-value
 (tests-utils--multiline
  "pkgs.runCommand (\"wrapped-\" + source) {"
  "  nativeBuildInputs = [];"
  "} ''"
  "  mkdir -p \"$out/bin\""
  "  bar = 1"
  "  ${if builtins.isList dests"
  "    then builtins.concatStringsSep \"\\n\" (builtins.map f dests)"
  "    else f dests}_|_"
  "''"))

(vim-tests--test-fresh-buffer-contents-equivalent-commands*
 :modes
 (nix-mode)
 :names-and-actions
 ((vim-tests/nix-up-sexp-1i (skip-if-no-treesitter!) (execute-kbd-macro (kbd "q")))
  (vim-tests/nix-up-sexp-1j (skip-if-no-treesitter!) (nix-up-sexp)))
 :contents
 (tests-utils--multiline
  "pkgs.runCommand (\"wrapped-\" + source) {"
  "  nativeBuildInputs = [ 1 2 _|_3 ];"
  "} ''"
  "  mkdir -p \"$out/bin\""
  "  bar = 1"
  "  ${if builtins.isList dests"
  "    then builtins.concatStringsSep \"\\n\" (builtins.map f dests)"
  "    else f dests}"
  "''")
 :expected-value
 (tests-utils--multiline
  "pkgs.runCommand (\"wrapped-\" + source) {"
  "  nativeBuildInputs = [ 1 2 3 ]_|_;"
  "} ''"
  "  mkdir -p \"$out/bin\""
  "  bar = 1"
  "  ${if builtins.isList dests"
  "    then builtins.concatStringsSep \"\\n\" (builtins.map f dests)"
  "    else f dests}"
  "''"))

(vim-tests--test-fresh-buffer-contents-equivalent-commands*
 :modes
 (nix-mode)
 :names-and-actions
 ((vim-tests/nix-up-sexp-1k (skip-if-no-treesitter!) (execute-kbd-macro (kbd "q")))
  (vim-tests/nix-up-sexp-1l (skip-if-no-treesitter!) (nix-up-sexp)))
 :contents
 (tests-utils--multiline
  "pkgs.runCommand (\"wrapped-\" + source) {"
  "  nativeBuildInputs = [ 1 2 3 ]_|_;"
  "} ''"
  "  mkdir -p \"$out/bin\""
  "  bar = 1"
  "  ${if builtins.isList dests"
  "    then builtins.concatStringsSep \"\\n\" (builtins.map f dests)"
  "    else f dests}"
  "''")
 :expected-value
 (tests-utils--multiline
  "pkgs.runCommand (\"wrapped-\" + source) {"
  "  nativeBuildInputs = [ 1 2 3 ];"
  "}_|_ ''"
  "  mkdir -p \"$out/bin\""
  "  bar = 1"
  "  ${if builtins.isList dests"
  "    then builtins.concatStringsSep \"\\n\" (builtins.map f dests)"
  "    else f dests}"
  "''"))

(vim-tests--test-fresh-buffer-contents-equivalent-commands*
 :modes
 (nix-mode)
 :names-and-actions
 ((vim-tests/nix-up-sexp-1m (skip-if-no-treesitter!) (execute-kbd-macro (kbd "q")))
  (vim-tests/nix-up-sexp-1n (skip-if-no-treesitter!) (nix-up-sexp)))
 :contents
 (tests-utils--multiline
  "pkgs.runCommand (\"wrapped-\"_|_ + source) {"
  "  nativeBuildInputs = [ 1 2 3 ];"
  "} ''"
  "  mkdir -p \"$out/bin\""
  "  bar = 1"
  "  ${if builtins.isList dests"
  "    then builtins.concatStringsSep \"\\n\" (builtins.map f dests)"
  "    else f dests}"
  "''")
 :expected-value
 (tests-utils--multiline
  "pkgs.runCommand (\"wrapped-\" + source)_|_ {"
  "  nativeBuildInputs = [ 1 2 3 ];"
  "} ''"
  "  mkdir -p \"$out/bin\""
  "  bar = 1"
  "  ${if builtins.isList dests"
  "    then builtins.concatStringsSep \"\\n\" (builtins.map f dests)"
  "    else f dests}"
  "''"))

(vim-tests--test-fresh-buffer-contents-equivalent-commands*
 :modes
 (nix-mode)
 :names-and-actions
 ((vim-tests/nix-up-sexp-2a (skip-if-no-treesitter!) (execute-kbd-macro (kbd "q")))
  (vim-tests/nix-up-sexp-2b (skip-if-no-treesitter!) (nix-up-sexp)))
 :contents
 (tests-utils--multiline
  "let foo = rec {"
  "      a = _|_1;"
  "      b = 2;"
  "    };"
  "in 2")
 :expected-value
 (tests-utils--multiline
  "let foo = rec {"
  "      a = 1;"
  "      b = 2;"
  "    }_|_;"
  "in 2"))

(vim-tests--test-fresh-buffer-contents-init-all
 :name
 vim-tests/paredit-semicolon-1
 :modes
 (emacs-lisp-mode)
 :action
 (paredit-semicolon)
 :contents
 (tests-utils--multiline
  ""
  "  (lambda (node typ)"
  "    (and (treesit-haskell--is-toplevel-function-related-named-node-type? typ)"
  "         _|_(haskell-ts--is-toplevel-node? node)))"
  "")
 :expected-value
 (tests-utils--multiline
  ""
  "  (lambda (node typ)"
  "    (and (treesit-haskell--is-toplevel-function-related-named-node-type? typ)"
  "         ;_|_(haskell-ts--is-toplevel-node? node)"
  "         ))"
  "")
 :fresh-buffer t)

(vim-tests--test-region-result
 :name vim-tests/vim-count-lines-with-correction-1a
 :action
 (should (= (vim-count-lines-with-correction start end) 2))
 :contents
 (tests-utils--multiline
  "_|_abc"
  "_||_def"
  "xyz"
  ""))

(vim-tests--test-region-result
 :name vim-tests/vim-count-lines-with-correction-1b
 :action
 (should (= (vim-count-lines-with-correction start end) 2))
 :contents
 (tests-utils--multiline
  ""
  "_|_abc"
  "_||_def"
  "xyz"
  ""))

(vim-tests--test-region-result
 :name vim-tests/vim-count-lines-with-correction-1c
 :action
 (should (= (vim-count-lines-with-correction start end) 2))
 :contents
 (tests-utils--multiline
  ""
  "a_|_bc"
  "d_||_ef"
  "xyz"
  ""))

(vim-tests--test-region-result
 :name vim-tests/vim-count-lines-with-correction-1d
 :action
 (should (= (vim-count-lines-with-correction start end) 2))
 :contents
 (tests-utils--multiline
  ""
  "abc_|_"
  "def_||_"
  "xyz"
  ""))

(vim-tests--test-region-result
 :name vim-tests/vim-count-lines-with-correction-2a
 :action
 (should (= (vim-count-lines-with-correction start end) 3))
 :contents
 (tests-utils--multiline
  ""
  "_|_abc"
  "def"
  "_||_xyz"
  ""))

(vim-tests--test-region-result
 :name vim-tests/vim-count-lines-with-correction-2b
 :action
 (should (= (vim-count-lines-with-correction start end) 3))
 :contents
 (tests-utils--multiline
  ""
  "a_|_bc"
  "def"
  "x_||_yz"
  ""))

(vim-tests--test-region-result
 :name vim-tests/vim-count-lines-with-correction-2c
 :action
 (should (= (vim-count-lines-with-correction start end) 3))
 :contents
 (tests-utils--multiline
  ""
  "abc_|_"
  "def"
  "_||_xyz"
  ""))

(vim-tests--folding-test-fresh-buffer-contents*
 :name vim-tests/folding-1
 :modes (text-mode)
 :action
 (execute-kbd-macro (kbd "z c"))
 :contents
 (tests-utils--multiline
  "(_|_foo"
  " bar"
  " baz)")
 :expected-value
 (tests-utils--multiline
  "(_|_foo<INVISIBLE>)"))

(vim-tests--folding-test-fresh-buffer-contents*
 :name vim-tests/folding-2
 :modes (text-mode)
 :action
 (execute-kbd-macro (kbd "z c"))
 :contents
 (tests-utils--multiline
  "_|_foo"
  "  bar"
  "  baz"
  "quux")
 :expected-value
 (tests-utils--multiline
  "_|_foo<INVISIBLE>"
  "quux"))

(vim-tests--folding-test-fresh-buffer-contents*
 :name vim-tests/folding-3
 :modes (nix-mode)
 :action
 (execute-kbd-macro (kbd "z c"))
 :contents
 (tests-utils--multiline
  "_|_{"
  "  foo = 1;"
  "  bar = 2;"
  "}")
 :expected-value
 (tests-utils--multiline
  "_|_{<INVISIBLE>}"))

(vim-tests--folding-test-fresh-buffer-contents*
 :name vim-tests/folding-4
 :modes (nix-mode)
 :action
 (execute-kbd-macro (kbd "z c"))
 :contents
 (tests-utils--multiline
  "{"
  "  foo ="
  "    pkgs.pkgsBuildBuild.writeScriptBin \"iserv-wrapper\""
  "      ''"
  "        ISERV_ARGS=''${ISERV_ARGS:-}"
  "        PROXY_ARGS=''${PROXY_ARGS:-}"
  "        ln -s ${win-iserv-proxy-interpreter}/bin/*.dll \"$REMOTE_ISERV\""
  "      '';"
  ""
  "  bar = _|_{"
  "    foo = 1;"
  ""
  "    bar = 2;"
  "  };"
  "}")
 :expected-value
 (tests-utils--multiline
  "{"
  "  foo ="
  "    pkgs.pkgsBuildBuild.writeScriptBin \"iserv-wrapper\""
  "      ''"
  "        ISERV_ARGS=''${ISERV_ARGS:-}"
  "        PROXY_ARGS=''${PROXY_ARGS:-}"
  "        ln -s ${win-iserv-proxy-interpreter}/bin/*.dll \"$REMOTE_ISERV\""
  "      '';"
  ""
  "  bar = _|_{<INVISIBLE>};"
  "}"))

(vim-tests--folding-test-fresh-buffer-contents*
 :name vim-tests/folding-5
 :modes (nix-mode)
 :action
 (execute-kbd-macro (kbd "z c"))
 :contents
 (tests-utils--multiline
  "{"
  "  foo ="
  "    pkgs.pkgsBuildBuild.writeScriptBin \"iserv-wrapper\""
  "      ''_|_"
  "        ISERV_ARGS=''${ISERV_ARGS:-}"
  "        PROXY_ARGS=''${PROXY_ARGS:-}"
  "        ln -s ${win-iserv-proxy-interpreter}/bin/*.dll \"$REMOTE_ISERV\""
  "      '';"
  ""
  "  bar = {"
  "    foo = 1;"
  ""
  "    bar = 2;"
  "  };"
  "}")
 :expected-value
 (tests-utils--multiline
  "{"
  "  foo ="
  "    pkgs.pkgsBuildBuild.writeScriptBin \"iserv-wrapper\""
  "      '_|_'<INVISIBLE>"
  "      '';"
  ""
  "  bar = {"
  "    foo = 1;"
  ""
  "    bar = 2;"
  "  };"
  "}"))

(vim-tests--folding-test-fresh-buffer-contents*
 :name vim-tests/folding-6
 :modes (nix-mode)
 :action
 (execute-kbd-macro (kbd "z c"))
 :contents
 (tests-utils--multiline
  "{"
  "  foo ="
  "    _|_pkgs.pkgsBuildBuild.writeScriptBin \"iserv-wrapper\""
  "      ''"
  "        ISERV_ARGS=''${ISERV_ARGS:-}"
  "        PROXY_ARGS=''${PROXY_ARGS:-}"
  "        ln -s ${win-iserv-proxy-interpreter}/bin/*.dll \"$REMOTE_ISERV\""
  "      '';"
  ""
  "  bar = {"
  "    foo = 1;"
  ""
  "    bar = 2;"
  "  };"
  "}")
 :expected-value
 (tests-utils--multiline
  "{"
  "  foo ="
  "    _|_pkgs.pkgsBuildBuild.writeScriptBin \"iserv-wrapper\"<INVISIBLE>"
  ""
  "  bar = {"
  "    foo = 1;"
  ""
  "    bar = 2;"
  "  };"
  "}"))

(vim-tests--test-fresh-buffer-contents-equivalent-commands*
 :modes (nix-mode)
 :names-and-actions
 ((vim-tests/motion-jump-1aa (execute-kbd-macro (kbd "m")))
  (vim-tests/motion-jump-1ab (pseudovim-motion-jump-item)))
 :contents
 (tests-utils--multiline
  "{"
  "  foo ="
  "    pkgs.pkgsBuildBuild.writeScriptBin \"iserv-wrapper\""
  "      ''"
  "        ISERV_ARGS=''$_|_{ISERV_ARGS:-}"
  "        PROXY_ARGS=''${PROXY_ARGS:-}"
  "        ln -s ${win-iserv-proxy-interpreter}/bin/*.dll \"$REMOTE_ISERV\""
  "      '';"
  "  bar = {"
  "    foo = 1;"
  "    bar = 2;"
  "  };"
  "}")
 :expected-value
 (tests-utils--multiline
  "{"
  "  foo ="
  "    pkgs.pkgsBuildBuild.writeScriptBin \"iserv-wrapper\""
  "      ''"
  "        ISERV_ARGS=''${ISERV_ARGS:-_|_}"
  "        PROXY_ARGS=''${PROXY_ARGS:-}"
  "        ln -s ${win-iserv-proxy-interpreter}/bin/*.dll \"$REMOTE_ISERV\""
  "      '';"
  "  bar = {"
  "    foo = 1;"
  "    bar = 2;"
  "  };"
  "}"))

(vim-tests--test-fresh-buffer-contents-equivalent-commands*
 :modes (nix-mode)
 :names-and-actions
 ((vim-tests/motion-jump-1ba (execute-kbd-macro (kbd "m")))
  (vim-tests/motion-jump-1bb (pseudovim-motion-jump-item)))
 :contents
 (tests-utils--multiline
  "{"
  "  foo ="
  "    pkgs.pkgsBuildBuild.writeScriptBin \"iserv-wrapper\""
  "      ''"
  "        ISERV_ARGS=''${ISERV_ARGS:-}"
  "        PROXY_ARGS=''${PROXY_ARGS:-}"
  "        ln -s $_|_{win-iserv-proxy-interpreter}/bin/*.dll \"$REMOTE_ISERV\""
  "      '';"
  "  bar = {"
  "    foo = 1;"
  "    bar = 2;"
  "  };"
  "}")
 :expected-value
 (tests-utils--multiline
  "{"
  "  foo ="
  "    pkgs.pkgsBuildBuild.writeScriptBin \"iserv-wrapper\""
  "      ''"
  "        ISERV_ARGS=''${ISERV_ARGS:-}"
  "        PROXY_ARGS=''${PROXY_ARGS:-}"
  "        ln -s ${win-iserv-proxy-interpreter_|_}/bin/*.dll \"$REMOTE_ISERV\""
  "      '';"
  "  bar = {"
  "    foo = 1;"
  "    bar = 2;"
  "  };"
  "}"))

(vim-tests--test-fresh-buffer-contents-equivalent-commands*
 :modes (nix-mode)
 :names-and-actions
 ((vim-tests/motion-jump-1ca (execute-kbd-macro (kbd "m")))
  (vim-tests/motion-jump-1cb (pseudovim-motion-jump-item)))
 :contents
 (tests-utils--multiline
  "{"
  "  foo ="
  "    pkgs.pkgsBuildBuild.writeScriptBin \"iserv-wrapper\""
  "      ''"
  "        ISERV_ARGS=''${ISERV_ARGS:-}"
  "        PROXY_ARGS=''${PROXY_ARGS:-}"
  "        ln -s ${win-iserv-proxy-interpreter}/bin/*.dll \"$REMOTE_ISERV\""
  "      '';"
  "  bar = _|_{"
  "    foo = 1;"
  "    bar = 2;"
  "  };"
  "}")
 :expected-value
 (tests-utils--multiline
  "{"
  "  foo ="
  "    pkgs.pkgsBuildBuild.writeScriptBin \"iserv-wrapper\""
  "      ''"
  "        ISERV_ARGS=''${ISERV_ARGS:-}"
  "        PROXY_ARGS=''${PROXY_ARGS:-}"
  "        ln -s ${win-iserv-proxy-interpreter}/bin/*.dll \"$REMOTE_ISERV\""
  "      '';"
  "  bar = {"
  "    foo = 1;"
  "    bar = 2;"
  "  _|_};"
  "}"))

(vim-tests--test-fresh-buffer-contents-equivalent-commands*
 :modes (nix-mode)
 :names-and-actions
 ((vim-tests/motion-jump-1da (execute-kbd-macro (kbd "m")))
  (vim-tests/motion-jump-1db (pseudovim-motion-jump-item)))
 :contents
 (tests-utils--multiline
  "_|_{"
  "  foo ="
  "    pkgs.pkgsBuildBuild.writeScriptBin \"iserv-wrapper\""
  "      ''"
  "        ISERV_ARGS=''${ISERV_ARGS:-}"
  "        PROXY_ARGS=''${PROXY_ARGS:-}"
  "        ln -s ${win-iserv-proxy-interpreter}/bin/*.dll \"$REMOTE_ISERV\""
  "      '';"
  "  bar = {"
  "    foo = 1;"
  "    bar = 2;"
  "  };"
  "}")
 :expected-value
 (tests-utils--multiline
  "{"
  "  foo ="
  "    pkgs.pkgsBuildBuild.writeScriptBin \"iserv-wrapper\""
  "      ''"
  "        ISERV_ARGS=''${ISERV_ARGS:-}"
  "        PROXY_ARGS=''${PROXY_ARGS:-}"
  "        ln -s ${win-iserv-proxy-interpreter}/bin/*.dll \"$REMOTE_ISERV\""
  "      '';"
  "  bar = {"
  "    foo = 1;"
  "    bar = 2;"
  "  };"
  "_|_}"))

(vim-tests--test-fresh-buffer-contents-equivalent-commands*
 :modes (nix-mode)
 :names-and-actions
 ((vim-tests/motion-jump-1ea (execute-kbd-macro (kbd "m")))
  (vim-tests/motion-jump-1eb (pseudovim-motion-jump-item)))
 :contents
 (tests-utils--multiline
  "{"
  "  foo ="
  "    pkgs.pkgsBuildBuild.writeScriptBin \"iserv-wrapper\""
  "      ''"
  "        ISERV_ARGS=''${ISERV_ARGS:-}"
  "        PROXY_ARGS=''${PROXY_ARGS:-}"
  "        ln -s ${win-iserv-proxy-interpreter}/bin/*.dll \"$REMOTE_ISERV\""
  "      '';"
  "  bar = {"
  "    foo = 1;"
  "    bar = 2;"
  "  };"
  "_|_}")
 :expected-value
 (tests-utils--multiline
  "_|_{"
  "  foo ="
  "    pkgs.pkgsBuildBuild.writeScriptBin \"iserv-wrapper\""
  "      ''"
  "        ISERV_ARGS=''${ISERV_ARGS:-}"
  "        PROXY_ARGS=''${PROXY_ARGS:-}"
  "        ln -s ${win-iserv-proxy-interpreter}/bin/*.dll \"$REMOTE_ISERV\""
  "      '';"
  "  bar = {"
  "    foo = 1;"
  "    bar = 2;"
  "  };"
  "}"))

(vim-tests--test-fresh-buffer-contents-equivalent-commands*
 :modes (nix-mode)
 :names-and-actions
 ((vim-tests/motion-jump-2a (execute-kbd-macro (kbd "m")))
  (vim-tests/motion-jump-2b (pseudovim-motion-jump-item)))
 :contents
 (tests-utils--multiline
  "_|_{"
  "  foo ="
  "    let bar = {"
  "          baz = quux.\"${system}\";"
  "        };"
  "    in bar;"
  "}")
 :expected-value
 (tests-utils--multiline
  "{"
  "  foo ="
  "    let bar = {"
  "          baz = quux.\"${system}\";"
  "        };"
  "    in bar;"
  "_|_}"))

(vim-tests--test-fresh-buffer-contents-equivalent-commands*
 :modes (nix-mode)
 :names-and-actions
 ((vim-tests/motion-jump-2c (execute-kbd-macro (kbd "m")))
  (vim-tests/motion-jump-2d (pseudovim-motion-jump-item)))
 :contents
 (tests-utils--multiline
  "{"
  "  foo ="
  "    let bar = {"
  "          baz = quux.\"${system}\";"
  "        };"
  "    in bar;"
  "_|_}")
 :expected-value
 (tests-utils--multiline
  "_|_{"
  "  foo ="
  "    let bar = {"
  "          baz = quux.\"${system}\";"
  "        };"
  "    in bar;"
  "}"))

(vim-tests--test-fresh-buffer-contents-equivalent-commands*
 :modes (nix-mode)
 :names-and-actions
 ((vim-tests/motion-jump-2e (execute-kbd-macro (kbd "m")))
  (vim-tests/motion-jump-2f (pseudovim-motion-jump-item)))
 :contents
 (tests-utils--multiline
  "{"
  "  foo ="
  "    let bar = _|_{"
  "          baz = quux.\"${system}\";"
  "        };"
  "    in bar;"
  "}")
 :expected-value
 (tests-utils--multiline
  "{"
  "  foo ="
  "    let bar = {"
  "          baz = quux.\"${system}\";"
  "        _|_};"
  "    in bar;"
  "}"))

(vim-tests--test-fresh-buffer-contents-equivalent-commands*
 :modes (nix-mode)
 :names-and-actions
 ((vim-tests/motion-jump-2g (execute-kbd-macro (kbd "m")))
  (vim-tests/motion-jump-2h (pseudovim-motion-jump-item)))
 :contents
 (tests-utils--multiline
  "{"
  "  foo ="
  "    let bar = {"
  "          baz = quux.\"$_|_{system}\";"
  "        };"
  "    in bar;"
  "}")
 :expected-value
 (tests-utils--multiline
  "{"
  "  foo ="
  "    let bar = {"
  "          baz = quux.\"${system_|_}\";"
  "        };"
  "    in bar;"
  "}"))

(vim-tests--test-fresh-buffer-contents-equivalent-commands*
 :modes (nix-mode)
 :names-and-actions
 ((vim-tests/motion-jump-3a (execute-kbd-macro (kbd "m")))
  (vim-tests/motion-jump-3b (pseudovim-motion-jump-item)))
 :contents
 (tests-utils--multiline
  "_|_{"
  "  foo ="
  "    let bar = {"
  "          baz = quux.''${system}'';"
  "        };"
  "    in bar;"
  "}")
 :expected-value
 (tests-utils--multiline
  "{"
  "  foo ="
  "    let bar = {"
  "          baz = quux.''${system}'';"
  "        };"
  "    in bar;"
  "_|_}"))

(vim-tests--test-fresh-buffer-contents-equivalent-commands*
 :modes (nix-mode)
 :names-and-actions
 ((vim-tests/motion-jump-3c (execute-kbd-macro (kbd "m")))
  (vim-tests/motion-jump-3d (pseudovim-motion-jump-item)))
 :contents
 (tests-utils--multiline
  "{"
  "  foo ="
  "    let bar = {"
  "          baz = quux.''${system}'';"
  "        };"
  "    in bar;"
  "_|_}")
 :expected-value
 (tests-utils--multiline
  "_|_{"
  "  foo ="
  "    let bar = {"
  "          baz = quux.''${system}'';"
  "        };"
  "    in bar;"
  "}"))

(vim-tests--test-fresh-buffer-contents-equivalent-commands*
 :modes (nix-mode)
 :names-and-actions
 ((vim-tests/motion-jump-3e (execute-kbd-macro (kbd "m")))
  (vim-tests/motion-jump-3f (pseudovim-motion-jump-item)))
 :contents
 (tests-utils--multiline
  "{"
  "  foo ="
  "    let bar = _|_{"
  "          baz = quux.''${system}'';"
  "        };"
  "    in bar;"
  "}")
 :expected-value
 (tests-utils--multiline
  "{"
  "  foo ="
  "    let bar = {"
  "          baz = quux.''${system}'';"
  "        _|_};"
  "    in bar;"
  "}"))

(vim-tests--test-fresh-buffer-contents-equivalent-commands*
 :modes (nix-mode)
 :names-and-actions
 ((vim-tests/motion-jump-3g (execute-kbd-macro (kbd "m")))
  (vim-tests/motion-jump-3h (pseudovim-motion-jump-item)))
 :contents
 (tests-utils--multiline
  "{"
  "  foo ="
  "    let bar = {"
  "          baz = quux.''$_|_{system}'';"
  "        };"
  "    in bar;"
  "}")
 :expected-value
 (tests-utils--multiline
  "{"
  "  foo ="
  "    let bar = {"
  "          baz = quux.''${system_|_}'';"
  "        };"
  "    in bar;"
  "}"))

(vim-tests--test-fresh-buffer-contents-equivalent-commands*
 :modes (nix-mode)
 :names-and-actions
 ((vim-tests/motion-jump-4a (execute-kbd-macro (kbd "m")))
  (vim-tests/motion-jump-4b (pseudovim-motion-jump-item)))
 :contents
 (tests-utils--multiline
  "let bar = _|_{"
  "      baz = quux.\"${system}\";"
  "    };"
  "in bar")
 :expected-value
 (tests-utils--multiline
  "let bar = {"
  "      baz = quux.\"${system}\";"
  "    _|_};"
  "in bar"))

(vim-tests--test-fresh-buffer-contents-equivalent-commands*
 :modes (nix-mode)
 :names-and-actions
 ((vim-tests/motion-jump-5a (execute-kbd-macro (kbd "m")))
  (vim-tests/motion-jump-5b (pseudovim-motion-jump-item)))
 :contents
 (tests-utils--multiline
  "let bar = _|_{"
  "      LIBRARY_PATH = \"${pkgs.lib.makeLibraryPath [cc pkgs.glibc]}:${pkgs.lib.getLib pkgs.libgccjit}/lib/gcc/${stdenv.hostPlatform.config}/${pkgs.lib.getVersion cc}\";"
  "    };"
  "in bar")
 :expected-value
 (tests-utils--multiline
  "let bar = {"
  "      LIBRARY_PATH = \"${pkgs.lib.makeLibraryPath [cc pkgs.glibc]}:${pkgs.lib.getLib pkgs.libgccjit}/lib/gcc/${stdenv.hostPlatform.config}/${pkgs.lib.getVersion cc}\";"
  "    _|_};"
  "in bar"))

(vim-tests--test-fresh-buffer-contents-equivalent-commands*
 :modes (nix-mode)
 :names-and-actions
 ((vim-tests/raise-sexp-1a (execute-kbd-macro (kbd "M-<up>")))
  (vim-tests/raise-sexp-1b (vim:raise-sexp:wrapper)))
 :contents
 (tests-utils--multiline
  "{"
  "  hp2pretty = hlib.justStaticExecutables (hlib.dontCheck _|_hpkgs914.hp2pretty);"
  "}")
 :expected-value
 (tests-utils--multiline
  "{"
  "  hp2pretty = hlib.justStaticExecutables _|_hpkgs914.hp2pretty;"
  "}"))

(vim-tests--test-fresh-buffer-contents-equivalent-commands*
 :modes (nix-mode)
 :names-and-actions
 ((vim-tests/raise-sexp-2a (execute-kbd-macro (kbd "M-<up>")))
  (vim-tests/raise-sexp-2b (vim:raise-sexp:interactive)))
 :contents
 (tests-utils--multiline
  "{"
  "  foo = (func _|_./bar.txt);"
  "}")
 :expected-value
 (tests-utils--multiline
  "{"
  "  foo = _|_./bar.txt;"
  "}"))

(vim-tests--test-fresh-buffer-contents-equivalent-commands*
 :modes (nix-mode)
 :names-and-actions
 ((vim-tests/motion-fwd-word-1a (execute-kbd-macro (kbd "w")))
  (vim-tests/motion-fwd-word-1b (vim:motion-fwd-word:interactive)))
 :contents
 (tests-utils--multiline
  "{"
  "  hp2pretty = hlib.justStaticExecutables (hlib.dontCheck _|_hpkgs914.hp2pretty);"
  "}")
 :expected-value
 (tests-utils--multiline
  "{"
  "  hp2pretty = hlib.justStaticExecutables (hlib.dontCheck hpkgs914_|_.hp2pretty);"
  "}"))

(vim-tests--default-test-buffer-contents*
 :name vim-tests/motion-find-1a
 :action
 (execute-kbd-macro (kbd ", t '"))
 :contents
 "foo 'qu_|_ux' bar"
 :expected-value
 "foo 'qu_|_' bar")

(vim-tests--default-test-buffer-contents*
 :name vim-tests/motion-find-1b
 :action
 (execute-kbd-macro (kbd ", t C-'"))
 :contents
 "foo ‘qu_|_ux’ bar"
 :expected-value
 "foo ‘qu_|_’ bar")

(vim-tests--default-test-buffer-contents*
 :name vim-tests/motion-find-1c
 :action
 (execute-kbd-macro (kbd ", t C-'"))
 :contents
 "x _|_foo ‘quux’ bar"
 :expected-value
 "x _|_‘quux’ bar")

(vim-tests--default-test-buffer-contents*
 :name vim-tests/motion-find-back-1a
 :action
 (execute-kbd-macro (kbd ", T '"))
 :contents
 "foo 'qu_|_ux' bar"
 :expected-value
 "foo '_|_ux' bar")

(vim-tests--default-test-buffer-contents*
 :name vim-tests/motion-find-back-1b
 :action
 (execute-kbd-macro (kbd ", T C-'"))
 :contents
 "foo ‘qu_|_ux’ bar"
 :expected-value
 "foo ‘_|_ux’ bar")

(vim-tests--default-test-buffer-contents*
 :name vim-tests/motion-find-back-1c
 :action
 (execute-kbd-macro (kbd ", T C-'"))
 :contents
 "foo ‘quux’ bar_|_ x"
 :expected-value
 "foo ‘quux’_|_ x")

(vim-tests--default-test-buffer-contents*
 :name vim-tests/motion-find-back-1d
 :action
 (execute-kbd-macro (kbd ", 2 T C-'"))
 :contents
 "foo’s ‘quux’ bar_|_ x"
 :expected-value
 "foo’s ‘_|_ x")

(vim-tests--default-test-buffer-contents*
 :name vim-tests/motion-find-2a
 :action
 (execute-kbd-macro (kbd ", t \""))
 :contents
 "foo \"qu_|_ux\" bar"
 :expected-value
 "foo \"qu_|_\" bar")

(vim-tests--default-test-buffer-contents*
 :name vim-tests/motion-find-2b
 :action
 (execute-kbd-macro (kbd ", t C-\""))
 :contents
 "foo “qu_|_ux” bar"
 :expected-value
 "foo “qu_|_” bar")

(vim-tests--default-test-buffer-contents*
 :name vim-tests/motion-find-2c
 :action
 (execute-kbd-macro (kbd ", t C-\""))
 :contents
 "x _|_foo “quux” bar"
 :expected-value
 "x _|_“quux” bar")

(vim-tests--default-test-buffer-contents*
 :name vim-tests/motion-find-back-2a
 :action
 (execute-kbd-macro (kbd ", T \""))
 :contents
 "foo \"qu_|_ux\" bar"
 :expected-value
 "foo \"_|_ux\" bar")

(vim-tests--default-test-buffer-contents*
 :name vim-tests/motion-find-back-2b
 :action
 (execute-kbd-macro (kbd ", T C-\""))
 :contents
 "foo “qu_|_ux” bar"
 :expected-value
 "foo “_|_ux” bar")

(vim-tests--default-test-buffer-contents*
 :name vim-tests/motion-find-back-2c
 :action
 (execute-kbd-macro (kbd ", T C-\""))
 :contents
 "foo “quux” bar_|_ x"
 :expected-value
 "foo “quux”_|_ x")

(vim-tests--default-test-buffer-contents*
 :name vim-tests/motion-find-3a
 :action
 (execute-kbd-macro (kbd ", f '"))
 :contents
 "foo 'qu_|_ux' bar"
 :expected-value
 "foo 'qu_|_ bar")

(vim-tests--default-test-buffer-contents*
 :name vim-tests/motion-find-3b
 :action
 (execute-kbd-macro (kbd ", f C-'"))
 :contents
 "foo ‘qu_|_ux’ bar"
 :expected-value
 "foo ‘qu_|_ bar")

(vim-tests--default-test-buffer-contents*
 :name vim-tests/motion-find-3c
 :action
 (execute-kbd-macro (kbd ", f C-'"))
 :contents
 "x _|_foo ‘quux’ bar"
 :expected-value
 "x _|_quux’ bar")

(vim-tests--default-test-buffer-contents*
 :name vim-tests/motion-find-back-3a
 :action
 (execute-kbd-macro (kbd ", F '"))
 :contents
 "foo 'qu_|_ux' bar"
 :expected-value
 "foo _|_ux' bar")

(vim-tests--default-test-buffer-contents*
 :name vim-tests/motion-find-back-3b
 :action
 (execute-kbd-macro (kbd ", F C-'"))
 :contents
 "foo ‘qu_|_ux’ bar"
 :expected-value
 "foo _|_ux’ bar")

(vim-tests--default-test-buffer-contents*
 :name vim-tests/motion-find-back-3c
 :action
 (execute-kbd-macro (kbd ", F C-'"))
 :contents
 "foo ‘quux’ bar_|_ x"
 :expected-value
 "foo ‘quux_|_ x")

(vim-tests--default-test-buffer-contents*
 :name vim-tests/motion-find-4a
 :action
 (execute-kbd-macro (kbd ", f \""))
 :contents
 "foo \"qu_|_ux\" bar"
 :expected-value
 "foo \"qu_|_ bar")

(vim-tests--default-test-buffer-contents*
 :name vim-tests/motion-find-4b
 :action
 (execute-kbd-macro (kbd ", f C-\""))
 :contents
 "foo “qu_|_ux” bar"
 :expected-value
 "foo “qu_|_ bar")

(vim-tests--default-test-buffer-contents*
 :name vim-tests/motion-find-4c
 :action
 (execute-kbd-macro (kbd ", f C-\""))
 :contents
 "x _|_foo “quux” bar"
 :expected-value
 "x _|_quux” bar")

(vim-tests--default-test-buffer-contents*
 :name vim-tests/motion-find-back-4a
 :action
 (execute-kbd-macro (kbd ", F \""))
 :contents
 "foo \"qu_|_ux\" bar"
 :expected-value
 "foo _|_ux\" bar")

(vim-tests--default-test-buffer-contents*
 :name vim-tests/motion-find-back-4b
 :action
 (execute-kbd-macro (kbd ", F C-\""))
 :contents
 "foo “qu_|_ux” bar"
 :expected-value
 "foo _|_ux” bar")

(vim-tests--default-test-buffer-contents*
 :name vim-tests/motion-find-back-4c
 :action
 (execute-kbd-macro (kbd ", F C-\""))
 :contents
 "foo “quux” bar_|_ x"
 :expected-value
 "foo “quux_|_ x")

(vim-tests--default-test-buffer-contents*
 :modes (text-mode)
 :name vim-tests/vim:motion-go-to-first-non-blank-beg-1a
 :action
 (execute-kbd-macro (kbd ", g g"))
 :contents
 (tests-utils--multiline
  "foo"
  "qu_|_ux"
  "baz")
 :expected-value
 (tests-utils--multiline
  "_|_ux"
  "baz"))

(vim-tests--default-test-buffer-contents*
 :modes (text-mode)
 :name vim-tests/vim:motion-go-to-first-non-blank-beg-1b
 :action
 (execute-kbd-macro (kbd ", g g"))
 :contents
 (tests-utils--multiline
  "    foo"
  "qu_|_ux"
  "baz")
 :expected-value
 (tests-utils--multiline
  "_|_ux"
  "baz"))

(vim-tests--default-test-buffer-contents*
 :modes (text-mode)
 :name vim-tests/vim:motion-go-to-first-non-blank-beg-2
 :action
 (execute-kbd-macro (kbd "v g g <escape>"))
 :contents
 (tests-utils--multiline
  "line1"
  "line2"
  "line3"
  "line4"
  "li_|_ne5"
  "line6"
  "line7"
  "line8"
  "line9"
  "line10")
 :expected-value
 (tests-utils--multiline
  "_|_line1"
  "line2"
  "line3"
  "line4"
  "line5"
  "line6"
  "line7"
  "line8"
  "line9"
  "line10"))

(vim-tests--default-test-buffer-contents*
 :modes (text-mode)
 :name vim-tests/vim:motion-go-to-first-non-blank-beg-3
 :action
 (execute-kbd-macro (kbd "v 2 g g <escape>"))
 :contents
 (tests-utils--multiline
  "line1"
  "line2"
  "line3"
  "line4"
  "li_|_ne5"
  "line6"
  "line7"
  "line8"
  "line9"
  "line10")
 :expected-value
 (tests-utils--multiline
  "line1"
  "_|_line2"
  "line3"
  "line4"
  "line5"
  "line6"
  "line7"
  "line8"
  "line9"
  "line10"))

(vim-tests--default-test-buffer-contents*
 :modes (text-mode)
 :name vim-tests/vim:motion-go-to-first-non-blank-end-1
 :action
 (execute-kbd-macro (kbd ", G"))
 :contents
 (tests-utils--multiline
  "foo"
  "qu_|_ux"
  "baz")
 :expected-value
 (tests-utils--multiline
  "foo"
  "q_|_u"))

(vim-tests--default-test-buffer-contents*
 :modes (text-mode)
 :name vim-tests/vim:motion-go-to-first-non-blank-end-2a
 :action
 (execute-kbd-macro (kbd ", 7 G"))
 :contents
 (tests-utils--multiline
  "line1"
  "line2"
  "line3"
  "line4"
  "li_|_ne5"
  "line6"
  "line7"
  "line8"
  "line9"
  "line10")
 :expected-value
 (tests-utils--multiline
  "line1"
  "line2"
  "line3"
  "line4"
  "l_|_i"
  "line8"
  "line9"
  "line10"))

(vim-tests--default-test-buffer-contents*
 :modes (text-mode)
 :name vim-tests/vim:motion-go-to-first-non-blank-end-2b
 :action
 (execute-kbd-macro (kbd ", 2 G"))
 :contents
 (tests-utils--multiline
  "line1"
  "line2"
  "line3"
  "line4"
  "li_|_ne5"
  "line6"
  "line7"
  "line8"
  "line9"
  "line10")
 :expected-value
 (tests-utils--multiline
  "line1"
  "_|_ne5"
  "line6"
  "line7"
  "line8"
  "line9"
  "line10"))

(vim-tests--default-test-buffer-contents*
 :modes (text-mode)
 :name vim-tests/vim:motion-go-to-first-non-blank-end-3
 :action
 (execute-kbd-macro (kbd "v G <escape>"))
 :contents
 (tests-utils--multiline
  "line1"
  "line2"
  "line3"
  "line4"
  "li_|_ne5"
  "line6"
  "line7"
  "line8"
  "line9"
  "line10")
 :expected-value
 (tests-utils--multiline
  "line1"
  "line2"
  "line3"
  "line4"
  "line5"
  "line6"
  "line7"
  "line8"
  "line9"
  "line1_|_0"))

(vim-tests--default-test-buffer-contents*
 :modes (text-mode)
 :name vim-tests/vim:motion-go-to-first-non-blank-end-4
 :action
 (execute-kbd-macro (kbd "v 2 G <escape>"))
 :contents
 (tests-utils--multiline
  "line1"
  "line2"
  "line3"
  "line4"
  "li_|_ne5"
  "line6"
  "line7"
  "line8"
  "line9"
  "line10")
 :expected-value
 (tests-utils--multiline
  "line1"
  "_|_line2"
  "line3"
  "line4"
  "line5"
  "line6"
  "line7"
  "line8"
  "line9"
  "line10"))

(vim-tests--default-test-buffer-contents*
 :modes (text-mode)
 :name vim-tests/vim:motion-go-to-first-non-blank-end-5
 :action
 (execute-kbd-macro (kbd "v 8 G <escape>"))
 :contents
 (tests-utils--multiline
  "line1"
  "line2"
  "line3"
  "line4"
  "li_|_ne5"
  "line6"
  "line7"
  "line8"
  "line9"
  "line10")
 :expected-value
 (tests-utils--multiline
  "line1"
  "line2"
  "line3"
  "line4"
  "line5"
  "line6"
  "line7"
  "line_|_8"
  "line9"
  "line10"))

(vim-tests--default-test-buffer-contents*
 :modes (text-mode)
 :name vim-tests/typographic-single-quotes-1a
 :action
 (execute-kbd-macro (kbd "i ' <escape>"))
 :contents
 (tests-utils--multiline
  "foo_|_bar")
 :expected-value
 (tests-utils--multiline
  "foo_|_’bar"))

(vim-tests--default-test-buffer-contents*
 :modes (text-mode)
 :name vim-tests/typographic-single-quotes-1b
 :action
 (execute-kbd-macro (kbd "i C-' <escape>"))
 :contents
 (tests-utils--multiline
  "foo_|_bar")
 :expected-value
 (tests-utils--multiline
  "foo_|_'bar"))

(vim-tests--default-test-buffer-contents*
 :modes (text-mode)
 :name vim-tests/typographic-double-quotes-1a
 :action
 (execute-kbd-macro (kbd "i \" <escape>"))
 :contents
 (tests-utils--multiline
  "foo_|_bar")
 :expected-value
 (tests-utils--multiline
  "foo_|_\"\"bar"))

(vim-tests--default-test-buffer-contents*
 :modes (text-mode)
 :name vim-tests/typographic-double-quotes-1b
 :action
 (execute-kbd-macro (kbd "i ' ' <escape>"))
 :contents
 (tests-utils--multiline
  "foo_|_bar")
 :expected-value
 (tests-utils--multiline
  "foo_|_”bar"))

(vim-tests--default-test-buffer-contents*
 :modes (text-mode)
 :name vim-tests/typographic-double-quotes-1c
 :action
 (execute-kbd-macro (kbd "i C-\" <escape>"))
 :contents
 (tests-utils--multiline
  "foo_|_bar")
 :expected-value
 (tests-utils--multiline
  "foo_|_\"bar"))

(provide 'vim-tests)

;; Local Variables:
;; no-byte-compile: t
;; End:

;; vim-tests.el ends here
