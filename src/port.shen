\* Copyright (c) 2012-2021 Bruno Deferrari.  All rights reserved. *\
\* BSD 3-Clause License: http://opensource.org/licenses/BSD-3-Clause *\

\\ These functions are specific to the port or required by the kernel.
\\ They do not replace kernel definitions.

(define shen.numbyte?
  N -> ((foreign scm.and) ((foreign scm.fx>=?) N 48) ((foreign scm.fx<=?) N 57)))

\\ Shen/Scheme uses byte streams; S43.1 exposes these hooks publicly.
(define char-stream? S -> false)

(define read-unit-string
  _ -> (error "character input streams are not supported~%"))

(define write-string
  _ _ -> (error "character output streams are not supported~%"))

\* Shen 42.0 expands source input+ calls to shen.input-h+, but its
   lambda table still refers to input+ directly. *\

(define input+
  Type Stream -> (shen.input-h+ Type Stream))

\* factorise *\

\\ Branches are pushed into a stack instead of being evaluated
\\ Then when the parent defun is converted into Scheme code, these
\\ defuns are compiled and embedded into the parent definition.

(define shen.push-factorised-branch
  KL -> (let BS (trap-error (value shen.*branches-stack*) (/. E []))
          (set shen.*branches-stack* [KL | BS])))

(define shen.eval-factorised-branch
  [defun BranchName Args Body] -> (shen.push-factorised-branch [defun BranchName Args Body]))

\* Exit at EOF on an empty REPL line, as Ctrl-D does in other Lisps, instead of
   looping on the reader's "empty stream" error. Only the REPL's own read is
   affected: a program reading (stinput) still gets -1 or that error. *\
(define _scm.repl-read
  Stream -> (let Byte (shen.my-read-byte Stream)
              (if (= Byte -1)
                  (do (nl 1) ((foreign scm.exit) 0))
                  (shen.read-loop Stream Byte [] (/. X (shen.return? X))))))

(package shen []

(define show-exceptions?
  -> (trap-error (value *show-exceptions*) (/. E false)))

(define interactive-error?
  _ _ _ -> true where (not (show-exceptions?))
  E abort _ -> true
  E shen.string-match _ -> true
  E shen.toplineread_loop "line read aborted" -> true
  E shen.f_error "aborted" -> true
  E shen.typecheck-and-evaluate "type error" -> true
  E shen.type-error _ -> true
  _ _ _ -> false)

)
