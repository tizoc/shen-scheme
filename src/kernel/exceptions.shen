(target "load.shen")

\\ Unwind temporary declarations without losing the original Chez condition.
(replace-expressions unwind-types
  (match (simple-error (error-to-string E)))
  (with ((foreign scm.raise) E)))

(target "toplevel.shen")

\\ Only the REPL exits on an empty stream. Keep normal reads unchanged.
(replace-expressions read-evaluate-print
  (match (lineread))
  (with (_scm.repl-read (stinput))))

\\ Save the condition for the debugger and optionally display its location.
(override toplevel-display-exception)

(define toplevel-display-exception
  E -> (let Saved ((foreign scm.remember-exception!) E)
            Msg (error-to-string E)
            Loc ((foreign scm.error-location) E)
        (if (shen.interactive-error? E Loc Msg)
            (output "~A" Msg)
            (output "Exception in ~A: ~A" Loc Msg))))
