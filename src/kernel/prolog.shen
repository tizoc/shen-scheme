(target "prolog.shen")

\\ Check the tag directly, including the length check for empty vectors.
(override pvar?)

(define pvar?
  V -> ((foreign scm.and)
        (absvector? V)
        ((foreign scm.and)
         ((foreign scm.fx>?) ((foreign scm.vector-length) V) 0)
         (= ((foreign scm.vector-ref) V 0) shen.pvar))))
