(target "reader.shen")

\\ Convert a decimal byte with fixnum arithmetic.
(override byte->digit)

(define byte->digit
  N -> ((foreign scm.fx-) N 48))
