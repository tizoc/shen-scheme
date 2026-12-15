(target "sys.shen")

\\ Build tuples and initialised vectors in one allocation.
(override @p)

(define @p
  X Y -> ((foreign scm.vector) shen.tuple X Y))

(override vector)

(define vector
  N -> (let Vector ((foreign scm.make-vector) (+ N 1) (fail))
            ZeroStamp (address-> Vector 0 N)
          Vector))
