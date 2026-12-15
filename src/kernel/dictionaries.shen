(target "sys.shen")

\\ Hash by the same equality as the native tables.
(override hash)

(define hash
  Val Bound -> ((foreign scm.fxmod) ((foreign scm.equal-hash) Val) Bound))

(target "dict.shen")

\\ Use Chez equal hashtables. The sentinel distinguishes a missing key from any stored value.
(override dict)

(define dict
  Size -> ((foreign scm.make-equal-hashtable) Size))

(override dict?)

(define dict?
  X -> ((foreign scm.hashtable?) X))

(override dict-count)

(define dict-count
  Dict -> ((foreign scm.hashtable-size) Dict))

(override dict->)

(define dict->
  Dict K V -> (do ((foreign scm.hashtable-set!) Dict K V)
                  V))

(override <-dict)

(define <-dict
  Dict K -> (let Res ((foreign scm.hashtable-ref) Dict K $%value-not-found%$)
              (if ((foreign scm.eq?) Res $%value-not-found%$)
                  (error "value ~A not found in dict~%" K)
                  Res)))

(override dict-rm)

(define dict-rm
  Dict K -> (do ((foreign scm.hashtable-delete!) Dict K)
                K))

(override dict-fold)

(define dict-fold
  F Dict Init -> ((foreign scm.hashtable-fold) Dict F Init))

(override dict-keys)

(define dict-keys
  Dict -> ((foreign scm.vector->list)
           ((foreign scm.hashtable-keys) Dict)))

(override dict-values)

(define dict-values
  Dict -> ((foreign scm.vector->list)
           ((foreign scm.hashtable-values) Dict)))
