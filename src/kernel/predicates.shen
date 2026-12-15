(target "sys.shen")

\\ Use native predicates and check Shen symbol syntax on Chez symbols.
(override not)

(define not
  Val -> ((foreign scm.not) Val))

(override boolean?)

(define boolean?
  Val -> ((foreign scm.boolean?) Val))

(override integer?)

(define integer?
  Val -> ((foreign scm.integer?) Val))

(override variable?)

(define variable?
  Val -> ((foreign scm.and)
          ((foreign scm.symbol?) Val)
          ((foreign scm.char-upper-case?) ((foreign scm.string-ref) ((foreign scm.symbol->string) Val) 0))))

(override analyse-symbol?)

(define analyse-symbol?
  S -> ((foreign scm.analyse-symbol?) S))

(override symbol?)

(define symbol?
  Val -> (and ((foreign scm.symbol?) Val)
              (shen.analyse-symbol? (str Val))))
