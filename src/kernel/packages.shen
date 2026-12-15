\\ Keep the kernel exports and leave the Scheme primitives and port names unqualified.

(target "sys.shen")
(exports [*absolute* @p boolean? foreign hash integer? not scm.analyse-symbol? scm.and
          scm.boolean? scm.char-upper-case? scm.equal-hash scm.fxmod scm.integer?
          scm.make-vector scm.not scm.string-ref scm.symbol->string scm.symbol?
          scm.vector shen.analyse-symbol? shen.tuple symbol? update-lambda-table
          variable? vector])

(target "writer.shen")
(exports [foreign pr scm.and scm.flush-output-port scm.or scm.put-bytevector
          scm.put-string scm.shen-string->bytevector scm.should-flush?
          scm.textual-port?])

(target "prolog.shen")
(exports [foreign scm.and scm.fx>? scm.vector-length scm.vector-ref shen.pvar])

(target "reader.shen")
(exports [foreign read-file-as-bytelist read-file-as-string scm.fx-
          scm.read-file-as-bytelist scm.read-file-as-string scm.string-append shen])

(target "dict.shen")
(exports [$%value-not-found%$ foreign scm.eq? scm.hashtable-delete! scm.hashtable-fold
          scm.hashtable-keys scm.hashtable-ref scm.hashtable-set! scm.hashtable-size
          scm.hashtable-values scm.hashtable? scm.make-equal-hashtable
          scm.vector->list])

(target "load.shen")
(exports [foreign scm.raise])

(target "toplevel.shen")
(exports [foreign _scm.repl-read shen.interactive-error? scm.error-location
          scm.remember-exception!])
