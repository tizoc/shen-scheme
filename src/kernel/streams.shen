(target "reader.shen")

\\ Let the Chez prelude read whole files relative to the Shen home directory.
(override read-file-as-bytelist)

(define read-file-as-bytelist
  Filename -> ((foreign scm.read-file-as-bytelist) ((foreign scm.string-append) (value *home-directory*) Filename)))

(override read-file-as-string)

(define read-file-as-string
  Filename -> ((foreign scm.read-file-as-string) ((foreign scm.string-append) (value *home-directory*) Filename)))

(target "writer.shen")

\\ Write whole strings to textual or binary ports and flush interactive output.
(override pr)

(define pr
  String Sink -> (trap-error
                  (let P (if ((foreign scm.textual-port?) Sink)
                             ((foreign scm.or) (value *hush*) ((foreign scm.put-string) Sink String))
                             ((foreign scm.or) (value *hush*) ((foreign scm.put-bytevector) Sink ((foreign scm.shen-string->bytevector) String))))
                       F ((foreign scm.and)
                            (not (value *hush*))
                            ((foreign scm.should-flush?) Sink)
                            ((foreign scm.flush-output-port) Sink))
                    String)
                  (/. E String)))
