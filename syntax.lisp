(in-package :aoc)

;; Here we use MERGE-READTABLES-INTO to merge :MLUTILS-SYNTAX inside :CURRENT;
;; if we used IN-READTABLE instead, we would be forced to call it from each
;; and every problem package...and that would be annoying.
;;
;; This merge runs again whenever the system is reloaded, e.g., by
;; ASDF:TEST-SYSTEM: mgl-pax.asdf (a dependency of named-readtables) depends on
;; the ASDF system itself, which makes every system downstream of it look stale
;; and reload.  The reload redefines MLUTILS-SYNTAX's reader functions, and
;; :CURRENT still holds the previous definitions; CONTINUE replaces them.
(handler-bind ((named-readtables:reader-macro-conflict 'continue))
  (named-readtables:merge-readtables-into :current :mlutils-syntax))
