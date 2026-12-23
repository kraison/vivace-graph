;;;; Features the tests need before any system loads; every runner in
;;;; tests/ loads this first (#10003).

;;; The tests' HTTP client would load OpenSSL, which Windows lacks.  Set
;;; here and not in graph-db.asd: there it would take TLS from any
;;; program that loads a graph and uses Drakma.
#+win32
(pushnew :drakma-no-ssl *features*)
