(asdf:defsystem "glish"
  :description "Generix LIsp SHell — interactive POSIX/Bash-ergonomic Common Lisp shell"
  :version "0.1.0"
  :depends-on ("sb-posix" "sb-bsd-sockets" "sb-introspect")
  :serial t
  :components
  ((:module "lisp"
    :serial t
    :components
    ((:file "package")
     (:file "posix-shim")
     (:file "ast")
     (:file "lexer")
     (:file "parser")
     (:file "env")
     (:file "jobs")
     (:file "history")
     (:file "restarts")
     (:file "defcmd")
     (:file "data")
     (:file "eval")
     (:file "builtins")
     (:file "prompt")
     (:file "completion-providers")
     (:file "complete")
     (:file "completion-ui")
     (:file "line-editor")
     (:file "main")))))

(asdf:defsystem "glish/side2"
  :description "Optional read-only SIDE2 fleet inspection commands for glish (via cl-side2)"
  :version "0.1.0"
  :depends-on ("glish" "cl-side2")
  :serial t
  :components
  ((:module "lisp"
    :serial t
    :components
    ((:file "side2")))))
