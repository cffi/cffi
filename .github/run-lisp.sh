#!/bin/bash
#
# Run the Lisp that $LISP names through Roswell, with the arguments
# given, for the test steps in workflows/ci.yml.
set -e

extra=()
if [ "$LISP" = abcl ]; then
  # CFFI's ABCL backend needs JNA, which neither the ABCL distribution
  # nor Roswell ships, and ABCL's own (require :jna) only works where
  # Maven can resolve it.
  jar="$HOME/jna.jar"
  if [ ! -s "$jar" ]; then
    curl -fsSL --retry 3 -o "$jar" \
      https://repo1.maven.org/maven2/net/java/dev/jna/jna/5.14.0/jna-5.14.0.jar
  fi
  extra=(-e "(java:add-to-classpath \"$jar\")")
fi

# Without a debugger hook an error during loading drops into the
# debugger, reads EOF and exits 0 -- a green job that ran no tests.
exec ros "${extra[@]}" \
     -e '(setf *debugger-hook*
               (lambda (condition hook)
                 (declare (ignore hook))
                 (format *error-output* "~&Unhandled ~a:~%  ~a~%"
                         (type-of condition) condition)
                 (uiop:quit 3)))' \
     "$@"
