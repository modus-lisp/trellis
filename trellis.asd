;;;; trellis.asd -- automatic graph layout in Common Lisp.

(asdf:defsystem "trellis"
  :version "2.2.0"
  :description "Automatic graph layout in Common Lisp: layered (Sugiyama) and
other algorithms, built from the published papers, reading and writing ELK JSON."
  :license "MIT"
  :depends-on ("json-simple")
  :serial t
  :components
  ((:module "src" :serial t
    :components ((:file "package")
                 (:file "util")
                 (:file "graph")
                 (:file "options")
                 (:file "json")
                 (:file "labels")
                 (:file "check")
                 (:file "svg")
                 (:file "engine")
                 (:module "layered" :serial t
                  :components ((:file "lgraph")
                               (:file "import")
                               (:file "cycles")
                               (:file "layering")
                               (:file "dummies")
                               (:file "ports")
                               (:file "crossings")
                               (:file "placement")
                               (:file "routing")
                               (:file "splines")
                               (:file "export")
                               (:file "layered")))
                 (:file "simple")
                 (:file "packing")
                 (:file "tree")
                 (:file "force"))))
  :in-order-to ((test-op (test-op "trellis/test"))))

(asdf:defsystem "trellis/test"
  :description "Unit tests and the ELK corpus conformance suite."
  :depends-on ("trellis")
  :serial t
  :components ((:module "test" :serial t
                :components ((:file "package")
                             (:file "unit")
                             (:file "corpus"))))
  ;; Both return NIL on a failure, and test-op ignores what PERFORM returns, so a
  ;; failure has to be an error here.  The corpus is run without rewriting
  ;; test/corpus-report.md and corpus-results.jsonl: (trellis-test:run-corpus) does that.
  :perform (test-op (o c)
             (let ((unit (uiop:symbol-call :trellis-test :run-unit-tests))
                   (bad (remove-if-not (lambda (r) (member (getf r :status) '(:error :timeout)))
                                       (uiop:symbol-call :trellis-test :run-corpus
                                                         :verbose nil :report nil))))
               (unless unit (error "trellis: unit tests failed"))
               (when bad
                 (error "trellis: ~d corpus case~:p errored or timed out: ~{~a~^ ~}"
                        (length bad) (mapcar (lambda (r) (getf r :id)) bad))))))
