;;; source.lisp --- definition forms of the definition-lode fixture.

(defpackage :definition-lode (:use :common-lisp))
(in-package :definition-lode)

(autolith-asdf:defskill
 (:autolith-skill
  :version      1
  :name         "greet"
  :description  "Greets the person."
  :instructions "Say hi warmly.")
 :related ("wave" "ghost"))
(autolith-asdf:defskill
 (:autolith-skill
  :version      1
  :name         "wave"
  :description  "Waves."
  :instructions "Wave back."))
(autolith-asdf:defcommand run "Runs the thing." "(run thing)"
  :related ()
  :parameters ((thing :string "The thing to run." :required t))
  (thing) (identity thing))