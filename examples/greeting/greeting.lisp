(defpackage :greeting
  (:use :common-lisp)
  (:import-from :autolith-asdf
   #:defskill
   #:defcommand
   #:defcontext))
(in-package :greeting)

(defskill
 (:autolith-skill
  :version      1
  :name         "greet-person"
  :description  "Greets a person by name."
  :instructions "Ask for the person's name, then greet them warmly.")
 :related ("person-known"))

(defcontext "person-known"
  "The person the lode should greet is known to the session.")

(defcommand greet
  "Greets one person by name."
  "(greet NAME)"
  :related ("greet-person")
  :parameters ((name :string "The person's name." :required t))
  (name)
  (format nil "Hello, ~A." name))