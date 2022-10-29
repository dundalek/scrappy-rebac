(ns rebac.datalog
  (:require
   [rebac.core :as core]))

(defn allowed-where-parsed [object permission subject]
  (let [rule-symbol (core/object-rule-symbol permission)]
    [['?o :ns (:ns object)]
     ['?o :id (:id object)]
     ['?s :ns (:ns subject)]
     ['?s :id (:id subject)]
     (list rule-symbol '?o '?s)]))

(defn allowed-where [object permission subject]
  (let [object (-> (core/parse-object object) :object)
        subject (-> (core/parse-object subject) :object)
        permission (keyword permission)]
    (allowed-where-parsed object permission subject)))
