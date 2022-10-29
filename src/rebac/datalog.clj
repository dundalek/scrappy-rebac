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

(defn query-relation-users-find []
  '(pull ?u [:id :ns]))

(defn query-relation-users-where [relation]
  (let [{:keys [object rel]} (core/parse-object relation)
        {:keys [ns id]} object
        rule-symbol (core/object-rule-symbol rel)]
    [['?o :ns ns]
     ['?o :id id]
     (list rule-symbol '?o '?u)]))
