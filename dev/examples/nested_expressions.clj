(ns examples.nested-expressions
  (:require
   [datomic.client.api :as d]
   [hyperfiddle.rcf :as rcf]
   [rebac.core :as core]
   [rebac.datomic :as rd]))

(def relationships
  "group:club#vip@user:alice
   group:club#vip@user:bob
   group:club#member@user:tom
   group:club#member@user:eve
   group:club#banned@user:eve
   group:club#banned@user:bob")

(def text-schema
  "definition user {}
   definition group {
     relation member: user
     relation vip: user
     relation banned: user

     permission visit = vip + (member - banned)
     permission party = (vip + member) - banned
   }")

(def data-schema
  [[:definition :user]
   [:definition :group

    [:relation :member :user]
    [:relation :vip :user]
    [:relation :banned :user]

    [:permission :visit [:+ :vip [:- :member :banned]]]
    [:permission :party [:- [:+ :vip :member] :banned]]]])

(def conn (rd/make-connection))

(def rules (-> (core/parse-data-schema data-schema)
               (core/transform-schema)))
(def datoms (core/parse-tuples relationships))

(d/transact conn {:tx-data rd/db-schema})
(d/transact conn {:tx-data datoms})

(def db (d/db conn))

(defn users-for-relation [relation]
  (rd/query-relation-users db rules relation))

(def allowed? (partial rd/allowed? db rules))

(rcf/tests
 (core/parse-text-schema text-schema)
 := (core/parse-data-schema data-schema)

 (users-for-relation "group:club#visit")
 := #{"user:alice" "user:bob" "user:tom"}

 (users-for-relation "group:club#party")
 := #{"user:alice" "user:tom"})
