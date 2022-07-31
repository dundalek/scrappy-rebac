(ns examples.exclusion
  (:require
   [datomic.client.api :as d]
   [hyperfiddle.rcf :as rcf]
   [rebac.datomic :as rd]
   [rebac.core :as core]))

(def relationships
  "group:test#direct-member@user:alice
   group:test#direct-member@user:eve
   group:test#banned@user:eve")

(def text-schema
  "definition user {}

   definition group {
     relation direct_member: user
     relation banned: user

     permission member = direct_member - banned
   }")

(def data-schema
  [[:definition :user]

   [:definition :group
    [:relation :direct-member :user]
    [:relation :banned :user]

    [:permission :member [:- :direct-member :banned]]]])

(def conn (rd/make-connection))

(def rules (-> (core/parse-data-schema data-schema)
               (core/transform-schema)))
(def datoms (core/parse-tuples relationships))

(d/transact conn {:tx-data rd/db-schema})
(d/transact conn {:tx-data datoms})

(d/transact conn {:tx-data [{:ns :user :id :notroot}]})

(def db (d/db conn))

(defn users-for-relation [relation]
  (rd/query-relation-users db rules relation))

(def allowed? (partial rd/allowed? db rules))

(rcf/tests
 (core/parse-text-schema text-schema)
 := (core/parse-data-schema data-schema)

 (users-for-relation "group:test#direct-member")
 := #{"user:alice" "user:eve"}

 (users-for-relation "group:test#member")
 := #{"user:alice"}

 (allowed? "group:test" "member" "user:alice")
 := true

 (allowed? "group:test" "member" "user:eve")
 := false)
