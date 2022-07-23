(ns examples.exclusion
  (:require
   [datomic.client.api :as d]
   [hyperfiddle.rcf :as rcf]
   [rebac.datomic :as rd]))

(def relationships
  "group:test#direct-member@user:alice
   group:test#direct-member@user:eve
   group:test#banned@user:eve")

(def schema
  [[:definition :user]

   [:definition :group
    [:relation :direct-member :user]
    [:relation :banned :user]

    [:permission :member [:- :direct-member :banned]]]])

(let [{:keys [conn rules]} (rd/make-test-connection
                             {:schema schema
                              :relationships relationships})]
  (def conn conn)
  (def rules rules))

(def db (d/db conn))

(defn users-for-relation [relation]
  (rd/query-relation-users db rules relation))

(def allowed? (partial rd/allowed? db rules))

(rcf/tests
 (users-for-relation "group:test#direct-member")
 := #{"user:alice" "user:eve"}

 (users-for-relation "group:test#member")
 := #{"user:alice"}

 (allowed? "group:test" "member" "user:alice")
 := true

 (allowed? "group:test" "member" "user:eve")
 := false)
