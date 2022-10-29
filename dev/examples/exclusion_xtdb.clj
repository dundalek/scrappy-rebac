(ns examples.exclusion-xtdb
  (:require
   [hyperfiddle.rcf :as rcf]
   [rebac.core :as core]
   [rebac.xtdb :as rxt]
   [xtdb.api :as xt]))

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

(def node (xt/start-node {}))

(def rules (-> (core/parse-data-schema data-schema)
               (rxt/transform-schema)))

#_(def rules
    '[[(direct-member ?o ?u)
       (or-join
        [?o ?u]
        (and
         [?o :ns :group]
         [?u :rel/direct-member ?o]
         [?u :ns :user]))]
      [(banned ?o ?u)
       (or-join
        [?o ?u]
        (and
         [?o :ns :group]
         [?u :rel/banned ?o]
         [?u :ns :user]))]
      [(member ?o ?u)
       (direct-member ?o ?u)
       (not (banned ?o ?u))]])

(def operations (rxt/parse-tuples relationships))

#_(def operations
    (->>
     [{:ns :group, :id :test, :xt/id -1}
      {:ns :user, :id :alice, :xt/id -2
       :rel/direct-member #{-1}}
      {:ns :user, :id :eve, :xt/id -3
       :rel/direct-member #{-1}
       :rel/banned #{-1}}]
     (map (fn [x]
            [::xt/put x]))))

(xt/submit-tx node operations)

(xt/sync node)

(def db (xt/db node))

(defn users-for-relation [relation]
  (rxt/query-relation-users db rules relation))

(def allowed? (partial rxt/allowed? db rules))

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
