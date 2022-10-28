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

(defn allowed-query [object permission subject]
  (let [rule-symbol (core/object-rule-symbol permission)]
    {:find '[?s]
     :where [['?o :ns (:ns object)]
             ['?o :id (:id object)]
             ['?s :ns (:ns subject)]
             ['?s :id (:id subject)]
             (list rule-symbol '?o '?s)]}))

(defn xtdb-query-relation-users [db rules relation]
  (let [{:keys [object rel]} (core/parse-object relation)
        {:keys [ns id]} object
        rule-symbol (core/object-rule-symbol rel)
        query {:find '[(pull ?u [:id :ns])]
               :where [['?o :ns ns]
                       ['?o :id id]
                       (list rule-symbol '?o '?u)]
               :rules rules}]
    (->> (xt/q db query)
         (map (fn [[{:keys [id ns]}]]
                (str (name ns) ":" (name id))))
         (set))))

(defn xtdb-allowed? [db rules object permission subject]
  (let [object (-> (core/parse-object object) :object)
        subject (-> (core/parse-object subject) :object)
        permission (keyword permission)
        query (-> (allowed-query object permission subject)
                  (assoc :rules rules))]
    (some? (seq (xt/q db query)))))

(defn users-for-relation [relation]
  (xtdb-query-relation-users db rules relation))

(def allowed? (partial xtdb-allowed? db rules))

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
