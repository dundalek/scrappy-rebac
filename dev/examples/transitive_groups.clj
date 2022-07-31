(ns examples.transitive-groups
  (:require
   [datomic.client.api :as d]
   [hyperfiddle.rcf :as rcf]
   [rebac.core :as core]))

(def db-schema [{:db/ident :object
                 :db/valueType :db.type/ref
                 :db/cardinality :db.cardinality/many}

                {:db/ident :subject
                 :db/valueType :db.type/ref
                 :db/cardinality :db.cardinality/many}

                {:db/ident :id
                 :db/valueType :db.type/keyword
                 :db/cardinality :db.cardinality/one}

                {:db/ident :ns
                 :db/valueType :db.type/keyword
                 :db/cardinality :db.cardinality/one}

                {:db/ident :object-rel
                 :db/valueType :db.type/keyword
                 :db/cardinality :db.cardinality/one}

                {:db/ident :subject-rel
                 :db/valueType :db.type/keyword
                 :db/cardinality :db.cardinality/one}])

(def relationships
  "usergroup:productname#manager@user:an_eng_manager
  usergroup:productname#direct_member@user:an_engineer
  usergroup:applications#direct_member@usergroup:productname#member
  resource:promserver#viewer@usergroup:applications#member
  resource:promserver#manager@usergroup:productname#manager")

(def text-schema
  "definition user {}

  definition usergroup {
      relation manager: user | usergroup#member | usergroup#manager
      relation direct_member: user | usergroup#member | usergroup#manager

      permission member = direct_member + manager
  }

  definition resource {
      relation manager: user | usergroup#member | usergroup#manager
      relation viewer: user | usergroup#member | usergroup#manager

      permission manage = manager
      permission view = viewer + manager
  }")

(def data-schema
  [[:definition :user]

   [:definition :usergroup
    [:relation :manager [:| :user :usergroup#member :usergroup#manager]]
    [:relation :direct-member [:| :user :usergroup#member :usergroup#manager]]

    [:permission :member [:+ :direct-member :manager]]]

   [:definition :resource
    [:relation :manager [:| :user :usergroup#member :usergroup#manager]]
    [:relation :viewer [:| :user :usergroup#member :usergroup#manager]]

    [:permission :manage :manager]
    [:permission :view [:+ :viewer :manager]]]])

(def rules (-> (core/parse-data-schema data-schema)
               (core/transform-schema)))

(def datoms (core/parse-tuples relationships))

(def db-args {:db-name "rebac"})

(def client (d/client {:server-type :dev-local
                       :storage-dir :mem
                       :system "dev"}))

(d/delete-database client db-args)
(d/create-database client db-args)

(def conn (d/connect client db-args))

(d/transact conn {:tx-data db-schema})

(d/transact conn {:tx-data datoms})

(def db (d/db conn))

(rcf/tests
 (core/parse-text-schema text-schema)
 := (core/parse-data-schema data-schema)

 (defn users-for-relation [relation]
   (let [{:keys [object rel]} (core/parse-object relation)
         {:keys [ns id]} object
         rule-symbol (core/object-rule-symbol rel)
         query (into
                '[:find (pull ?u [:id :ns])
                  :in $ %
                  :where]
                [['?o :ns ns]
                 ['?o :id id]
                 (list rule-symbol '?o '?u)])]
     (->> (d/q query db rules)
          (map (fn [[{:keys [id ns]}]]
                 (str (name ns) ":" (name id))))
          (set))))

 (users-for-relation "usergroup:productname#manager")
 := #{"user:an-eng-manager"}

 (users-for-relation "usergroup:productname#direct-member")
 := #{"user:an-engineer"}

 (users-for-relation "usergroup:productname#member")
 := #{"user:an-eng-manager" "user:an-engineer"}

 (users-for-relation "usergroup:applications#direct-member")
 := #{"user:an-eng-manager" "user:an-engineer"}

 (users-for-relation "usergroup:applications#member")
 := #{"user:an-eng-manager" "user:an-engineer"}

 (users-for-relation "resource:promserver#manage")
 := #{"user:an-eng-manager"}

 (users-for-relation "resource:promserver#view")
 := #{"user:an-eng-manager" "user:an-engineer"})

(rcf/tests

 (d/q '[:find (pull ?u [:id])
        :in $ %
        :where
        [?o :ns :usergroup]
        [?o :id :productname]
        (manager ?o ?u)]
      db
      rules)

 := [[{:id :an-eng-manager}]]

 (d/q '[:find (pull ?u [:id])
        :in $ %
        :where
        [?o :ns :usergroup]
        [?o :id :productname]
        (direct-member ?o ?u)]
      db
      rules)

 := [[{:id :an-engineer}]]

 (d/q '[:find (pull ?u [:id])
        :in $ %
        :where
        [?o :ns :usergroup]
        [?o :id :productname]
        (member ?o ?u)]
      db
      rules)

 := [[{:id :an-eng-manager}] [{:id :an-engineer}]]

 (d/q '[:find (pull ?u [:id])
        :in $ %
        :where
        [?o :ns :usergroup]
        [?o :id :applications]
        (direct-member ?o ?u)]
      db
      rules)

 := [[{:id :an-eng-manager}] [{:id :an-engineer}]]

 (d/q '[:find (pull ?u [:id])
        :in $ %
        :where
        [?o :ns :usergroup]
        [?o :id :applications]
        (member ?o ?u)]
      db
      rules)

 := [[{:id :an-eng-manager}] [{:id :an-engineer}]]

 (d/q '[:find (pull ?u [:id])
        :in $ %
        :where
        [?o :ns :resource]
        [?o :id :promserver]
        (manage ?o ?u)]
      db
      rules)

 := [[{:id :an-eng-manager}]]

 (d/q '[:find (pull ?u [:id])
        :in $ %
        :where
        [?o :ns :resource]
        [?o :id :promserver]
        (view ?o ?u)]
      db
      rules)

 := [[{:id :an-eng-manager}] [{:id :an-engineer}]])
