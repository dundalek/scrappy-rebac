(ns rebac.datomic
  (:require
   [datomic.client.api :as d]
   [rebac.core :as core]
   [rebac.datalog :as datalog]))

(def db-schema
  [{:db/ident :object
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
    :db/cardinality :db.cardinality/one}

   ;; To represent when relationsip has wildcard matching
   {:db/ident :wildcard
    :db/valueType :db.type/keyword
    :db/cardinality :db.cardinality/one}])

(defn make-connection []
  (let [db-args {:db-name "rebac"}
        client (d/client {:server-type :dev-local
                          :storage-dir :mem
                          :system "dev"})
        _ (d/delete-database client db-args)
        _ (d/create-database client db-args)

        conn (d/connect client db-args)]
    conn))

(defn query-relation-users [db rules relation]
  (let [query (into
               [:find (datalog/query-relation-users-find)
                :in '$ '%
                :where]
               (datalog/query-relation-users-where relation))]
    (->> (d/q query db rules)
         (map (fn [[object]]
                (core/object->str object)))
         (set))))

(defn allowed-query [where]
  (into
   '[:find ?s
     :in $ %
     :where]
   where))

(defn allowed-raw? [db rules object permission subject]
  (let [query (allowed-query (datalog/allowed-where-parsed object permission subject))]
    (some? (seq (d/q query db rules)))))

(defn allowed? [db rules object permission subject]
  (let [query (allowed-query (datalog/allowed-where object permission subject))]
    (some? (seq (d/q query db rules)))))

(defn make-connection-with-test-config [{:keys [schema relationships assertions] :as _config}]
  (let [conn (make-connection)
        rules (-> (core/parse-text-schema schema)
                  (core/transform-schema))
        tuples (core/read-tuples relationships)
        ;; Insert entitites from assertions without relationships
        ;; to compensate for a close-world system.
        true-assertion-tuples (->> assertions :assertTrue (map core/parse-tuple))
        false-assertion-tuples (->> assertions :assertFalse (map core/parse-tuple))
        entities (->> (concat
                       tuples
                       true-assertion-tuples
                       false-assertion-tuples)
                      (core/tuples->entities))
        datoms (core/tuples+entities->datoms {:tuples tuples
                                              :entities entities})

        _ (d/transact conn {:tx-data db-schema})
        _ (d/transact conn {:tx-data datoms})
        db (d/db conn)
        allowed? (partial allowed-raw? db rules)]
    {:allowed? allowed?}))

