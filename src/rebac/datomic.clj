(ns rebac.datomic
  (:require
   [datomic.client.api :as d]
   [rebac.core :as core]))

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

(defn make-test-connection [{:keys [schema relationships]}]
  (let [rules (-> (core/parse-data-schema schema)
                  (core/transform-schema))
        datoms (core/parse-tuples relationships)
        conn (make-connection)]
    (d/transact conn {:tx-data db-schema})
    (d/transact conn {:tx-data datoms})
    {:conn conn
     :rules rules}))

(defn query-relation-users [db rules relation]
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

(defn allowed-query [object permission subject]
  (let [rule-symbol (core/object-rule-symbol permission)]
    (into
     '[:find ?s
       :in $ %
       :where]
     [['?o :ns (:ns object)]
      ['?o :id (:id object)]
      ['?s :ns (:ns subject)]
      ['?s :id (:id subject)]
      (list rule-symbol '?o '?s)])))

(defn allowed-raw? [db rules object permission subject]
  (let [query (allowed-query object permission subject)]
    (some? (seq (d/q query db rules)))))

(defn allowed? [db rules object permission subject]
  (let [object (-> (core/parse-object object) :object)
        subject (-> (core/parse-object subject) :object)
        permission (keyword permission)]
    (allowed-raw? db rules object permission subject)))
