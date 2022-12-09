(ns rebac.xtdb
  (:require
   [rebac.core :as core]
   [rebac.datalog :as datalog]
   [xtdb.api :as xt]))

(defn relation-keyword [rel]
  (keyword "rel" (name rel)))

(defn transform-tuples [tuples]
  (let [entities (core/tuples->entities tuples)
        id-map (zipmap entities (iterate dec -1))
        rels (reduce
              (fn [m {:keys [object object-rel subject]}]
                (let [rel (relation-keyword object-rel)
                      object-id (id-map object)
                      subject-id (id-map subject)]
                  (update-in m [subject-id rel]
                             (fnil conj #{})
                             object-id)))
              {}
              tuples)
        documents (for [entity entities]
                    (let [id (id-map entity)]
                      (-> entity
                          (merge (get rels id))
                          (assoc :xt/id id))))
        operations (map (fn [x]
                          [::xt/put x])
                        documents)]
    operations))

(defn parse-tuples [s]
  (->> (core/read-tuples s)
       (transform-tuples)))

(defn transform-relation-subject [{:keys [?o ?u object subject] :as relation}]
  (let [?r '?r
        ?s '?s]
    (cond
      (:wildcard subject)
      (throw (ex-info (str "Not implemented yet!" {:relation relation}) {}))
      #_(list 'and
              [?r :object ?o]
              [?o :ns (:ns object)]
              [?r :object-rel (:rel object)]
              [?r :wildcard (:ns subject)]
              [?u :ns (:ns subject)])

      (:rel subject)
      (throw (ex-info (str "Not implemented yet!" {:relation relation}) {}))
      #_(list 'and
              [?r :object ?o]
              [?o :ns (:ns object)]
              [?r :object-rel (:rel object)]
              [?r :subject ?s]
              [?s :ns (:ns subject)]
              [?r :subject-rel (:rel subject)]
              (list (core/object-rule-symbol (:rel subject)) ?s ?u))

      :else
      (list 'and
            [?o :ns (:ns object)]
            [?u (relation-keyword (:rel object)) ?o]
            [?u :ns (:ns subject)]))))

(defn transform-schema [schema]
  ;; TODO: refactor without with-redefs hack
  (with-redefs [core/transform-relation-subject transform-relation-subject]
    (core/transform-schema schema)))

(defn query-relation-users [db rules relation]
  (let [query {:find [(datalog/query-relation-users-find)]
               :where (datalog/query-relation-users-where relation)
               :rules rules}]
    (->> (xt/q db query)
         (map (fn [[object]]
                (core/object->str object)))
         (set))))

(defn allowed-raw? [db rules object permission subject]
  (let [query {:find '[?s]
               :where (datalog/allowed-where-parsed object permission subject)
               :rules rules}]
    (some? (seq (xt/q db query)))))

(defn allowed? [db rules object permission subject]
  (let [query {:find '[?s]
               :where (datalog/allowed-where object permission subject)
               :rules rules}]
    (some? (seq (xt/q db query)))))

(defn make-connection-with-test-config [{:keys [schema relationships assertions] :as _config}]
  (let [node (xt/start-node {})
        rules (-> (core/parse-text-schema schema)
                  (transform-schema))
        operations (parse-tuples relationships)
        _ (xt/submit-tx node operations)
        _ (xt/sync node)
        db (xt/db node)
        allowed? (partial allowed-raw? db rules)]
    {:allowed? allowed?}))
