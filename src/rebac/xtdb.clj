(ns rebac.xtdb
  (:require
   [rebac.core :as core]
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

(defn transform-relation-subject [{:keys [?o ?u object subject]}]
  (let [?r '?r
        ?s '?s]
    (cond
      (:wildcard subject)
      (throw (ex-info "Not implemented yet!" {}))
      #_(list 'and
              [?r :object ?o]
              [?o :ns (:ns object)]
              [?r :object-rel (:rel object)]
              [?r :wildcard (:ns subject)]
              [?u :ns (:ns subject)])

      (:rel subject)
      (throw (ex-info "Not implemented yet!" {}))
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

(defn allowed-query [object permission subject]
  (let [rule-symbol (core/object-rule-symbol permission)]
    {:find '[?s]
     :where [['?o :ns (:ns object)]
             ['?o :id (:id object)]
             ['?s :ns (:ns subject)]
             ['?s :id (:id subject)]
             (list rule-symbol '?o '?s)]}))

(defn query-relation-users [db rules relation]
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

(defn allowed? [db rules object permission subject]
  (let [object (-> (core/parse-object object) :object)
        subject (-> (core/parse-object subject) :object)
        permission (keyword permission)
        query (-> (allowed-query object permission subject)
                  (assoc :rules rules))]
    (some? (seq (xt/q db query)))))
