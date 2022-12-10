(ns rebac.xtdb
  (:require
   [hyperfiddle.rcf :as rcf]
   [rebac.core :as core]
   [rebac.datalog :as datalog]
   [xtdb.api :as xt]))

(defn relation-keyword [rel]
  (keyword "rel" (name rel)))

(defn wildcard-keyword [rel]
  (keyword "wildcard" (name rel)))

(defn tuples+entities->operations [{:keys [tuples entities]}]
  (let [id-map (zipmap entities (iterate dec -1))
        rels (reduce
              (fn [m {:keys [object object-rel subject wildcard]}]
                (if wildcard
                  (let [object-id (id-map object)
                        attr (wildcard-keyword object-rel)]
                    (update-in m [object-id attr]
                               (fnil conj #{})
                               wildcard))
                  (let [subject-id (id-map subject)
                        rel (relation-keyword object-rel)
                        object-id (id-map object)]
                    (update-in m [subject-id rel]
                               (fnil conj #{})
                               object-id))))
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

(defn transform-tuples [tuples]
  (let [entities (core/tuples->entities tuples)]
    (tuples+entities->operations {:tuples tuples
                                  :entities entities})))

(defn parse-tuples [s]
  (->> (core/read-tuples s)
       (transform-tuples)))

(rcf/tests
 (parse-tuples "document:seconddoc#reader@user:tom
                document:seconddoc#reader@user:alice")
 := '([:xtdb.api/put {:ns :document, :id :seconddoc, :xt/id -1}]
      [:xtdb.api/put {:ns :user, :id :tom, :rel/reader #{-1}, :xt/id -2}]
      [:xtdb.api/put {:ns :user, :id :alice, :rel/reader #{-1}, :xt/id -3}])

 (parse-tuples "document:firstdoc#reader@user:*")
 := '([:xtdb.api/put {:ns :document, :id :firstdoc, :wildcard/reader #{:user} :xt/id -1}])

 (parse-tuples "usergroup:applications#direct_member@usergroup:productname#member")
 := '([:xtdb.api/put {:ns :usergroup, :id :applications, :xt/id -1}]
      [:xtdb.api/put {:ns :usergroup,
                      :id :productname,
                      :rel/direct-member #{-1},
                      :xt/id -2}]))

(defn transform-relation-subject [{:keys [?o ?u object subject] :as relation}]
  (let [?s '?s]
    (cond
      (:wildcard subject)
      (list 'and
            [?o :ns (:ns object)]
            [?o (wildcard-keyword (:rel object)) (:ns subject)]
            [?u :ns (:ns subject)])

      (:rel subject)
      (list 'and
            [?o :ns (:ns object)]
            [?s (relation-keyword (:rel object)) ?o]
            [?s :ns (:ns subject)]
            (list (core/object-rule-symbol (:rel subject)) ?s ?u))

      :else
      (list 'and
            [?o :ns (:ns object)]
            [?u (relation-keyword (:rel object)) ?o]
            [?u :ns (:ns subject)]))))


(defn transform-relation [definition-id [kw relation-id value]]
  (assert (= kw :relation))
  (assert (or
           (and (map? value) (:ns value))
           (and (coll? value)
                (= (first value) :|))))
  (let [object {:ns definition-id
                :rel relation-id}
        subjects (if (vector? value) (rest value) [value])
        ?o '?o
        ?u '?u]
    [[(list (core/object-rule-symbol relation-id) ?o ?u)
      (concat (list 'or-join [?o ?u])
              (->> subjects
                   (map (fn [subject]
                          {:?o ?o
                           :?u ?u
                           :object object
                           :subject subject}))
                   (map transform-relation-subject)))]]))

(rcf/tests
 (apply transform-relation (core/parse-data-schema
                            [:group [:relation :direct-member :user]]))
 := '[[(direct-member ?o ?u)
       (or-join
        [?o ?u]
        (and
         [?o :ns :group]
         [?u :rel/direct-member ?o]
         [?u :ns :user]))]]

 (apply transform-relation (core/parse-data-schema
                            [:document [:relation :reader [:| :user :user:*]]]))
 := '[[(reader ?o ?u)
       (or-join
        [?o ?u]
        (and [?o :ns :document] [?u :rel/reader ?o] [?u :ns :user])
        (and [?o :ns :document] [?o :wildcard/reader :user] [?u :ns :user]))]]

 (apply transform-relation
        (core/parse-data-schema
         [:usergroup
          [:relation :manager [:| :usergroup#member]]]))
 := '[[(manager ?o ?u)
       (or-join
        [?o ?u]
        (and
         [?o :ns :usergroup]
         [?s :rel/manager ?o]
         [?s :ns :usergroup]
         (member ?s ?u)))]])

(defn transform-schema [schema]
  ;; TODO: refactor without with-redefs hack
  (with-redefs [core/transform-relation transform-relation]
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
  (let [
        node (xt/start-node {})
        rules (-> (core/parse-text-schema schema)
                  (transform-schema))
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
        operations (tuples+entities->operations {:tuples tuples
                                                 :entities entities})
        _ (xt/submit-tx node operations)
        _ (xt/sync node)
        db (xt/db node)
        allowed? (partial allowed-raw? db rules)]
    {:allowed? allowed?}))
