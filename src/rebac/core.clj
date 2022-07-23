(ns rebac.core
  (:require [hyperfiddle.rcf :as rcf]
            [clojure.string :as str]))

(defn parse-object [s]
  (let [[object-ns object-id object-rel]
        (->> (re-matches #"^([^:]+):([^#]+)(?:#([^@]+))?$" s)
             (rest)
             (map #(some-> % (str/replace #"_" "-") keyword)))]
    (cond-> {:object {:ns object-ns
                      :id object-id}}
      object-rel (assoc :rel object-rel))))

(rcf/tests

 (parse-object "usergroup:productname#manager")
 := {:object {:ns :usergroup :id :productname} :rel :manager}

 (parse-object "user:an_eng_manager")
 := {:object {:ns :user :id :an-eng-manager}})

(defn parse-tuple [tuple]
  (let [[object subject] (->> (str/split tuple #"@" 2)
                              (map parse-object))]
    (cond-> {:object (:object object)
             :object-rel (:rel object)
             :subject (:object subject)}
      (:rel subject) (assoc :subject-rel (:rel subject)))))

(rcf/tests

 (parse-tuple "usergroup:productname#manager@user:an_eng_manager")
 := {:object {:ns :usergroup, :id :productname},
     :object-rel :manager,
     :subject {:ns :user, :id :an-eng-manager}}

 (parse-tuple "usergroup:applications#direct_member@usergroup:productname#member")
 := {:object {:ns :usergroup, :id :applications},
     :object-rel :direct-member,
     :subject {:ns :usergroup, :id :productname},
     :subject-rel :member})

(defn parse-tuples [s]
  (let [tuples (->> (str/split-lines s)
                    (map (comp parse-tuple str/trim)))
        entities (->> tuples
                      (mapcat (juxt :object :subject))
                      (distinct))
        id-map (zipmap entities (iterate dec -1))]
    (concat
     (->> id-map
          (map (fn [[entity id]]
                 (assoc entity :db/id id))))
     (->> tuples
          (map (fn [tuple]
                 (-> tuple
                     (update :object id-map)
                     (update :subject id-map))))))))

(defn object-rule-symbol [{:keys [ns rel]}]
  (symbol (name ns) (name rel)))

(rcf/tests
 (object-rule-symbol {:ns :usergroup :rel :member})
 := 'usergroup/member)

(defn transform-relation-subject [{:keys [?o ?u object subject]}]
  (let [?r '?r
        ?s '?s]
    (if (:rel subject)
      (list 'and
            [?r :object ?o]
            [?o :ns (:ns object)]
            [?r :object-rel (:rel object)]
            [?r :subject ?s]
            [?s :ns (:ns subject)]
            [?r :subject-rel (:rel subject)]
            (list (object-rule-symbol subject) ?s ?u))
      (list 'and
            [?r :object ?o]
            [?o :ns (:ns object)]
            [?r :object-rel (:rel object)]
            [?r :subject ?u]
            [?u :ns (:ns subject)]))))

(defn parse-relation-subject [subject]
  (assert (keyword? subject))
  (let [[_ ns rel] (re-matches #"^([^#]+)+#?(.+)?$" (name subject))]
    (cond-> {:ns (keyword ns)}
      rel (assoc :rel (keyword rel)))))

(rcf/tests
 (parse-relation-subject :user)
 := {:ns :user}

 (parse-relation-subject :usergroup#member)
 := {:ns :usergroup :rel :member})

(defn transform-relation [definition-id [kw relation-id value]]
  (assert (= kw :relation))
  (assert (or (keyword? value)
              (and (coll? value)
                   (= (first value) :|))))
  (let [object {:ns definition-id
                :rel relation-id}
        subjects (if (keyword? value) [value] (rest value))
        ?o '?o
        ?u '?u]
    [[(list (object-rule-symbol object) ?o ?u)
      (concat (list 'or-join [?o ?u])
              (->> subjects
                   (map #(transform-relation-subject {:?o ?o
                                                      :?u ?u
                                                      :object object
                                                      :subject (parse-relation-subject %)}))))]]))

(defn transform-permission [definition-id [kw permission-id value]]
  (assert (= kw :permission))
  (assert (or (keyword? value)
              (and (coll? value)
                   ;; TODO :->
                   (#{:+ :& :-} (first value)))))
  (let [object {:ns definition-id
                :rel permission-id}
        ?o '?o
        ?u '?u
        rule-def (list (object-rule-symbol object) ?o ?u)]
    (cond
      (keyword? value)
      [[rule-def
        (list (object-rule-symbol {:ns definition-id
                                   :rel value})
              ?o ?u)]]

      (= (first value) :-)
      (let [[head & tail]
            (->> (rest value)
                 (map (fn [value]
                        (list (object-rule-symbol {:ns definition-id
                                                   :rel value})
                              ?o ?u))))]
        [(->> tail
              (map #(list 'not %))
              (into [rule-def
                     head]))])

      :else
      [[rule-def
        (let [operator (case (first value)
                         :+ 'or
                         :& 'and)]
          (->> (rest value)
               (map (fn [value]
                      (list (object-rule-symbol {:ns definition-id
                                                 :rel value})
                            ?o ?u)))
               (cons operator)))]])))

(rcf/tests
 (transform-permission :usergroup [:permission :member :direct-member])
 := '[[(usergroup/member ?o ?u) (usergroup/direct-member ?o ?u)]]

 (transform-permission :usergroup [:permission :member [:+ :direct-member :manager]])
 := '[[(usergroup/member ?o ?u)
       (or (usergroup/direct-member ?o ?u) (usergroup/manager ?o ?u))]]

 (transform-permission :usergroup [:permission :member [:& :direct-member :manager]])
 := '[[(usergroup/member ?o ?u)
       (and (usergroup/direct-member ?o ?u) (usergroup/manager ?o ?u))]]

 (transform-permission :usergroup [:permission :member [:- :direct-member :banned]])
 := '[[(usergroup/member ?o ?u)
       (usergroup/direct-member ?o ?u)
       (not (usergroup/banned ?o ?u))]])

(defn transform-clause [definition-id [kind :as clause]]
  (case kind
    :relation (transform-relation definition-id clause)
    :permission (transform-permission definition-id clause)))

(defn transform-definition [[kw definition-id & clauses]]
  (assert (= kw :definition))
  (mapcat #(transform-clause definition-id %) clauses))

(defn transform-schema [schema]
  (mapcat transform-definition schema))
