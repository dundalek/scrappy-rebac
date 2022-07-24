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
                              (map parse-object))
        ret (cond-> {:object (:object object)
                     :object-rel (:rel object)})]
    (if (= :* (-> subject :object :id))
      (assoc ret :wildcard (-> subject :object :ns))
      (cond-> (assoc ret :subject (:object subject))
        (:rel subject) (assoc :subject-rel (:rel subject))))))

(rcf/tests
 "specific subject"
 (parse-tuple "usergroup:productname#manager@user:an_eng_manager")
 := {:object {:ns :usergroup :id :productname}
     :object-rel :manager
     :subject {:ns :user :id :an-eng-manager}}

 "with relation"
 (parse-tuple "usergroup:applications#direct_member@usergroup:productname#member")
 := {:object {:ns :usergroup :id :applications}
     :object-rel :direct-member
     :subject {:ns :usergroup :id :productname}
     :subject-rel :member}

 "wildcard relation"
 (parse-tuple "document:firstdoc#reader@user:*")
 := {:object {:ns :document :id :firstdoc}
     :object-rel :reader
     :wildcard :user})

(defn parse-tuples [s]
  (let [tuples (->> (str/split-lines s)
                    (map (comp parse-tuple str/trim)))
        entities (->> tuples
                      (mapcat (juxt :object :subject))
                      (remove nil?)
                      (distinct))
        id-map (zipmap entities (iterate dec -1))
        entity-datoms (->> id-map
                           (map (fn [[entity id]]
                                  (assoc entity :db/id id))))
        relationship-datoms (->> tuples
                                 (map (fn [{:keys [wildcard] :as tuple}]
                                        (cond-> tuple
                                          :always (update :object id-map)
                                          (not wildcard) (update :subject id-map)))))]
    (concat entity-datoms relationship-datoms)))

(rcf/tests
 (parse-tuples "document:seconddoc#reader@user:tom
                 document:seconddoc#reader@user:alice")
 := '({:ns :document, :id :seconddoc, :db/id -1}
      {:ns :user, :id :tom, :db/id -2}
      {:ns :user, :id :alice, :db/id -3}
      {:object -1, :object-rel :reader, :subject -2}
      {:object -1, :object-rel :reader, :subject -3})

 (parse-tuples "document:firstdoc#reader@user:*")
 := '({:ns :document, :id :firstdoc, :db/id -1}
      {:object -1, :object-rel :reader, :wildcard :user}))

(defn object-rule-symbol [{:keys [ns rel]}]
  (symbol (name ns) (name rel)))

(rcf/tests
 (object-rule-symbol {:ns :usergroup :rel :member})
 := 'usergroup/member)

(defn transform-relation-subject [{:keys [?o ?u object subject]}]
  (let [?r '?r
        ?s '?s]
    (cond
      (:wildcard subject)
      (list 'and
            [?r :object ?o]
            [?o :ns (:ns object)]
            [?r :object-rel (:rel object)]
            [?r :wildcard (:ns subject)]
            [?u :ns (:ns subject)])

      (:rel subject)
      (list 'and
            [?r :object ?o]
            [?o :ns (:ns object)]
            [?r :object-rel (:rel object)]
            [?r :subject ?s]
            [?s :ns (:ns subject)]
            [?r :subject-rel (:rel subject)]
            (list (object-rule-symbol subject) ?s ?u))

      :else
      (list 'and
            [?r :object ?o]
            [?o :ns (:ns object)]
            [?r :object-rel (:rel object)]
            [?r :subject ?u]
            [?u :ns (:ns subject)]))))

(defn parse-relation-subject [subject]
  (assert (keyword? subject))
  (let [[_ ns wildcard rel] (re-matches #"^([^#:]+)+(:\*)?#?(.+)?$" (name subject))]
    (cond-> {:ns (keyword ns)}
      wildcard (assoc :wildcard true)
      rel (assoc :rel (keyword rel)))))

(rcf/tests
 (parse-relation-subject :user)
 := {:ns :user}

 (parse-relation-subject :usergroup#member)
 := {:ns :usergroup :rel :member}

 (parse-relation-subject :user:*)
 := {:ns :user :wildcard true})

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
                   (map #(transform-relation-subject
                          {:?o ?o
                           :?u ?u
                           :object object
                           :subject (parse-relation-subject %)}))))]]))

(rcf/tests
 (transform-relation :document [:relation :reader [:| :user :user:*]])
 := '[[(document/reader ?o ?u)
       (or-join [?o ?u]
                (and [?r :object ?o] [?o :ns :document] [?r :object-rel :reader]
                     [?r :subject ?u] [?u :ns :user])
                (and [?r :object ?o] [?o :ns :document] [?r :object-rel :reader]
                     [?r :wildcard :user] [?u :ns :user]))]])

(defn parse-permission-subject [subject]
  (let [parts (str/split (name subject) #"->")
        _ (assert (<= (count parts) 2))
        [rel arrow] parts]
    (cond-> {:rel (keyword rel)}
      arrow (assoc :arrow (keyword arrow)))))

(rcf/tests
 (parse-permission-subject :viewer)
 := {:rel :viewer}

 (parse-permission-subject :viewer->owned-account)
 := {:rel :viewer
     :arrow :owned-account})

(defn transform-permission-subject [{:keys [definition-id subject ?o ?u]}]
  (let [{:keys [rel arrow]} subject
        rule-symbol (object-rule-symbol {:ns definition-id
                                         :rel rel})
        ?s '?s
        ?r '?r]
    (if arrow
      (list 'and
            (list rule-symbol ?o ?s)
            [?r :object ?s]
            [?r :object-rel arrow]
            [?r :subject ?u])
      (list rule-symbol ?o ?u))))

(defn transform-permission [definition-id [kw permission-id value]]
  (assert (= kw :permission))
  (assert (or (keyword? value)
              (and (coll? value)
                   (#{:+ :& :-} (first value)))))
  (let [object {:ns definition-id
                :rel permission-id}
        ?o '?o
        ?u '?u
        rule-def (list (object-rule-symbol object) ?o ?u)
        clauses (->> (if (keyword? value) [value] (rest value))
                     (map (fn [value]
                            (transform-permission-subject
                             {:?o ?o
                              :?u ?u
                              :definition-id definition-id
                              :subject (parse-permission-subject value)}))))]
    (cond
      (or (keyword? value) (= (first value) :&))
      [(into [rule-def]
             clauses)]

      (= (first value) :-)
      (let [[head & tail] clauses]
        [(into [rule-def
                head]
               (map #(list 'not %))
               tail)])

      (= (first value) :+)
      [[rule-def
        (cons 'or-join
              (cons '[?o ?u] clauses))]])))

(rcf/tests
 (transform-permission :usergroup [:permission :member :direct-member])
 := '[[(usergroup/member ?o ?u) (usergroup/direct-member ?o ?u)]]

 (transform-permission :usergroup [:permission :member [:+ :direct-member :manager]])
 := '[[(usergroup/member ?o ?u)
       (or-join [?o ?u]
                (usergroup/direct-member ?o ?u)
                (usergroup/manager ?o ?u))]]

 (transform-permission :usergroup [:permission :member [:& :direct-member :manager]])
 := '[[(usergroup/member ?o ?u)
       (usergroup/direct-member ?o ?u)
       (usergroup/manager ?o ?u)]]

 (transform-permission :usergroup [:permission :member [:- :direct-member :banned]])
 := '[[(usergroup/member ?o ?u)
       (usergroup/direct-member ?o ?u)
       (not (usergroup/banned ?o ?u))]]

 (transform-permission :document [:permission :view [:+ :viewer :viewer->owned-account]])
 := '[[(document/view ?o ?u)
       (or-join [?o ?u]
                (document/viewer ?o ?u)
                (and (document/viewer ?o ?s)
                     [?r :object ?s]
                     [?r :object-rel :owned-account]
                     [?r :subject ?u]))]])

(defn transform-clause [definition-id [kind :as clause]]
  (case kind
    :relation (transform-relation definition-id clause)
    :permission (transform-permission definition-id clause)))

(defn transform-definition [[kw definition-id & clauses]]
  (assert (= kw :definition))
  (mapcat #(transform-clause definition-id %) clauses))

(defn transform-schema [schema]
  (mapcat transform-definition schema))
