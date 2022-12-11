(ns rebac.core
  (:require
   [clojure.string :as str]
   [hyperfiddle.rcf :as rcf]
   [instaparse.core :as insta]
   [rebac.parser :as parser]))

(declare parse-data-schema)

(defn keywordize [s]
  (some-> s (str/replace #"_" "-") keyword))

(defn parse-object [s]
  (let [[object-ns object-id object-rel]
        (->> (re-matches #"^([^:]+):([^#]+)(?:#([^@]+))?$" s)
             (rest)
             (map keywordize))]
    (cond-> {:object {:ns object-ns
                      :id object-id}}
      object-rel (assoc :rel object-rel))))

(rcf/tests
 (parse-object "usergroup:productname#manager")
 := {:object {:ns :usergroup :id :productname} :rel :manager}

 (parse-object "user:an_eng_manager")
 := {:object {:ns :user :id :an-eng-manager}})

(defn object->str [{:keys [id ns]}]
  (str (name ns) ":" (name id)))

(rcf/tests
 (object->str {:ns :user :id :tom})
 := "user:tom")

(defn parse-tuple [tuple]
  (let [[object subject] (->> (str/split tuple #"@" 2)
                              (map parse-object))
        ret (cond-> {:object (:object object)
                     :object-rel (:rel object)})]
    (if (= :* (-> subject :object :id))
      (assoc ret :wildcard (-> subject :object :ns))
      (cond-> (assoc ret :subject (:object subject))
        (and (:rel subject) (not= :... (:rel subject)))
        (assoc :subject-rel (:rel subject))))))

(rcf/tests
 "specific subject"
 (parse-tuple "usergroup:productname#manager@user:an_eng_manager")
 := {:object {:ns :usergroup :id :productname}
     :object-rel :manager
     :subject {:ns :user :id :an-eng-manager}}

 "three dots means no relation"
 (parse-tuple "usergroup:productname#manager@user:an_eng_manager#...")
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

(defn tuples->entities [tuples]
  (->> tuples
       (mapcat (juxt :object :subject))
       (remove nil?)
       (distinct)))

(defn tuples+entities->datoms [{:keys [tuples entities]}]
  (let [id-map (zipmap entities (iterate dec -1))
        entity-datoms (->> id-map
                           (map (fn [[entity id]]
                                  (assoc entity :db/id id))))
        relationship-datoms (->> tuples
                                 (map (fn [{:keys [wildcard] :as tuple}]
                                        (cond-> tuple
                                          :always (update :object id-map)
                                          (not wildcard) (update :subject id-map)))))]
    (concat entity-datoms relationship-datoms)))

(defn transform-tuples [tuples]
  (let [entities (tuples->entities tuples)]
    (tuples+entities->datoms {:tuples tuples
                              :entities entities})))

(defn read-tuples [s]
  (->> (str/split-lines s)
       (remove str/blank?)
       (map (comp parse-tuple str/trim))))

(defn parse-tuples [s]
  (->> (read-tuples s)
       (transform-tuples)))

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
      {:object -1, :object-rel :reader, :wildcard :user})

 (parse-tuples "usergroup:applications#direct_member@usergroup:productname#member")
 := '({:ns :usergroup, :id :applications, :db/id -1}
      {:ns :usergroup, :id :productname, :db/id -2}
      {:object -1,
       :object-rel :direct-member,
       :subject -2,
       :subject-rel :member}))

(defn object-rule-symbol [rel]
  (symbol (name rel)))

(rcf/tests
 (object-rule-symbol :member)
 := 'member)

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
            (list (object-rule-symbol (:rel subject)) ?s ?u))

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
  (assert (or
           (and (map? value) (:ns value))
           (and (coll? value)
                (= (first value) :|))))
  (let [object {:ns definition-id
                :rel relation-id}
        subjects (if (vector? value) (rest value) [value])
        ?o '?o
        ?u '?u]
    [[(list (object-rule-symbol relation-id) ?o ?u)
      (concat (list 'or-join [?o ?u])
              (->> subjects
                   (map (fn [subject]
                          {:?o ?o
                           :?u ?u
                           :object object
                           :subject subject}))
                   (map transform-relation-subject)))]]))

(rcf/tests
 (apply transform-relation (parse-data-schema
                            [:document [:relation :reader [:| :user :user:*]]]))
 := '[[(reader ?o ?u)
       (or-join [?o ?u]
                (and [?r :object ?o] [?o :ns :document] [?r :object-rel :reader]
                     [?r :subject ?u] [?u :ns :user])
                (and [?r :object ?o] [?o :ns :document] [?r :object-rel :reader]
                     [?r :wildcard :user] [?u :ns :user]))]]

 (apply transform-relation
        (parse-data-schema
         [:usergroup
          [:relation :manager [:| :usergroup#member]]]))
 := '[[(manager ?o ?u)
       (or-join
        [?o ?u]
        (and
         [?r :object ?o]
         [?o :ns :usergroup]
         [?r :object-rel :manager]
         [?r :subject ?s]
         [?s :ns :usergroup]
         [?r :subject-rel :member]
         (member ?s ?u)))]])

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

(defn empty-clause [?o ?u]
  ;; Hack: Datomic does not accept empty rule,
  ;; so we use a clause that should not match anything. Is there a better way?
  [?o false ?u])

(defn transform-permission-subject [{:keys [subject ?o ?u]}]
  (let [{:keys [rel arrow]} subject
        rule-symbol (object-rule-symbol rel)
        ?s '?s]
    (if arrow
      (list 'and
            (list rule-symbol ?o ?s)
            (list (object-rule-symbol arrow)
                  ?s ?u))
      (list rule-symbol ?o ?u))))

(defn transform-permission-clause [{:keys [value ?o ?u]}]
  (let [[op & raw-clauses] (if (and (vector? value)
                                    (not= value [:nil-expression]))
                             value
                             [:& value])
        clauses (->> raw-clauses
                     (remove #{[:nil-expression]})
                     (map (fn [value]
                            (if (vector? value)
                              (transform-permission-clause
                               {:?o ?o
                                :?u ?u
                                :value value})
                              (transform-permission-subject
                               {:?o ?o
                                :?u ?u
                                :subject value})))))]
    (cond
      (= op :&)
      (cond
        (some #{[:nil-expression]} raw-clauses)
        (empty-clause ?o ?u)

        (< 1 (count clauses))
        (cons 'and clauses)

        :else
        (first clauses))

      (= op :-)
      (if (= (first raw-clauses) [:nil-expression])
        (empty-clause ?o ?u)
        (let [[head & tail] clauses]
          (cons 'and
                (cons head
                      (map #(list 'not %) tail)))))

      (= op :+)
      (cons 'or-join
            (cons '[?o ?u] clauses)))))

(defn transform-permission [[kw permission-id value]]
  (assert (= kw :permission))
  (assert (or
           (and (map? value) (:rel value))
           (and (coll? value)
                (#{:+ :& :-} (first value)))
           (= value [:nil-expression]))
          (str "Unexpected: " (str value)))
  (let [?o '?o
        ?u '?u
        rule-def (list (object-rule-symbol permission-id) ?o ?u)
        clause (transform-permission-clause {:?o ?o
                                             :?u ?u
                                             :value value})
        top-level-and-clause? (and (seq? clause)
                                   (= (first clause) 'and))]
    (if top-level-and-clause?
      ;; Unpack top level and clause because datomic does not seem to like nested
      ;; `or-join` under top level `and` but seems to be fine when unpacked as joined clauses.
      [(into [rule-def] (rest clause))]
      [[rule-def
        clause]])))

(rcf/tests
 (transform-permission (parse-data-schema [:permission :member :direct-member]))
 := '[[(member ?o ?u) (direct-member ?o ?u)]]

 (transform-permission (parse-data-schema [:permission :member [:+ :direct-member :manager]]))
 := '[[(member ?o ?u)
       (or-join [?o ?u]
                (direct-member ?o ?u)
                (manager ?o ?u))]]

 (transform-permission (parse-data-schema [:permission :member [:& :direct-member :manager]]))
 := '[[(member ?o ?u)
       (direct-member ?o ?u)
       (manager ?o ?u)]]

 (transform-permission (parse-data-schema [:permission :member [:- :direct-member :banned]]))
 := '[[(member ?o ?u)
       (direct-member ?o ?u)
       (not (banned ?o ?u))]]

 (transform-permission (parse-data-schema [:permission :view [:+ :viewer :viewer->owned-account]]))
 := '[[(view ?o ?u)
       (or-join [?o ?u]
                (viewer ?o ?u)
                (and (viewer ?o ?s)
                     (owned-account ?s ?u)))]]

 (transform-permission (parse-data-schema [:permission :visit [:+ :vip [:- :member :banned]]]))
 := '[[(visit ?o ?u)
       (or-join [?o ?u]
                (vip ?o ?u)
                (and
                 (member ?o ?u)
                 (not (banned ?o ?u))))]]

 (transform-permission (parse-data-schema [:permission :party [:- [:+ :vip :member] :banned]]))
 := '[[(party ?o ?u)
       (or-join [?o ?u]
                (vip ?o ?u)
                (member ?o ?u))
       (not (banned ?o ?u))]]

 (transform-permission [:permission :view [:+ {:rel :viewer} [:nil-expression]]])
 := '[[(view ?o ?u) (or-join [?o ?u] (viewer ?o ?u))]]
 ; (transform-permission (parse-data-schema [:permission :view [:+ :viewer]]))

 (transform-permission [:permission :view [:- {:rel :viewer} [:nil-expression]]])
 := '[[(view ?o ?u) (viewer ?o ?u)]]
 ; (transform-permission (parse-data-schema [:permission :view [:+ :viewer]]))

 (transform-permission [:permission :empty [:nil-expression]])
 := '[[(empty ?o ?u) [?o false ?u]]]

 (transform-permission [:permission :empty [:- [:nil-expression] {:rel :viewer}]])
 := '[[(empty ?o ?u) [?o false ?u]]]

 (transform-permission [:permission :empty [:& [:nil-expression] {:rel :viewer}]])
 := '[[(empty ?o ?u) [?o false ?u]]]

 (transform-permission [:permission :empty [:& {:rel :viewer} [:nil-expression]]])
 := '[[(empty ?o ?u) [?o false ?u]]])


(defn transform-clause [definition-id [kind :as clause]]
  (case kind
    :relation (transform-relation definition-id clause)
    :permission (transform-permission clause)))

(defn transform-definition [[kw definition-id & clauses]]
  (assert (= kw :definition))
  (mapcat #(transform-clause definition-id %) clauses))

(defn make-permission-transformer [kw]
  (fn [& args]
    (into [kw]
          (map (fn [x]
                 (if (keyword? x)
                   (parse-permission-subject x)
                   x)))
          args)))

(defn make-relation-transformer [kw]
  (fn [& args]
    (into [kw]
          (map (fn [x]
                 (if (keyword? x)
                   (parse-relation-subject x)
                   x)))
          args)))

(defn parse-data-schema [schema]
  (->> schema
       (insta/transform
        {:+ (make-permission-transformer :+)
         :- (make-permission-transformer :-)
         :& (make-permission-transformer :&)
         :| (make-relation-transformer :|)
         :permission (fn [name & args]
                       (into [:permission name]
                             (map (fn [x]
                                    (if (keyword? x)
                                      (parse-permission-subject x)
                                      x)))
                             args))
         :relation (fn [name & args]
                     (into [:relation name]
                           (map (fn [x]
                                  (if (keyword? x)
                                    (parse-relation-subject x)
                                    x)))
                           args))})))

(defn parse-text-schema [schema]
  (->>
   (insta/parse parser/zed schema)
   (insta/transform
    {:type-wildcard (fn [] [:type-wildcard true])
     :specific-type-reference
     (fn [& args]
       (let [{:keys [type-name relation-name type-wildcard]} (into {} args)]
         (cond-> {:ns (keywordize type-name)}
           relation-name (assoc :rel (keywordize relation-name))
           type-wildcard (assoc :wildcard type-wildcard))))
     :identifier (fn [ident]
                   {:rel (keywordize ident)})
     :relation (fn [name & args]
                 [:relation (keywordize name)
                  (if (< 1 (count args))
                    (into [:|] args)
                    (first args))])
     :permission (fn [name expr]
                   [:permission (keywordize name) expr])
     :union-expression (fn [& args]
                         (into [:+] args))
     :exclusion-expression (fn [& args]
                             (into [:-] args))
     :intersect-expression (fn [& args]
                             (into [:&] args))
     :definition (fn [name & args]
                   (into [:definition (keywordize name)] args))
      ;; TODO add proper support to nested arrow expression
     :arrow-expression (fn [left right]
                         (assoc left
                                :arrow (:rel right)))})
   (rest)
   (into [])))

(defn transform-schema [schema]
  (into []
        (mapcat transform-definition)
        schema))
