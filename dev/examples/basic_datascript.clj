(ns examples.basic-datascript
  (:require [datascript.core :as d]
            [hyperfiddle.rcf :as rcf]))

(def schema {:document/reader {:db/valueType :db.type/ref
                               :db/cardinality :db.cardinality/many}
             :document/writer {:db/valueType :db.type/ref
                               :db/cardinality :db.cardinality/many}})

(def rules '[[(document/edit? ?d ?u)
              [?d :document/writer ?u]]
             [(document/view? ?d ?u)
              (or [?d :document/reader ?u]
                  (document/edit? ?d ?u))]])

(def conn (d/create-conn schema))

(def datoms [{:db/id -1 :auth/ns :user :auth/id :tom}
             {:db/id -2 :auth/ns :user :auth/id :fred}
             {:db/id -3 :auth/ns :document :auth/id :firstdoc
              :document/writer [-1]
              :document/reader [-2]}
             {:db/id -4 :auth/ns :document :auth/id :seconddoc
              :document/reader [-1]}])

(d/transact! conn datoms)

(comment

  (d/q '[:find [(pull ?u [:auth/id]) ...]
         :where [?d :document/reader ?u]]
       @conn)

  (d/q '[:find [(pull ?u [:auth/id]) ...]
         :in $ ?document-id
         :where [?d :document/reader ?u]
         [?d :auth/id ?document-id]]
       @conn
       :firstdoc)

  (d/q '[:find [(pull ?u [:auth/id]) ...]
         :in $ % ?document-id
         :where (document/edit? ?d ?u)
         [?d :auth/id ?document-id]]
       @conn
       rules
       :firstdoc)

  (d/q '[:find [(pull ?u [:auth/id]) ...]
         :in $ % ?document-id
         :where (document/view? ?d ?u)
         [?d :auth/id ?document-id]]
       @conn
       rules
       :firstdoc))

(rcf/tests

 (d/q '[:find [(pull ?u [:auth/id]) ...]
        :in $ % ?document-id
        :where (document/view? ?d ?u)
        [?d :auth/id ?document-id]]
      @conn
      rules
      :firstdoc)
 := [{:auth/id :fred} {:auth/id :tom}]

 (d/q '[:find [(pull ?u [:auth/id]) ...]
        :in $ % ?document-id
        :where (document/view? ?d ?u)
        [?d :auth/id ?document-id]]
      @conn
      rules
      :seconddoc)
 := [{:auth/id :tom}])
