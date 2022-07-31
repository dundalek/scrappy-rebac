(ns examples.recursive
  (:require
   [datomic.client.api :as d]
   [hyperfiddle.rcf :as rcf]
   [rebac.datomic :as rd]
   [rebac.core :as core]))

(def relationships
  "folder:top#reader@user:1
  folder:middle#parent@folder:top
  folder:bottom#parent@folder:middle")

(def text-schema
  "definition user {}

   definition folder {
     relation parent: folder
     relation reader: user

     permission read = reader + parent->read
   }")

(def data-schema
  [[:definition :user]
   [:definition :folder
    [:relation :parent :folder]
    [:relation :reader :user]

    [:permission :read [:+ :reader :parent->read]]]])

(def conn (rd/make-connection))

(def rules (-> (core/parse-data-schema data-schema)
               (core/transform-schema)))
(def datoms (core/parse-tuples relationships))

(d/transact conn {:tx-data rd/db-schema})
(d/transact conn {:tx-data datoms})

(d/transact conn {:tx-data [{:ns :user :id :notroot}]})

(def db (d/db conn))

(defn users-for-relation [relation]
  (rd/query-relation-users db rules relation))

(def allowed? (partial rd/allowed? db rules))

(rcf/tests
 (core/parse-text-schema text-schema)
 := (core/parse-data-schema data-schema)

 (allowed? "folder:top" "read" "user:1")
 := true

 (allowed? "folder:middle" "read" "user:1")
 := true

 (allowed? "folder:bottom" "read" "user:1")
 := true)

