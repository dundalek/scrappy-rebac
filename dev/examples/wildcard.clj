(ns examples.wildcard
  (:require
   [datomic.client.api :as d]
   [hyperfiddle.rcf :as rcf]
   [rebac.datomic :as rd]
   [rebac.core :as core]))

(def relationships
  "document:firstdoc#writer@user:tom
  document:firstdoc#reader@user:fred
  document:seconddoc#reader@user:tom
  document:seconddoc#reader@user:alice
  document:firstdoc#reader@user:*")

(def text-schema
  "definition user {}

   definition document {
     relation writer: user
     relation reader: user | user:*

     permission edit = writer
     permission view = reader + edit
   }")

(def data-schema
  [[:definition :user]

   [:definition :document
    [:relation :writer :user]
    [:relation :reader [:| :user :user:*]]

    [:permission :edit :writer]
    [:permission :view [:+ :reader :edit]]]])

(def conn (rd/make-connection))

(def rules (-> (core/parse-data-schema data-schema)
               (core/transform-schema)))
(def datoms (core/parse-tuples relationships))

(d/transact conn {:tx-data rd/db-schema})
(d/transact conn {:tx-data datoms})

(d/transact conn {:tx-data [{:ns :user, :id :somerandomuser}]})

(def db (d/db conn))

(defn users-for-relation [relation]
  (rd/query-relation-users db rules relation))

(def allowed? (partial rd/allowed? db rules))

(rcf/tests
 (core/parse-text-schema text-schema)
 := (core/parse-data-schema data-schema)

 (users-for-relation "document:firstdoc#view")
 := #{"user:tom" "user:fred" "user:alice" "user:somerandomuser"}

 (users-for-relation "document:seconddoc#view")
 := #{"user:tom" "user:alice"}

 (allowed? "document:firstdoc" "view" "user:tom")
 := true

 (allowed? "document:firstdoc" "view" "user:fred")
 := true

 (allowed? "document:seconddoc" "view" "user:tom")
 := true

 (allowed? "document:firstdoc" "view" "user:alice")
 := true

 (allowed? "document:firstdoc" "view" "user:somerandomuser")
 := true

 (allowed? "document:seconddoc" "view" "user:fred")
 := false

 (allowed? "document:seconddoc" "view" "user:somerandomuser")
 := false)
