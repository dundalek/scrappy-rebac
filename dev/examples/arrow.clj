(ns examples.arrow
  (:require
   [datomic.client.api :as d]
   [hyperfiddle.rcf :as rcf]
   [rebac.datomic :as rd]
   [rebac.core :as core]))

(def relationships
  "document:readme#viewer@user:root
  user:root#owned-account@github-user:jzelinskie
  user:root#owned-account@ldap-user:jimmy")

(def text-schema
  "definition user {
     relation owned_account: ldap_user | github_user
   }
   definition ldap_user {}
   definition github_user {}
   definition document {
     relation viewer: user
     permission view = viewer + viewer->owned_account
   }")

(def data-schema
  [[:definition :user
    [:relation :owned-account [:| :ldap-user :github-user]]]

   [:definition :ldap-user]

   [:definition :github-user]

   [:definition :document
    [:relation :viewer :user]
    [:permission :view [:+ :viewer :viewer->owned-account]]]])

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

 (users-for-relation "document:readme#viewer")
 := #{"user:root"}

 (users-for-relation "document:readme#view")
 := #{"ldap-user:jimmy" "user:root" "github-user:jzelinskie"}

 (allowed? "document:readme" "view" "user:root")
 := true

 (allowed? "document:readme" "view" "github-user:jzelinskie")
 := true

 (allowed? "document:readme" "view" "ldap-user:jimmy")
 := true

 (allowed? "document:readme" "view" "user:notroot")
 := false)

