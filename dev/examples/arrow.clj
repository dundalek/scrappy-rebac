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

(def schema
  [[:definition :user
    [:relation :owned-account [:| :ldap-user :github-user]]]

   [:definition :ldap-user]

   [:definition :github-user]

   [:definition :document
    [:relation :viewer :user]
    [:permission :view [:+ :viewer :viewer->owned-account]]]])

(def conn (rd/make-connection))

(def rules (core/transform-schema schema))
(def datoms (core/parse-tuples relationships))

(d/transact conn {:tx-data rd/db-schema})
(d/transact conn {:tx-data datoms})

(d/transact conn {:tx-data [{:ns :user :id :notroot}]})

(def db (d/db conn))

(defn users-for-relation [relation]
  (rd/query-relation-users db rules relation))

(def allowed? (partial rd/allowed? db rules))

(core/transform-schema schema)

(rcf/tests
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

