(ns rebac.configs-test
  (:require
   [clj-yaml.core :as yaml]
   [clojure.java.io :as io]
   [clojure.test :refer [deftest is testing]]
   [datomic.client.api :as d]
   [rebac.core :as core]
   [rebac.datomic :as rd]))

#_(defn fixture-files []
    (->> (file-seq (io/file "/home/me/dl/git/spicedb/internal/services/testconfigs"))
         (filter (fn [f] (re-find #"\.yaml" (.getName f))))))

(defn fixture-files []
  (->>
   [; "aliasing.yaml"
    ; "nil.yaml"
    ; "nilexclusion.yaml"
    ; "teamwitharrow.yaml"

    ; "mixednil.yaml"

    "3letterrbac.yaml"
    "authn.yaml"
    "bannedintersectwildcard.yaml"
    "basicrbac.yaml"
    "document.yaml"
    "intersectrecursivettu.yaml"
    "linuxfoundation.yaml"
    "lookupsametypes.yaml"
    "nestedrecursive.yaml"
    "public.yaml"
    "publicviaintersection.yaml"
    "publicviattu.yaml"
    "publicwithexclusion.yaml"
    "quay.yaml"
    "recursivearrowref.yaml"
    "sharewith.yaml"
    "simplerecursive.yaml"
    "simplewildcard.yaml"
    "token.yaml"
    "walkbackandforth.yaml"
    "wildcardnested.yaml"
    "wildcardwithintersection.yaml"
    "wildcardwithrightsideexclusion.yaml"]
   (map #(io/file (str "/home/me/dl/git/spicedb/internal/services/testconfigs/" %)))))

(deftest testconfigs
  (doseq [f (fixture-files)]
    (testing (.getName f)
      (try
        (let [config (yaml/parse-string (slurp f))
              conn (rd/make-connection)
              rules (-> (core/parse-text-schema (:schema config))
                        (core/transform-schema))
              tuples (->> (:relationships config)
                          (core/read-tuples))
              ;; Insert entitites from assertions without relationships
              ;; to compensate for a close-world system.
              true-assertion-tuples (->> config :assertions :assertTrue (map core/parse-tuple))
              false-assertion-tuples (->> config :assertions :assertFalse (map core/parse-tuple))
              entities (->> (concat
                             tuples
                             true-assertion-tuples
                             false-assertion-tuples)
                            (core/tuples->entities))
              datoms (core/tuples+entities->datoms {:tuples tuples
                                                    :entities entities})

              _ (d/transact conn {:tx-data rd/db-schema})
              _ (d/transact conn {:tx-data datoms})
              _ (d/transact conn {:tx-data [{:ns :user :id :notroot}]})

              db (d/db conn)

              allowed? (partial rd/allowed-raw? db rules)]
          (testing "assertTrue"
            (doseq [tuple (->> config :assertions :assertTrue)]
              (let [{:keys [object object-rel subject subject-rel]} (core/parse-tuple tuple)]
                ;; skipping relation checks, only checking concrete entities
                (when-not subject-rel
                 (testing tuple
                   (is (allowed? object object-rel subject)))))))

          (testing "assertFalse"
            (doseq [tuple (->> config :assertions :assertFalse)]
              (let [{:keys [object object-rel subject subject-rel]} (core/parse-tuple tuple)]
                (when-not subject-rel
                 (testing tuple
                   (is (not (allowed? object object-rel subject)))))))))
        (catch Exception e
          (is (nil? e) "did not throw"))))))
