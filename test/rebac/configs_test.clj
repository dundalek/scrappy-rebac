(ns rebac.configs-test
  (:require
   [clj-yaml.core :as yaml]
   [clojure.java.io :as io]
   [clojure.test :refer [deftest is testing]]
   [rebac.core :as core]
   [rebac.datalog :as datalog]
   [rebac.datomic :as rd]
   [rebac.xtdb :as rxt]
   [xtdb.api :as xt]))

#_(defn fixture-files []
    (->> (file-seq (io/file "vendor/spicedb/internal/services/testconfigs"))
         (filter (fn [f] (re-find #"\.yaml" (.getName f))))))

#_(->> (file-seq (io/file "vendor/spicedb/internal/services/integrationtesting/testconfigs"))
       (filter (fn [f] (re-find #"\.yaml" (.getName f))))
       (map #(.getName %))
       (sort)
       (into []))

#_(->> (file-seq (io/file "vendor/spicedb/internal/services/integrationtesting/benchconfigs"))
       (filter (fn [f] (re-find #"\.yaml" (.getName f))))
       (map #(.getName %))
       (sort)
       (into []))

(defn datomic-fixture-files []
  (concat
   (->>
    ["checkwidegroups.yaml"
     "lookupintersection.yaml"
     "widegroups.yaml"]
    (map #(io/file (str "vendor/spicedb/internal/services/integrationtesting/benchconfigs/" %))))
   (->>
    ["3letterrbac.yaml"
     "aliasing.yaml"
     "authn.yaml"
     "bannedintersectwildcard.yaml"
     "basicrbac.yaml"
     "directgroups.yaml"
     "document.yaml"
     "groupsintersection.yaml"
     "indirectgroups.yaml"
     "indirectnestedgroups.yaml"
     "intersectrecursivettu.yaml"
     ; "linuxfoundation.yaml"
     "lookupsametypes.yaml"
     "mixednil.yaml"
     "nestedrecursive.yaml"
     "nestedwilcardexclusions.yaml"
     "nil.yaml"
     "nilexclusion.yaml"
     "public.yaml"
     "publicviaintersection.yaml"
     "publicviattu.yaml"
     "publicwithexclusion.yaml"
     ; "quay.yaml"
     "recursivearrowref.yaml"
     "sharewith.yaml"
     "simplerecursive.yaml"
     "simplewildcard.yaml"
     ; "teamwitharrow.yaml"
     "token.yaml"
     "walkbackandforth.yaml"
     "wildcardnested.yaml"
     "wildcardwithintersection.yaml"
     "wildcardwithnestedexclusions.yaml"
     "wildcardwithrightsideexclusion.yaml"]

    #_["aliasing.yaml"
       "nil.yaml"
       "nilexclusion.yaml"
       ; "teamwitharrow.yaml"
       "mixednil.yaml"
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
    (map #(io/file (str "vendor/spicedb/internal/services/integrationtesting/testconfigs/" %))))))

(deftest datomic-testconfigs
  (doseq [f (datomic-fixture-files)]
    (testing (.getName f)
      (try
        (let [config (yaml/parse-string (slurp f))
              {:keys [allowed?]} (rd/make-connection-with-test-config config)]
          (testing "assertTrue"
            (doseq [tuple (->> config :assertions :assertTrue)]
              (let [{:keys [object object-rel subject subject-rel]} (core/parse-tuple tuple)]
                ;; skipping relation checks, only checking concrete entities
                (if subject-rel
                  (println "skipping true" tuple)
                  ; (is false (str "true with subject relation" tuple))
                  (testing tuple
                    (is (allowed? object object-rel subject)))))))

          (testing "assertFalse"
            (doseq [tuple (->> config :assertions :assertFalse)]
              (let [{:keys [object object-rel subject subject-rel]} (core/parse-tuple tuple)]
                (if subject-rel
                  (println "skipping false" tuple)
                  ; (is false (str "false with subject relation" tuple))
                  (testing tuple
                    (is (not (allowed? object object-rel subject)))))))))
        (catch Exception e
          (is (nil? e) "did not throw"))))))

#_(defn xtdb-fixture-files []
    (->>
     ["aliasing.yaml"
      "nil.yaml"
      "nilexclusion.yaml"
      ; "teamwitharrow.yaml"
      "mixednil.yaml"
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
     (map #(io/file (str "vendor/spicedb/internal/services/integrationtesting/testconfigs/" %)))))

(def xtdb-fixture-files datomic-fixture-files)

(deftest xtdb-testconfigs

  (doseq [f (xtdb-fixture-files)]
    (testing (.getName f)
      (try
        (let [config (yaml/parse-string (slurp f))
              {:keys [allowed?]} (rxt/make-connection-with-test-config config)]
          (testing "assertTrue"
            (doseq [tuple (->> config :assertions :assertTrue)]
              (let [{:keys [object object-rel subject subject-rel]} (core/parse-tuple tuple)]
                ;; skipping relation checks, only checking concrete entities
                (if subject-rel
                  (println "skipping true" tuple)
                  ; (is false (str "true with subject relation" tuple))
                  (testing tuple
                    (is (allowed? object object-rel subject)))))))

          (testing "assertFalse"
            (doseq [tuple (->> config :assertions :assertFalse)]
              (let [{:keys [object object-rel subject subject-rel]} (core/parse-tuple tuple)]
                (if subject-rel
                  (println "skipping false" tuple)
                  ; (is false (str "false with subject relation" tuple))
                  (testing tuple
                    (is (not (allowed? object object-rel subject)))))))))
        (catch Exception e
          (is (nil? e) "did not throw"))))))

#_(let [f "vendor/spicedb/internal/services/testconfigs/nil.yaml"
        {:keys [schema relationships assertions]} (yaml/parse-string (slurp f))]
    (core/parse-text-schema schema))

#_(let [f "vendor/spicedb/internal/services/testconfigs/walkbackandforth.yaml"]
    {:keys [schema relationships assertions]} (yaml/parse-string (slurp f))

    node (xt/start-node {})
    rules (-> (core/parse-text-schema schema)
              (rxt/transform-schema))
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
    operations (rxt/tuples+entities->operations {:tuples tuples
                                                 :entities entities})
    _ (xt/submit-tx node operations)
    _ (xt/sync node)
    db (xt/db node)

    tuple "test/document:d1#view@test/otherdocument:o2#viewer"
    {:keys [object object-rel subject subject-rel]} (core/parse-tuple tuple)
      ;
    #_#_query {:find '[?s]
               :where (datalog/allowed-where-parsed object object-rel subject)
               :rules rules}

    query '{:find [?o ?s],
            :where
            [[?o :ns :test/document]
             [?o :id :d1]
             [?s :ns :test/otherdocument]
             [?s :id :o2]
             (view ?o ?s)],
            :rules
            [[(view ?o ?u)
              [?o false ?u]]]
            #_[[(viewer ?o ?u)
                [?o :ns :test/otherdocument]
                [?u :rel/viewer ?o]
                [?u :ns :test/user]]
               [(viewer ?o ?u)
                [?o :ns :test/otherdocument]
                [?s :rel/viewer ?o]
                [?s :ns :test/document]
                (viewer ?s ?u)]
               [(view ?o ?u) (viewer ?o ?u)]
               [(viewer ?o ?u)
                [?o :ns :test/document]
                [?u :rel/viewer ?o]
                [?u :ns :test/user]]
               [(viewer ?o ?u)
                [?o :ns :test/document]
                [?s :rel/viewer ?o]
                [?s :ns :test/otherdocument]
                (viewer ?s ?u)]
               [(view ?o ?u) (viewer ?o ?u)]
               #_[(viewer ?s ?u)
                  [(== ?s ?u)]
                  [?s :ns :test/otherdocument]
                  [?s :id :o2]]
               [(viewer ?o ?u)
                [?o :ns :test/document]
                [?s :rel/viewer ?o]
                [?s :ns :test/otherdocument]]]}

    [#_query
         ; operations
     (seq (xt/q db query))])



