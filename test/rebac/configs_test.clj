(ns rebac.configs-test
  (:require
   [clj-yaml.core :as yaml]
   [clojure.java.io :as io]
   [clojure.test :refer [deftest is testing]]
   [rebac.core :as core]
   [rebac.datomic :as rd]
   [rebac.xtdb :as rxt]))

#_(defn fixture-files []
    (->> (file-seq (io/file "vendor/spicedb/internal/services/testconfigs"))
         (filter (fn [f] (re-find #"\.yaml" (.getName f))))))

(defn datomic-fixture-files []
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
   (map #(io/file (str "vendor/spicedb/internal/services/testconfigs/" %)))))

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

(defn xtdb-fixture-files []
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
    ; "walkbackandforth.yaml"
    "wildcardnested.yaml"
    "wildcardwithintersection.yaml"
    "wildcardwithrightsideexclusion.yaml"]
   (map #(io/file (str "vendor/spicedb/internal/services/testconfigs/" %)))))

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
