(ns rebac.parser-test
  (:require
   [clojure.edn :as edn]
   [clojure.java.io :as io]
   [clojure.pprint :as pprint]
   [clojure.test :refer [deftest is testing]]
   [instaparse.core :as insta]
   [rebac.parser :as parser]))

(def broken-input-file?
  #{"brokenwildcard.zed"
    "broken.zed"
    "permission_invalid_expression.zed"
    "permission_missing_expression.zed"
    "relation_invalid_type.zed"
    "relation_missing_type.zed"})

(def expected-fixtures-path "fixtures/parser")

(defn expected-file-name [input-file]
  (str expected-fixtures-path "/" (.getName input-file) ".expected.edn"))

(defn fixture-files []
  (->> (file-seq (io/file "/home/me/dl/git/spicedb/pkg/schemadsl/parser/tests"))
       (filter (fn [f] (re-find #"\.zed$" (.getName f))))))

(deftest parser-test
  (doseq [f (fixture-files)]
    (testing (.getName f)
      (let [parses (insta/parses parser/zed (slurp f))]
        (if (broken-input-file? (.getName f))
          (is (= 0 (count parses)) "no parse for broken input")
          (do
            (is (= 1 (count parses)) "unambiguous single parse tree")
            (is (= (edn/read-string (slurp (expected-file-name f)))
                   (first parses)))))))))

(comment
  (doseq [f (fixture-files)]
    (when-not (broken-input-file? (.getName f))
      (-> (insta/parse parser/zed (slurp f))
          (pprint/pprint (io/writer (expected-file-name f)))))))
