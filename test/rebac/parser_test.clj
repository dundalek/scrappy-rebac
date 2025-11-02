(ns rebac.parser-test
  (:require
   [clojure.edn :as edn]
   [clojure.java.io :as io]
   [clojure.pprint :as pprint]
   [clojure.test :refer [deftest is testing]]
   [instaparse.core :as insta]
   [rebac.parser :as parser]))

(def broken-input-file?
  #{"arrowillegalfunc.zed"
    "arrowillegalops.zed"
    "arrowops.zed"
    "broken.zed"
    "brokenwildcard.zed"
    "caveatstype.zed"
    "complexcaveat.zed"
    "duplicate_use_statement.zed"
    "invalid_perm_name.zed"
    "invaliduse.zed"
    "invaliduseexpiration.zed"
    "permission_edge_cases.zed"
    "permission_invalid_expression.zed"
    "permission_missing_expression.zed"
    "permission_mixed_annotations.zed"
    "permission_mixed_single_multiple.zed"
    "permission_multiple_types.zed"
    "permission_type_annotation.zed"
    "permission_type_annotation_double_colon.zed"
    "permission_type_annotation_empty_after_colon.zed"
    "permission_type_annotation_just_pipe.zed"
    "permission_type_annotation_newline_after_colon.zed"
    "permission_type_annotation_pipe_no_type_before.zed"
    "permission_type_annotation_trailing_pipe_no_type_after.zed"
    "relation_invalid_type.zed"
    "relation_missing_type.zed"
    "use_typechecking.zed"
    "useafterdef.zed"
    "useexpiration.zed"
    "useexpirationkeyword.zed"})

(def ignored-file?
  #{"associativity.zed"
    "basiccaveat.zed"
    "caveatexpr.zed"
    "caveatwithkeywordparam.zed"
    "ellipsis.zed"
    "emptycaveat.zed"
    "example_comment_then_use_then_comment.zed"
    "expirationnonkeyword.zed"
    "invalidcaveatexpr.zed"
    "invalidellipsis.zed"
    "invalidellipsispart.zed"
    "mixedcaveat.zed"
    "multipleslashes.zed"
    "nestedexpression.zed"
    "niltest.zed"
    "partialwildcardrelation.zed"
    "partialwildcardrelation_external.zed"
    "referencedwildcardrelation.zed"
    "simplecaveat.zed"
    "subjectrelation.zed"
    "subjectrelation_niltest.zed"
    "superlarge.zed"
    "unclosedcaveat.zed"
    "unionchild.zed"
    "unionexample.zed"
    "unionpos.zed"})

(def expected-fixtures-path "fixtures/parser")

(defn expected-file-name [input-file]
  (str expected-fixtures-path "/" (.getName input-file) ".expected.edn"))

(defn fixture-files []
  (->> (file-seq (io/file "vendor/spicedb/pkg/schemadsl/parser/tests"))
       (filter (fn [f] (re-find #"\.zed$" (.getName f))))))

(deftest parser-test
  (doseq [f (fixture-files)]
    (when-not (ignored-file? (.getName f))
      (testing (.getName f)
        (let [parse-future (future (insta/parses parser/zed (slurp f)))
              parses (deref parse-future 5000 ::timeout)]
          (cond
            (= parses ::timeout)
            (is false "Parsing exceeded 5 second timeout")

            (broken-input-file? (.getName f))
            (is (= 0 (count parses)) "no parse for broken input")

            :else
            (do
              (is (= 1 (count parses)) "unambiguous single parse tree")
              (is (= (edn/read-string (slurp (expected-file-name f)))
                     (first parses))))))))))

(comment
  (doseq [f (fixture-files)]
    (when-not (broken-input-file? (.getName f))
      (-> (insta/parse parser/zed (slurp f))
          (pprint/pprint (io/writer (expected-file-name f)))))))
