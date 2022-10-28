(ns rebac.xtdb
  (:require
   [rebac.core :as core]))

(defn transform-relation-subject [{:keys [?o ?u object subject]}]
  (let [?r '?r
        ?s '?s]
    (cond
      (:wildcard subject)
      (throw (ex-info "Not implemented yet!" {}))
      #_(list 'and
              [?r :object ?o]
              [?o :ns (:ns object)]
              [?r :object-rel (:rel object)]
              [?r :wildcard (:ns subject)]
              [?u :ns (:ns subject)])

      (:rel subject)
      (throw (ex-info "Not implemented yet!" {}))
      #_(list 'and
              [?r :object ?o]
              [?o :ns (:ns object)]
              [?r :object-rel (:rel object)]
              [?r :subject ?s]
              [?s :ns (:ns subject)]
              [?r :subject-rel (:rel subject)]
              (list (core/object-rule-symbol (:rel subject)) ?s ?u))

      :else
      (list 'and
            [?o :ns (:ns object)]
            [?u (keyword "rel" (name (:rel object))) ?o]
            [?u :ns (:ns subject)]))))

(defn transform-schema [schema]
  ;; TODO: refactor without with-redefs hack
  (with-redefs [core/transform-relation-subject transform-relation-subject]
    (core/transform-schema schema)))
