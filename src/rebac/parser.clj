(ns rebac.parser
  (:require
   [hyperfiddle.rcf :as rcf]
   [instaparse.core :as insta]))

(def zed
  (insta/parser
   "file = (<skip> (definition | <caveat>))* <skip>
    definition = <'definition'> <whitespace> _identifier <skip> <'{'> (<skip> ( relation | permission ) <skip> <';'>? )* <skip> <'}'>
    caveat = <'caveat'> <skip> #'[^{]*' <skip> <'{'> (!'}'  (#'.' | '\\n'))* <skip> <'}'>
    relation = <'relation'> <whitespace> _identifier <skip> <':'> <skip> specific-type-reference (<skip> <'|'> <skip> specific-type-reference)* (<skip> <'with'> <skip> <_identifier>)?
    specific-type-reference = type-name (<'#'> relation-name)? | type-name type-wildcard
    type-wildcard = <':*'>
    type-name = _identifier
    relation-name = _identifier | '...'
    permission = <'permission'> <whitespace> _identifier <skip> <'='> <skip> exclusion-choice

    (* These are set up to mimic left-recursive implementation of spicedb parser.
       The order of precedence is exclusion, intersect, union. *)
    <exclusion-choice> = exclusion-expression | intersect-choice
    exclusion-expression = exclusion-choice <skip> <'-'> intersect-choice
    <intersect-choice> = intersect-expression | union-choice
    intersect-expression = intersect-choice <skip> <'&'> union-choice
    <union-choice> = union-expression | base-expression
    union-expression = union-choice <skip> <'+'> base-expression
    <base-expression> = <skip> (arrow-expression | nil-expression | identifier | <'('> <skip> exclusion-choice <skip> <')'>)
    arrow-expression = arrow-expression-left <'->'> identifier
    <arrow-expression-left> = arrow-expression | identifier

    nil-expression = <'nil'>
    identifier = _identifier
    <_identifier> = !nil-expression #'[a-zA-Z0-9_/]+'
    skip = (whitespace | multiline-comment | singleline-comment)*
    multiline-comment = '/*' (!'*/' (#'.' | '\n'))* '*/'
    singleline-comment = '//' #'[^\\n]*' '\\n'
    whitespace = #'\\s+'"))

(rcf/tests
 (insta/parses
  zed
  "definition user {}

   definition resource {
     relation writer: user
     relation viewer: user
     permission edit = writer
     permission view = viewer + writer
   }")
 :=
 '([:file
    [:definition "user"]
    [:definition
     "resource"
     [:relation "writer" [:specific-type-reference [:type-name "user"]]]
     [:relation "viewer" [:specific-type-reference [:type-name "user"]]]
     [:permission "edit" [:identifier "writer"]]
     [:permission
      "view"
      [:union-expression
       [:identifier "viewer"]
       [:identifier "writer"]]]]]))
