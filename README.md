
**Status**: 🚧 [Scrappy Fiddle](https://dundalek.com/entropic/scrappy-fiddles) 🚧 experimental incomplete proof-of-concept, not suitable for production use.

A proof-of-concept implementation of ReBAC authorization using Datalog graph queries with Datomic/XTDB1.

## Introduction

[Role-based Access Control](https://en.wikipedia.org/wiki/RBAC) (RBAC) and other traditional authorization methods can get tricky for applications with complex permission models.

[Relationship-based access control](https://en.wikipedia.org/wiki/Relationship-based_access_control) (ReBAC) is a more recent alternative, where permissions are defined by the presence of relationships between subjects and resources.
Authorization is performed by traversing graph of relationships.

ReBAC was introduced by Google in [Zanzibar](https://authzed.com/blog/what-is-zanzibar/).

Notable open-source implementation is [SpiceDB](https://en.wikipedia.org/wiki/RBAC), which implements its own custom query engine.
The challenge is that it runs as a separate service which introduces operational complexity,
as there needs synchronization mechanism to copy relationship data form the application database.

#### Using graph databases

The question this project explores is: Could we express permission checks as graph queries and execute against general graph databases?

In the Clojure ecosystem the candidates are Datomic or XTDB1 and expressing the queries using Datalog. 

## Implementation

The idea is to use [SpiceDB schema language](https://authzed.com/docs/spicedb/concepts/schema) to define types of entities and ther relationships. The benefit is that we can use [SpiceDB Playground](https://play.authzed.com/) to visualize, reason about and debug rules. We can also leverage SpiceDB test suite to validate the implementation.

The schema is parsed using Instaparse and Datomic schema and [datomic rules](https://docs.datomic.com/query/query-data-reference.html#rules) are generated. By using rules we can express also recursive relationships.

Permission checks are translated to datalog queries that use rules from the schema.

## Example

Examples are in [dev/examples/](./dev/examples/).

Example schema from the [arrow](./dev/examples/arrow.clj) example:

```clj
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
```

It can be also defined in the data form:

```clj
(def data-schema
  [[:definition :user
    [:relation :owned-account [:| :ldap-user :github-user]]]

   [:definition :ldap-user]

   [:definition :github-user]

   [:definition :document
    [:relation :viewer :user]
    [:permission :view [:+ :viewer :viewer->owned-account]]]])
```

Permission checks:

```clj
(allowed? "document:readme" "view" "user:root")
:= true

(allowed? "document:readme" "view" "github-user:jzelinskie")
:= true

(allowed? "document:readme" "view" "ldap-user:jimmy")
:= true

(allowed? "document:readme" "view" "user:notroot")
:= false
```

Enumeration queries:

```clj
(users-for-relation "document:readme#viewer")
:= #{"user:root"}

(users-for-relation "document:readme#view")
:= #{"ldap-user:jimmy" "user:root" "github-user:jzelinskie"}
```

## Limitations

- Incomplete implementation
  - Many examples from SpiceDB test suite currently fail.
- Not suporting relation checks
  - SpiceDB has a feature that allows querying the schema and asserting propertie of the relations.
  - With the current model we cannot query relations themselves if there are no entities belonging to that relation.
- No intention to implement Caveats 
  - [Caveats](https://authzed.com/docs/spicedb/concepts/caveats) are custom expressions evaluated on relations.
  - Alternative in Datomic-backed model would be to support defining Datalog patterns.
- Only fully consistent semantics
  - Which will likely be enough up to medium scale.
  - But might struggle for larger scale, which SpiceDB/Zanzibar solve with Zookie consitency mechanism.
- Unverified performance 
  - Performance is a big question mark, especially for traversals of recursive rules.
  - Benchmarking is needed to determine if generic query planers are performant enough compared to specifically-optimized custom engine.

## Development

Run tests with `bb test:once`.

## Related

- [EACL](https://github.com/theronic/eacl) - alternative Datomic-based implementation of ReBAC used in production
