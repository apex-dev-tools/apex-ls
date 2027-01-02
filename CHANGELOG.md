# Changelog

All notable changes to this project will be documented in this file.

The format is based on [Keep a Changelog](https://keepachangelog.com/en/1.1.0/),
and this project adheres to [Semantic Versioning](https://semver.org/spec/v2.0.0.html).

## [Unreleased]

### Changed

- JVM analysis now uses four threads by default to prefetch method bodies during cold loads.
  This speeds up loading and increases peak heap and process memory. Set
  `APEXLS_BLOCK_PREFETCH_THREADS=0` to turn prefetching off if the JVM is near its heap limit (#612).
- Updated apex-parser to 6.0.0, which matches Salesforce more closely on strings and query
  values. Source that Salesforce rejects is now reported as a syntax error for a raw line break in
  an Apex string or `FIND` search string, a `'''` literal or a rejected escape in a SOQL or SOSL
  value, a bracketed list after an operator other than `IN`, `NOT IN`, `INCLUDES` or `EXCLUDES`, a
  subquery after an operator other than `IN` or `NOT IN`, a form feed between tokens, and a `'''`
  literal whose opening quotes are followed by a bare CR (#624)
- A string with an invalid escape is now reported once, without the unrelated errors that used to
  follow it, and is still treated as a `String`. A string that is never closed is reported as
  "Unterminated string literal" rather than as an invalid escape (#624)
- A `'''` literal whose opening quotes are followed by a bare CR now says that LF or CRLF is required
  there, rather than only asking for a new line (#621)
- `.forceignore` rules, and `path` patterns in the `exclude` setting of `sfdx-project.json`, now give
  the same results as the node-ignore 5.3.2 package. Check your rules when upgrading, as some
  files may appear in or disappear from the analysis (#640):
  - More files are ignored. A rule without a trailing slash, such as `node_modules`, `foo*` or
    `a/b`, now also ignores everything inside a matching directory. `**/temp/` now also matches a
    `temp` directory next to the `.forceignore` file, and a rule ending in `**` after other text, such
    as `foo**`, now works
  - Fewer files are ignored. `a/temp/` now only matches from the directory holding the
    `.forceignore` file, so `b/a/temp` is included. Use `**/a/temp/` to match it at any depth
  - A directory re-included by a rule with a trailing slash, such as `/*` followed by
    `!/force-app/`, is now loaded
  - `[^abc]` now matches one of `^`, `a`, `b` or `c`, as node-ignore has no negated ranges. It used
    to match any other character
  - Escapes such as `\*` now work, and a rule with an unclosed bracket or reversed range, such as
    `foo[` or `[z-a]`, no longer stops the workspace loading. Any rule that is still invalid, such
    as `[~-!]`, is skipped

### Removed

- **Breaking:** the stdin/stdout JSON-RPC server, `io.github.apexdevtools.apexls.Server`, has been
  removed, with `RPCServer`, `OrgAPI`, `OrgAPIImpl` and their request and result wrappers in
  `com.nawforce.apexlink.rpc`. JVM callers should use `com.nawforce.apexlink.api.Org` in-process,
  and other callers the `io.github.apexdevtools.apexls.Batch` commands. The `Org` API, the types it
  returns and `OpenOptions` keep their packages, so code using them needs no import changes (#617)
- **Breaking:** `OpenOptions.withExternalAnalysisMode`, which already had no effect, has been
  removed. Delete any calls to it (#617)
- **Breaking:** `ServerOps.getExternalAnalysis` and `ServerOps.setExternalAnalysis`, which already
  had no effect, have been removed along with `ExternalAnalysisConfiguration` and `AnalysisMode`
  and its values. Delete any calls to the removed methods and references to those types (#636)
- **Breaking:** apex-ls no longer depends on `scala-json-rpc`. The JSON support on the types the
  `Org` API returns now uses `upickle.default` in place of `JSONRPCPickler`, writing the same JSON,
  and `OpenOptions` no longer has any. Projects that relied on getting `scala-json-rpc` through
  apex-ls must now declare it themselves (#617)
- Removed the deprecation warning for `forceIgnoreVersion` in `sfdx-project.json`. The language server still uses V2 for `.forceignore` files (#426).

### Fixed

- Apex classes used as Visualforce controllers or extensions in another package directory
  are recognized as used on project load (#648).
- Unused warnings update when an Apex class or trigger is deleted or edited to remove its
  last reference to another class (#649).
- Hover, definition and completion preserve saved diagnostics and dependency links when using
  editor buffers (#652).

- Impacted-test discovery skips tests from `unpackagedMetadata` unless their Apex class file is
  explicitly supplied or is also covered by a package directory. These tests are still analysed
  and returned by declared-test queries (#618)
- Impacted-test discovery no longer misses tests, or returns different tests from one load to the
  next, when a type is reached both from a changed class and from its superclass or interface. It
  is also faster on projects with many shared dependencies (#618)
- Dependency counts for a whole project no longer list a class or trigger twice when an
  `unpackagedMetadata` directory is inside a package directory, or contains one (#618)
- Project load now reports invalid strings in annotation values, and unexpected tokens or a trailing
  comma after field names, at the same positions as a refresh (#626, #642, #647)
- Field initializer assignment errors underline the full declarator on both project load and
  refresh, including when a declaration contains several fields (#643)
- Refreshing custom labels and Visualforce pages and components now reports file errors and clears
  them when fixed (#633)
- Deleting a Visualforce page or component now updates unused warnings for its controller (#634)
- Deleting a duplicate Apex class or trigger file now loads the remaining source and updates its
  dependants (#635)
- The `\s` escape in Apex strings, line continuations in `'''` literals, the `\_` and `\%` escapes
  in SOQL `LIKE` patterns, and Apex escapes or a leading comment in the search string of
  `[FIND '...']` no longer report syntax errors (#624)
- Completions after `when` in a `switch` and in annotation values no longer offer string literals as
  mangled keywords such as `tringLitera` (#624)
- Syntax errors, "meta file is missing" and duplicate file errors, and duplicate field errors are no
  longer lost when a class, trigger or page is validated again after a refresh, or when only its
  `-meta.xml` file is refreshed. Errors that have been fixed in an abstract superclass no longer
  come back (#619)
- Errors in a class are no longer lost when a class that extends one of its abstract inner classes is
  validated again after a refresh (#619)
- Duplicate fields and properties are now always reported, previously this needed something to use a
  field of the class (#619)
- Completions no longer offer mangled token names such as `ntegerLitera` and `dentifie` as keywords.
  They appeared after `when` in a `switch`, in annotation values, and where a name is expected (#628)
- Syntax errors in field initialisers and property blocks are reported against the right workspace
  when a process opens more than one, or opens the same one again. They went to the first workspace
  opened, and later ones were cached as having no such errors (#629)
- Syntax errors in field initialisers and property blocks are no longer occasionally lost when a
  workspace has a large number of them (#629)
- Syntax errors in field initialisers that were only reported after editing a class are now also
  reported when it is loaded. These are anything left over after a complete initialiser, as in
  `Integer a = 1 2;` or `String a = '''abc''';`, errors in a field that follows a `<` or `>` in the same
  declaration, and errors in an initialiser with no space between the `=` and an operator or bracket,
  as in `Integer a =-1 2;`. That last kind of initialiser was not checked at all on loading (#627)
- A field with nothing after its `=`, as in `Integer x = ;`, no longer causes a second syntax error in
  the field or method after it when a class is edited (#627)

## [6.4.0] - 2026-10-22

### Added

- The `APEXLS_BLOCK_PREFETCH_THREADS` environment variable sets the starting method body prefetch
  thread count, `0`, `2` or `4`, for every JVM entry point, including `Batch`, `CheckForIssues`
  and the language server. Prefetching stays off by default, and a count set through the API or
  `benchmark-load` takes precedence (#590)
- Support for the Winter '27 `@BeforeClass` integration-test lifecycle hook. Hooks are no longer
  reported as unused or listed as test methods, and are validated against the platform's rules:
  they must be static, in an `@IntegrationTest` class, take no parameters, return void, and appear
  at most once per class (#591)
- The value bound in an inline SOQL `SET OPTIONS` clause must now be a `Database.QueryOptions`.
  Other types report "SET OPTIONS bind variable must be of type Database.QueryOptions", matching
  the platform (#602)

### Changed

- Updated apex-parser to 5.3.0, adding support for the SOQL `SET OPTIONS` clause. Inline queries
  can end with a bind such as `[SELECT Id FROM Account SET OPTIONS :opts]`, and the bound
  variable is resolved and counted as used like any other bind (#601)
- Upgraded platform types to Salesforce Winter '27 via standard-types and sobject-types 68.0.0.
  This adds the Data 360 `Limits` cursor and flex-credit methods, `Database.QueryOptions` and
  `Database.QueryOptionsBuilder`, the Winter '27 CMS `ConnectApi` methods and types, and the
  Winter '27 SObjects. Change event `ChangeEventHeader` fields are now typed as
  `EventBus.ChangeEventHeader`, so passing them to methods that take that type no longer reports
  an error (#602, #603)

### Fixed

- The background cache flusher used when auto-flush is enabled is more robust. An error while
  flushing no longer stops the thread, ending later automatic refreshes and cache writes, and its
  thread now stops once the org is no longer referenced instead of keeping it in memory. Refresh
  requests are now queued under the org's refresh lock, and clearing the shared name caches no
  longer races with cache creation (#589)
- More than one `@TearDown` method in a class is now reported as an error, as the platform only
  allows one (#591)
- A spurious "No matching method found" warning for `Set.addAll`, `removeAll` or `retainAll` when
  the argument's type can't be resolved. The unresolved type is already reported, so only that
  error remains (#579)

### Security

- Updated `@xmldom/xmldom` to 0.8.15 in the npm package, fixing advisories that let crafted
  metadata XML cause quadratic parsing time or memory use. Most of the other xmldom advisories
  affect DOM creation and serialization, which apex-ls doesn't use

## [6.3.2] - 2026-10-18

### Security

- Metadata XML files containing a DOCTYPE declaration are now rejected with an error diagnostic,
  matching Salesforce, which rejects them on deploy. The JVM parser previously processed DTDs, so
  a crafted metadata file could load an external DTD and resolve external entities, disclosing
  local files or HTTP responses reachable from the analyzing process (GHSA-5cjp-4vvm-c9p6)

## [6.3.1] - 2026-09-30

### Added

- A `namespace` field on each type in the `dependency-report` and `dependency-bombs` batch results,
  and `extendingIdentifiers`, `implementingIdentifiers` and `usingIdentifiers` arrays of
  `{name, namespace}` on report nodes, alongside the existing name arrays. A qualified name alone
  cannot distinguish a namespaced `ns.Foo` from an inner class of an unnamespaced class `ns`, and
  referenced types from dependency packages have no node of their own to look the namespace up
  from (#581)
- A `--log-level none|info|debug|trace` option shared by the batch commands, defaulting to `none`.
  Workspace load and analysis logs are written to stderr, so stdout still carries exactly one JSON
  response. Batch commands previously always loaded the workspace with logging off, leaving batch
  callers no way to get these logs (#582)
- A `--paths-file <file>` option on the `test-classes` batch command, reading additional paths from
  a UTF-8 file with one path per line. Selections passed as `--path` arguments could exceed the
  command-line length limit, 32,767 characters on Windows, where the JSON-RPC request carried its
  paths in the message body (#585)

### Fixed

- Impacted test class discovery, used by the `test-classes` batch command and the RPC
  `getTestClassNames`, failing with a stack overflow on a cyclic class hierarchy. An outer class
  extending its own inner class is valid Apex, but the checks walking superclasses and outer
  classes did not track what they had visited, and superclass or interface cycles in invalid code
  were followed indefinitely. The batch dispatcher now also reports a stack overflow as a failure
  response instead of exiting without one (#587)

## [6.3.0] - 2026-09-30

### Added

- Diagnostic reporting exclusions in `plugins.apex-ls.exclude`, selectable by project-relative
  `.forceignore` path pattern, diagnostic severity, stable ID, or a conjunction of selectors.
  Exclusions apply consistently to language-server API reports, CLI output, and CLI exit status
  while retaining raw diagnostics for internal workspace validity (#322)
- Optional prefetching of method bodies during a workspace load, off by default and enabled with
  `ServerOps.setBlockPrefetchThreads(2)` or `(4)`. Method bodies are parsed lazily on first use,
  which places that parsing inside the sequential validation pass even though it has no ordering
  constraint; parsing them ahead of the validation cursor removes it from the critical path.
  Measured on the public sample projects this cuts cold load time by 17-34%, at the cost of holding
  the parsed statements of a bounded window of files until they are validated (#550)
- A `--block-prefetch-threads` option on the `benchmark-load` batch command and the
  `tools/load-benchmark` driver, so a load can be measured with method body prefetching on. Only
  the counts the server accepts are allowed, and each result reports the count that was in force,
  so a run cannot report a setting that was silently ignored (#550)
- Stable lower-kebab-case IDs for Apex syntax errors, missing-name diagnostics, and unused
  findings. `CheckForIssues` now uses IDs in text prefixes and PMD `rule` attributes, and adds an
  `id` field alongside `category` in JSON. Diagnostics not yet catalogued continue to use their
  category name as a fallback (#557)
- A `CheckForIssues` `--detail errors-and-unused` level that reports errors and unused findings
  while excluding ordinary warnings, for batch/CI consumers that want unused findings to affect
  output and exit status without accepting all warnings. The text, JSON and PMD reports and the
  exit status are now all derived from one selected set of issues, so what is reported and what the
  exit status claims can no longer disagree. `errors`, `warnings` and `unused` keep their existing
  meanings and the exit codes are unchanged (#481)
- A repeatable workspace load benchmark, a `benchmark-load` JVM batch command reporting total load
  time, phase breakdown, size profile and full effective configuration as JSON, driven by
  `tools/load-benchmark` for a fresh JVM per run, fixed heap, repetition, interleaving, bounded
  parallelism and optional JFR capture, with a committed `apex-samples` v1.4.0 baseline (#539)
- Errors for the `@AuraEnabled` shape and placement rules the platform enforces: the full set of
  platform types that cannot be used as an `@AuraEnabled` return, parameter or field type (only
  `Set` was recognised before, so `Map<SObjectType, List<SObject>>` and other common cases were
  missed), `AuraEnabled fields do not support type of X` for fields (properties stay unrestricted),
  `AuraEnabled fields cannot be static` (static properties stay legal), and
  `Non static AuraEnabled methods must be named with a prefix 'get'` (#326)
- Explicit `Location.point`, `Location.wholeLine`, and half-open `Location.span` factories, plus
  source extraction that clamps whole-line sentinels before line endings (#362)
- Source-accurate, half-open lexical ranges for successfully parsed XML elements on JVM and
  Scala.js, exposed through `XMLElementLike.location` while retaining the existing `line` API
  (#535)
- Targeted warnings when a SOQL or child-relationship RecordSet is passed to a scalar SObject
  parameter, where Salesforce runtime success depends on the RecordSet containing exactly one row
  (#394)
- Org-scoped `OpenOptions.withUnusedOnError` configuration for batch/CI callers that need unused
  diagnostics alongside errors, while preserving IDE-friendly suppression by default (#517)
- A versioned JVM batch dispatcher with centralized workspace and cache options, stable JSON
  result/error envelopes, and machine-clean stdout for one-shot analysis integrations (#527)
- JVM batch commands for deterministic dependency reports, scoped dependency counts, and dependency
  bomb rankings (#528)
- Public impacted and declared test-class discovery APIs, plus a deterministic `test-classes` JVM
  batch command with dependency explanations and namespace-qualified names (#529)
- Recognition of `@SuppressWarnings(value='PMD')`, the named form of the annotation parameter. It
  is legal Apex and carries the same meaning as the bare `@SuppressWarnings('PMD')`, but was
  previously ignored, so the suppression had no effect (#541)
- Validation of annotation parameters, driven by a per-annotation property table of names, value
  types, allowed values and allowed targets. Reported against the parameter at fault, from both
  parser adapters: a comma between parameters (`Expecting ')' but was: ','`, Apex separates them by
  whitespace alone), a bare value where a name is required, an unknown parameter name
  (`No such property, bogus, defined on this annotation: AuraEnabled`), a value of the wrong type
  (`Invalid value for property scope expected type String`), an unknown value for a parameter with
  a fixed set (`Annotation property, scope on AuraEnabled, unknown value: bogus`), a parameter used
  on a declaration that does not accept it (`Annotation property, cacheable on AuraEnabled, is not
  allowed on fields`), and the cross-parameter rules on `@AuraEnabled`, `@InvocableVariable` and
  `@IsTest`. `@JsonAccess()` and `@RestResource` url format are also checked. Annotations whose
  parameters have not been established against an org, and annotations apex-ls does not know, are
  not validated, so a new platform annotation still analyses cleanly (#541)
- Errors when an inaccessible nested Apex class, interface, or enum is written explicitly in
  source, covering declared, parameter, return, construction, cast, `instanceof`, type literal,
  qualifier, catch, for-loop, switch, extends and implements positions, honouring same-file access
  and the `@TestVisible` unit-test exception. Type reference positions are checked for qualified
  names such as `Outer.Hidden`; a name Apex resolves unqualified through a superclass in another
  file is not reported there. A `catch` clause type is only checked when its exception variable is
  used, matching when the platform enforces it (#341, #549)
- An error where a method is called whose return type is a nested type not visible from the calling
  file, `Method return type Outer.Hidden is not visible for: Outer.Hidden Outer.make()`. The return
  type is not written at the call site, so it was not covered by the checks on written type
  references added for #341; it is now checked against the resolved method, as the org does. The
  check applies wherever the call appears, including where the result is discarded, and covers
  nested classes, interfaces, enums and exceptions. Only the return type itself is checked and never
  its type arguments, matching the org, which accepts a `List<Hidden>` return where it rejects a
  bare `Hidden` one (#551)
- Unknown value errors for `@JsonAccess`. `serializable` and `deserializable` accept `never`,
  `sameNamespace`, `samePackage` and `always`, case insensitively, and nothing else
  (`Annotation property, serializable on JsonAccess, unknown value: bogus`). The accepted set had
  not been established against an org, so the two properties were previously validated only as
  plain strings (#556)
- `Required property is missing: urlMapping` where `@RestResource` is written without a url. The
  platform requires it however the annotation is written, so the bare form, the empty parameter
  list, and a list naming only other properties are all rejected (#556)
- Load benchmark reporting of what validation spends its time on: separately timed method map,
  constructor map, body declaration and outer dependency spans, and counts of the type resolutions
  performed while validating along with how many were answered from the per type cache (#540)
- Hover for fields, properties, enum constants and triggers, where before only methods,
  constructors and types were served. Identifiers at declaration sites are also hoverable, so the
  name of a class, method, constructor, field, property, enum constant or trigger shows the same
  signature as a reference to it (#569)
- Hover now appends the ApexDoc comment written immediately before a type, method, constructor,
  field, property, enum constant or trigger, after the fenced signature, for declarations parsed by
  the ANTLR parser, such as files sent with editor content. The comment delimiters and leading
  asterisks are removed but the text is otherwise shown as written. Annotations and modifiers do
  not separate a comment from the declaration it documents, so `@AuraEnabled` and `@TestVisible`
  members keep their documentation, while an ordinary comment or another declaration in between
  does. A comment with no text, such as a banner of asterisks, leaves the signature-only hover
  unchanged (#565)
- Hover shows ApexDoc comments for types, methods, constructors, fields, properties and enum
  constants loaded by the outline parser, so documentation is available after a workspace load
  and not only once a file has been re-parsed. The comments attached match those found by the
  ANTLR parser (#566)
- Hover renders ApexDoc comments as structured markdown rather than stripped raw text. The reader
  is deliberately tolerant of real-world comments: decorative banners, `**/` terminators and lines
  without a leading `*` are handled, `@description` is treated as the main description, and
  `@exception`, `@returns` and `@params` are read as `@throws`, `@return` and `@param`, including
  `@param name - description` and `@param name : description`. Parameters, return, throws and
  see-also tags get their own sections, with repeated return tags listed separately, while other
  tags, including unknown and misspelled ones, stay visible as `**@tag** value`. `{@code}` renders
  as code, and `{@link}`, `{@linkplain}`, `{@literal}` and `{@hidden}` render as text. Long
  descriptions are capped at 10 lines and 1000 characters while recognised tag sections are
  retained, and the whole output, including any code fence it has to close, is capped at 3000
  characters. HTML, images, headings, link reference definitions and unbalanced code fences in a
  comment cannot break the hover's structure. CR-only and Unicode line separators are read as line
  breaks, and a line starting with bold text is not mistaken for asterisk decoration. Malformed
  comments never produce diagnostics (#568, #577)
- Hover shows ApexDoc comments for types, methods, constructors, fields and properties loaded from
  the parsed cache, so documentation no longer disappears on a warm workspace load. Summaries
  record only the byte range of each comment, and the text is read back from the declaring file
  when hovered, but only while that file still matches the summary's `sourceHash`. An edited,
  missing or unreadable file gives the signature-only hover rather than stale documentation (#567)

### Changed

- `TypeSummary`, `MethodSummary`, `FieldSummary` and `ConstructorSummary` gain a trailing
  `doc: Option[DocSummary] = None` field holding the doc comment byte range. Existing source
  that constructs these positionally still compiles, but binary consumers must be recompiled
  against this release, and pattern matches that destructure these case classes need the extra
  field. The doc range is not part of summary equality, so documentation-only edits do not
  affect change detection (#567)
- Hover results now identify their content as markdown and deliberately fence Apex type, method,
  and constructor signatures, so clients no longer have to guess the payload format or add their
  own code fence. Constructor headers now use the declaring type name and qualified parameter
  types instead of the literal word `constructor` with unqualified types, in both hover and
  completion item detail (#564)
- A required annotation parameter is now also checked on the bare annotation form, so
  `@JsonAccess` with no parentheses is reported just as `@JsonAccess()` is, matching the platform
  (#556)
- A parameter written more than once is now validated only where it was written last. The platform
  reads the parameter list as a map, so `@JsonAccess(serializable='bogus' serializable='always')`
  compiles and is no longer reported, and the unknown name, value type, value set, format and
  target checks each apply once, to the winning value (#556)
- The `@AuraEnabled`, `@InvocableVariable` and `@IsTest` cross-parameter rules now read a quoted
  Boolean value as the platform coerces it, where before they fired only on a literal `true` or
  `false`. The platform is not consistent about how it coerces: `cacheable`, `SeeAllData` and
  `IsParallel` count only `'true'` as true, so `@AuraEnabled(cacheable='yes' scope='global')` is
  rejected, while `required` counts everything but `'false'` as true, so
  `@InvocableVariable(required='yes' defaultValue='z')` is rejected too. Both readings are org
  verified (#556)
- Annotation parameters are now read as a structured list of names, values, separators and
  locations rather than as a flattened string, from both the outline parser and the ANTLR parser.
  The ANTLR path previously read only a bare value, so a named parameter such as
  `@AuraEnabled(cacheable=true)` was seen as having no parameters at all. No new validation is
  applied to what is read (#541)
- Updated `outline-parser` to 2.2.0 to read the location of ApexDoc comments (#566)
- Updated `outline-parser` to 2.1.0 and `apex-parser` to 5.2.0. The apex-parser annotation grammar
  is tightened to match the platform: `@Schema.AuraEnabled`, nested annotations, array-initialiser
  values such as `label={'a','b'}`, and non-literal values such as `@AuraEnabled(cacheable=foo)`
  are now syntax errors (#541)
- Labels, inline SObject components, and XML-derived metadata validation diagnostics now use exact
  element ranges; standalone metadata components continue to use whole-file locations (#362)
- The private parent class check on `extends` now reports `Type is not visible: <type>` against the
  written parent type name rather than the class identifier, and applies the same `@TestVisible`
  and same-file rules as every other explicit type reference (#341)

### Fixed

- Concurrent outline parsing now uses thread-safe JVM caches for names, type names and modifier
  results, removing unsafe concurrent writes during cold workspace loads (#548)
- The overload named in a `No matching method found` or `Ambiguous method call` message no longer
  varies between runs on identical input. The members of an overload group were held in the order
  they were discovered, which for platform types is the order of `java.lang.Class.getMethods` and
  so is not stable between runs, and the message named whichever member came first. Groups are now
  ordered by parameter type, then return type, then modifiers. The same order decided which
  overload was resolved where an argument is `any`, or where two overloads are equally specific for
  the arguments given, so what is resolved, and the dependencies, references and unused findings
  that follow from it, are now stable too (#553)
- Cold workspace loads now really do parse in parallel when the multi-threaded outline parser is
  selected. The parse loop iterated the class list through a parallel collection's iterator, which
  is sequential, so parsing ran on a single thread whichever parser was chosen. Parsing now runs on
  a bounded pool of at most four threads: measurement shows the per file cost of parsing grows with
  concurrency, so beyond a few threads wall clock stops improving while CPU use keeps climbing.
  `-Dscala.concurrent.context.maxThreads=N` sets the level explicitly (#540)

## [6.2.0] - 2026-07-29

### Added

- Warnings when a static method implements an interface method or inherited abstract method, since
  static implementations of instance contracts can be confusing (#351)
- Documentation and clarified diagnostics for the deliberate difference between apex-ls package-directory handling and Salesforce's merged deployment behaviour (#339)
- `dependencyCountAliases` `sfdx-project.json` option to define named (and optionally nested) presets for `// MaxDependencyCount(...)`, so `// MaxDependencyCount(med)` or `// MaxDependencyCount(group.name)` can be used instead of repeating raw numbers across files (#324)

### Fixed

- A catch clause whose type is a nested type that is not visible from the catching file is no
  longer reported as `Type is not visible` when the handler does not use the exception variable.
  Apex only enforces the visibility of a caught type where the handler references the exception,
  so a handler that ignores the exception compiles while the same clause with `throw e;` in its
  body does not. Every other written type reference, local declarations included, is checked as
  before (#549)
- Completions from test classes now include accessible `@TestVisible` members (#522)
- Static final assignments from instance initializer blocks now receive targeted advisory guidance
  matching Apex legality, and final-assignment warnings distinguish enforced fields from
  deliberately stricter guidance for locals and parameters (#124)
- `System.FormulaValidationException` and `System.FormulaEvaluationException` now resolve in valid
  catch clauses (#514)
- Duplicate annotations on declarations are now reported as errors, including annotations with different or unrecognized arguments (#287)
- Abstract and override methods with omitted or private visibility now report an error, matching the latest Apex compiler behaviour (#386)
- Set assignments and List/Set constructor initializers now enforce the platform's collection element-type compatibility rules (#318)
- Classes implementing an interface method whose parameter or return type is a ghosted (unavailable dependency package) type no longer report a false `Non-abstract class must implement method` diagnostic when the implementation uses a different, project-local type (#327)
- `addAll`/`removeAll`/`retainAll` on `List`/`Set` (e.g. `Set<Id>.addAll(List<String>)`, such as the result of `String.split`) now require the collection argument's type parameter to exactly match, requiring an explicit cast, matching the Apex compiler; the sole exception, `List<T>.addAll(List<T>)`, is unaffected (#293)

### Removed

- Internal Service Provider Interface (SPI) support used to integrate external analysis tools such as the now-deprecated apex-ls-pmd has been removed. Public APIs that configured external analysis (`ServerOps.getExternalAnalysis`/`setExternalAnalysis`, `OpenOptions.withExternalAnalysisMode`, and the RPC method `setExternalAnalysisMode`) are retained as deprecated no-op stubs for backward compatibility, and now log a deprecation notice (#439)

## [6.1.0] - 2026-07-03

### Added

- Bound variables are now extracted from SOQL `WHERE FORMULA(...)` comparisons (e.g. `WHERE FORMULA('EndDate - StartDate') > :days`), following the apex-parser WHERE AST split; `FORMULA(...)` remains rejected in `HAVING` (#495)
- Recognition of Summer '26 test annotations `@IntegrationTest` and `@TearDown`, including test-class and unused-analysis handling (#468)
- Acceptance of Summer '26 multi-line string literals (`'''...'''`) in expressions and `switch` when clauses (#447)
- Targeted diagnostic for malformed multi-line string literals such as `'''abc'''` and `''''''`, replacing the generic "mismatched input" syntax error (#443)
- Qualified enum constants are now permitted in `switch` when clauses (e.g. `when MyEnum.A`) (#441)
- Distinct exit codes from `CheckForIssues` to separate warnings-only and unused-only outcomes (#440)
- Improved lexer error messages for invalid escape sequences, including the offending sequence

### Fixed

- Missing nested Apex type diagnostics now clarify when the outer type exists but the referenced nested type is not declared (#149)
- Stabilized diagnostic column spans for missing type-reference and duplicate visibility diagnostics, avoiding context-dependent diff churn (#487)
- Nested subclasses now resolve unqualified names to accessible enclosing static fields before inherited private superclass fields, avoiding false `Field is not visible` diagnostics (#488)
- Removed use of the deprecated Apex parser `CaseInsensitiveInputStream` from JVM parsing (#489)
- Private and protected overloaded methods called with ghosted-type arguments no longer report false `Method is not visible` diagnostics (#484)
- Nested classes extending an externally nested base no longer resolve unqualified static field names through the base class's enclosing type, avoiding false `Field is not visible` diagnostics (#482)
- Unused method/field/type warnings are now recomputed for cache-loaded classes instead of replaying the cached result, so they reflect actual usage in the current workspace rather than a stale whole-program result captured when the cache was written (#477)
- Private and protected field/method accesses from unrelated classes are now reported as visibility errors (#474)
- SOQL queries using deprecated `WITH SECURITY_ENFORCED` now report a warning recommending `WITH USER_MODE` (#466)
- Private `@TestVisible` methods, fields, and constructors are now only visible from `@IsTest` callers, matching Salesforce visibility rules for non-test and `@IntegrationTest` code (#471)
- `@IntegrationTest` classes no longer reject ordinary helper members, and calls to `@IntegrationTest` methods from non-integration contexts are reported as warnings instead of deploy-blocking errors (#470)
- Unused warnings for public static methods now call out their static nature and explain how to document intentional external entry points (#406)
- Unused warnings for virtual/override method hierarchies now include context when all related overrides are unused (#403)
- Global interface methods now inherit their containing interface visibility, preventing valid implementations from being incorrectly flagged as unused (#405)
- Verbose parser diagnostics at end-of-file now report `Unexpected end of input` while preserving concise expected-token messages (#457)
- Cascading syntax errors after an unclosed method body are now suppressed (#422)
- Static methods on inner classes are now properly validated and flagged (@metalshark)
- Public/global methods implementing interfaces from external namespaces are no longer incorrectly flagged as unused (#401)
- Methods invoked only from triggers are no longer flagged as unused
- Test class discovery now follows interface use relationships, so test classes referenced via interfaces are correctly included
- Outline parser column offsets aligned with outline-parser 2.0 0-based half-open columns, removing off-by-one diagnostics
- Outline parser validation failures now retry via an ANTLR fallback to preserve diagnostics

### Changed

- Upgraded platform types to Salesforce Summer '26 via standard-types and sobject-types 67.0.0
- Removed the ANTLR-first parsing mode; OutlineParser is now the sole parser path. The `--antlr` / ANTLR parser option is deprecated and a no-op (#433)
- Upgraded to apex-parser 5.1.0 and the antlr4 4.13 runtime
- Slimmed the JS module surface to the published apex-ls facades
- Removed JS-portability shims `CodeParser.toScala(value)` and `CodeParser.getText(...)` from the CST construction layer; call sites now use `Option(...)` directly (#449)
- Replaced cascading `Option(...).orElse(...)` chains in `Literal.construct` and `ClassBodyDeclaration.construct` with extractor-based pattern matching (#449)

### Deprecated

- The npm distribution (`@apexdevtools/apex-ls`) is no longer published by default and is planned for removal; the JVM artifact on Maven Central is the supported distribution. Contact the maintainers if you still require an npm build.

### Removed

- MCP server support and packaging (#454)
- v1 ForceIgnore implementation (V2 has been the default since 6.0.0)

### Security

- Upgraded the JS runtime's `@xmldom/xmldom` dependency from 0.7.9 to 0.8.13, clearing several XML serialization-injection and denial-of-service advisories

## [6.0.2] - 2025-11-25

### Fixed

- Loop variables used only in iteration control (condition/increment) are no longer incorrectly flagged as unused (#397)
- Variables used in ghosted type list initializers are no longer incorrectly flagged as unused (#398)

## [6.0.1] - 2025-10-21

- Functionally identical to 6.0.0, testing release process

## [6.0.0] - 2025-10-16

### Added

- CHANGELOG.md to track project changes (#375)
- @AuraEnabled method validation - ensures methods are public or global (#333)
- Test modifier validation for @IsTest and @TestSetup annotations (#333)
  - Classes must be annotated with @IsTest if methods are
  - @IsTest and testMethod methods must be static
- Library project support in sfdx-project.json (#363)
  - Suppresses unused warnings for public entities in library projects
  - Support for external metadata paths configuration
  - Plugin system refactoring to handle library-specific behavior
- Break/continue statement validation outside loops (#378)
- ForceIgnore version configuration in sfdx-project.json (#371)
- ForceIgnoreV2 with exact node-ignore 5.3.2 compatibility (#369)
  - Now the default ignore handler for improved pattern matching
- Interface method overload validation (#368)
- MCP (Model Context Protocol) server for AI tool integration (#356)
- npm wrapper package for MCP server deployment and related CI/test improvements (#379)

### Fixed

- Loop variable unused detection now correctly flags variables only used in for-loop conditions/increments (#330)
- Prevent validation map generation failures when trigger or class validation throws (#312)
- For loop iteration over getSObjects() method results now works correctly (#328)
- Improved forceIgnoreVersion validation and cleanup of legacy code
- Enhanced pattern matching optimization in ForceIgnoreV2

### Changed

- Refactored logger architecture for improved modularity, extensibility, and plugin support
- Updated to API v65 platform types

### Removed

- MDAPI workspace support (#366)
  - All projects now require sfdx-project.json configuration

## [5.10.0] - 2025-07-24

### Added

- SObject definition navigation support
- API v64 platform type updates

### Fixed

- SObject map assignment validation errors (#340)
- SuppressWarnings('Unused') annotation now properly applies to local variables (#353)
- Unused warnings for local variables used in for loops (#350)
- Missing toString method implementation for custom enums (#349)

### Changed

- Improved generic parameter assignability checking
- Enhanced performance of package type finding
- Updated to use lazy val for class metadata hashing
- Improved reference handling for type references, fields, properties, and enum constants

## [5.9.0] - 2025-03-13

### Added

- Parent field support for related SObject types in special tracking objects

### Fixed

- Ghosted SObject type handling in schema and describe results (#315)
- References to ghosted types on schema fields
- Platform type compatibility issues

### Changed

- Updated to API v63 platform types
- Updated Scala and plugin versions
- Fixed security vulnerabilities in cross-spawn dependency

## [5.8.0] - 2025-01-23

### Added

- Refresh listener functionality to org API

### Fixed

- High priority refresh requests getting lost in indexer queue
- Single high priority requests not flushing to cache properly

### Changed

- Improved completion handling of visibility modifiers

## [5.7.0] - 2024-12-13

### Added

- Enhanced validation failure logging with Apex code context (#281)
- Custom Type Declaration cache for improved schema search performance
- Performance improvements for type finding and EncodedName construction

### Fixed

- Declaration cache removal issues
- Over-size limits handling for Decimal, Long, and Integer types

### Changed

- Centralized validate exception logging in TypeDeclaration
- Improved super class and interface declaration caching
- Enhanced type finding performance optimizations

## [5.6.1] - 2024-11-28

### Fixed

- Missing toString default method for enum types
- Updated platform types to API version 62.0.1

## [5.6.0] - 2024-11-28

### Added

- Method override change detection for v61 API updates (#285)
- Enhanced warnings for GACK scenarios and ineffective overrides  
- Support for sobject type references in switch statements
- Missing EventUuid standard field for platform events

### Fixed

- Non-deterministic metadata file validation errors
- Method visibility handling corrections
- Private method override behavior adapted for v61 changes

### Changed

- Converted private method override errors to warnings
- Refactored MethodMap for better performance
- Updated to apex-parser 4.3.1
- Enhanced method visibility validation rules

## [5.5.0] - 2024-09-19

### Added

- Warning notifications for reserved method names
- Enhanced completion handling for field/variable declarations
- Updated to apex-parser 4.2.0 with new language features

### Changed

- Updated build pipelines to use Node.js 20
- Fixed security vulnerabilities in package dependencies
- Improved completion support for various contexts

## [5.4.0] - 2024-08-12

### Added

- Cache directory override option for CLI tools
- Reserved identifier validation for method names and formal parameters
- Protection against empty cache paths

### Fixed

- While statement creation when conditions exist
- Method name identifier verification
- Formal parameter identifier validation

### Changed

- Enhanced CLI with cache directory configuration options

## [5.3.0] - 2024-07-01

### Changed

- Updated GitHub Actions build configurations
- Enhanced publish actions with base64 secret handling
- Updated platform API types to latest versions

## [5.2.0] - 2024-04-24

### Added

- Updated to apex-parser 4.0 for trigger parsing corrections (#269)
- Enhanced CST construction improvements

### Changed

- Corrected import handling and CST construction
- Updated platform types and dependencies

## [5.1.0] - 2024-03-25

### Added

- Null coalesce operator support (#264)
- Updated platform APIs to latest version (#267)

### Fixed

- Custom settings missing static methods (#266)

### Changed

- Enhanced platform API compatibility
- Improved language feature support with parser updates

---

*For older changes, please refer to the git commit history or GitHub releases.*
