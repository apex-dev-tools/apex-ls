# Apex Language Server

The Apex Language Server library provides a collection of tools to aid development of Salesforce Apex projects. Check for errors, find types, suggest code completions and more.

## Getting Started

### Installation

Releases are available from [Maven Central](https://central.sonatype.com/), included as a default resolver in maven and sbt.

Scala:

  ```scala
  project.settings(
    // Replace %% with %%% to use ScalaJS build
    libraryDependencies += "io.github.apex-dev-tools" %% "apex-ls" % "X.X.X"
  )
  ```

Maven:

  ```xml
  <!-- In <dependencies/> -->
  <dependency>
    <groupId>io.github.apex-dev-tools</groupId>
    <artifactId>apex-ls</artifactId>
    <version>X.X.X</version>
  </dependency>
  ```

### Usage

The library can be consumed in JVM and ScalaJS projects, however the features available to each differ. See the JavaDoc for more details on the API. <!-- TODO link to hosted javadoc -->
On the JVM, open a workspace in-process with `com.nawforce.apexlink.api.Org.newOrg`. To use apex-ls
from another process, run the `Batch` commands described below.
XML API consumers can also see [XML Element Locations](doc/XML_Element_Locations.md) for the
source-range and coordinate contract.
The [Location Ranges](doc/Location_Ranges.md) guide documents named point, whole-line, and span
factories plus source extraction and sentinel clamping.

The jar is also executable without a client via the commands, `CheckForIssues` and `DependencyReport`:

  ```sh
  # Assuming dep jars are in the same directory
  java -cp "apex-ls*.jar" io.github.apexdevtools.apexls.<CommandName> [args]
  ```

JVM batch integrations should use the versioned dispatcher instead:

  ```sh
  java -cp "<apex-ls distribution>/*" io.github.apexdevtools.apexls.Batch <command> [options]
  ```

The dispatcher writes exactly one UTF-8 JSON response to stdout. Its shared options are
`--workspace <path>`, `--cache-dir <path>`, `--no-cache`, and `--log-level <level>`, one of
`none` (default), `info`, `debug` or `trace`. Available commands are `ping`,
`dependency-report`, `dependency-counts`, `dependency-bombs`, and `test-classes`.
`dependency-counts` additionally
accepts `--scope <directory>` (workspace-relative or absolute within the workspace) and
`--exclude-tests`; `dependency-bombs` accepts a non-negative `--count <n>` that defaults to 20.
`test-classes` accepts `--mode impacted` with one or more repeatable `--path <path>` arguments, or
`--mode all` with optional repeatable paths. Paths may be absolute or workspace-relative. Paths can
also be read from a UTF-8 file with `--paths-file <file>`, one per line, blank lines ignored; its
entries are added to any `--path` arguments, avoiding command-line length limits for large
selections.
`dependency-report` and `dependency-bombs` name each type by its qualified type name (`name`) and
report its `namespace` (or `null`) alongside. Report nodes also carry `extendingIdentifiers`,
`implementingIdentifiers` and `usingIdentifiers`, arrays of `{name, namespace}` in the same order as
the `extending`, `implementing` and `using` name arrays.
Exit status `0` indicates success, `1` indicates an invalid command, argument, or request scope, and
`3` indicates a workspace, analysis, serialization, or unexpected internal failure. Logs and
exception details are written to stderr. Stable error codes are `INVALID_ARGUMENT`,
`UNKNOWN_COMMAND`, `INVALID_SCOPE`, `WORKSPACE_LOAD_FAILED`, `ANALYSIS_FAILED`,
`SERIALIZATION_FAILED`, and `INTERNAL_ERROR`.

Every response uses protocol version 1 and has the same envelope:

  ```json
  {
    "protocolVersion": 1,
    "command": "ping",
    "ok": true,
    "result": {},
    "error": null
  }
  ```

The following arguments are available:

| Argument             | Description                                                                                        | Supported Commands |
|----------------------|----------------------------------------------------------------------------------------------------|--------------------|
| `--format` / `-f`    | Output format: `text (default) \| json \| pmd`                                                     | All                |
| `--logging` / `-l`   | Text output logging level: `none (default) \| info \| debug`                                       | All                |
| `--nocache` / `-n`   | Do not load from or write to an existing apex-ls cache.                                            | All                |
| `--cache-dir` / `-c` | Cache directory path, defaults to `APEXLINK_CACHE_DIR` env or `$HOME/.apexlink_cache`.             | All                |
| `--workspace` / `-w` | Workspace directory path, defaults to current directory. Must contain an `sfdx-project.json` file. | All                |
| `--detail` / `-d`    | Detail level: `errors (default) \| warnings \| errors-and-unused \| unused`                        | CheckForIssues     |

`CheckForIssues` detail levels select ordinary warnings and unused findings independently; errors are
always reported.

| Detail level        | Reports                                        |
|---------------------|------------------------------------------------|
| `errors` (default)  | Errors                                         |
| `warnings`          | Errors and ordinary warnings                   |
| `errors-and-unused` | Errors and unused findings                     |
| `unused`            | Errors, ordinary warnings and unused findings  |

Unused analysis only runs for `errors-and-unused` and `unused`. The text, JSON and PMD reports and
the process exit status are all derived from the same selected set of issues. Exit status `0`
indicates nothing was reported, `1` an invalid argument, `3` an unexpected failure, `4` errors were
reported, `5` ordinary warnings only, `6` unused findings only, and `7` both ordinary warnings and
unused findings.

See [Diagnostic IDs](doc/Diagnostic_IDs.md) for the stable identifiers surfaced by these reports.

## Configuration

### sfdx-project.json Options

The Apex Language Server can be configured through the `sfdx-project.json` file. There are two supported configuration styles:

See [Differences From Salesforce Behaviour](doc/SalesforceDifferences.md) for details of how package directories are processed.

#### Recommended: Namespaced Configuration

The recommended approach is to configure apex-ls settings under the `plugins.apex-ls` section:

```json
{
  "packageDirectories": [...],
  "namespace": "...",
  "plugins": {
    "apex-ls": {
      "dependencies": [...],
      "additionalNamespaces": [...],
      "unpackagedMetadata": [...],
      "externalMetadata": [...],
      "library": true,
      "maxDependencyCount": 10,
      "dependencyCountAliases": {
        "low": 10,
        "med": 50,
        "high": 100,
        "group": {
          "name": 23
        }
      },
      "exclude": [
        {"path": "generated/**"},
        {"severity": "Warning"},
        {"path": "legacy/**", "id": "missing-type"}
      ]
    }
  }
}
```

#### Legacy Configuration (Backward Compatible)

For backward compatibility, the legacy configuration style is still supported:

```json
{
  "packageDirectories": [...],
  "namespace": "...",
  "plugins": {
    "dependencies": [...],
    "additionalNamespaces": [...],
    "unpackagedMetadata": [...],
    "externalMetadata": [...],
    "library": true,
    "maxDependencyCount": 10
  }
}
```

**Configuration Precedence**: When both styles are present, the namespaced `plugins.apex-ls` configuration takes precedence over the legacy `plugins` configuration.

#### Available Options

| Option              | Values        | Default | Description                                                                                    |
|---------------------|---------------|---------|------------------------------------------------------------------------------------------------|
| `dependencies`      | Array         | `[]`    | List of package dependencies for the project. |
| `additionalNamespaces` | Array      | `[]`    | Additional namespaces to include in analysis. |
| `unpackagedMetadata` | Array        | `[]`    | Unpackaged metadata directories to include. |
| `externalMetadata`  | Array         | `[]`    | External metadata directories to include in analysis. |
| `library`           | Boolean       | `false` | Whether this project should be treated as a library. |
| `maxDependencyCount` | Integer      | None    | Maximum number of dependencies allowed. |
| `dependencyCountAliases` | Object    | `{}`    | Named aliases for `maxDependencyCount` values, referenced from the `//MaxDependencyCount(name)` comment. Nested objects create dotted keys, e.g. `group.name`. |
| `exclude`           | Array         | `[]`    | Diagnostic reporting exclusions selected by project-relative path, severity, and/or diagnostic ID. |

`.forceignore` files are always evaluated with node-ignore 5.3.2 compatible matching. The former `forceIgnoreVersion` option no longer has any effect and can be removed; if it is still present, its value must be a string.

The `options` section supports additional configuration options that may be added in future releases.

##### `dependencyCountAliases`

Repeating `// MaxDependencyCount(number)` across many files is a maintenance burden, especially when the limit needs to change project-wide. `dependencyCountAliases` lets you define named presets (optionally grouped in nested objects) that the `//MaxDependencyCount(...)` comment can reference by name instead of by number:

```json
"dependencyCountAliases": {
  "low": 10,
  "med": 50,
  "high": 100,
  "group": {
    "name": 23
  }
}
```

```apex
// MaxDependencyCount(med)
public class MyClass {}

// MaxDependencyCount(group.name)
public class MyOtherClass {}
```

Plain numbers, e.g. `// MaxDependencyCount(50)`, are still supported for one-off cases. If a referenced name is not found in `dependencyCountAliases`, an error is reported.

##### `exclude`

Each exclusion is an object containing one or more selectors. Selectors in the same object are
combined with AND; objects in the array are combined with OR:

```json
"exclude": [
  {"path": "generated/**"},
  {"severity": "Warning"},
  {"path": "legacy/**", "severity": "Missing", "id": "missing-type"}
]
```

`path` is a single `.forceignore`/node-ignore pattern evaluated relative to the project root.
`severity` is one of `Syntax`, `Error`, `Missing`, `Warning`, or `Unused`. `id` is an exact
diagnostic ID; see [Diagnostic IDs](doc/Diagnostic_IDs.md). Existing source-level
`@SuppressWarnings` handling runs before these reporting exclusions, and an exclusion cannot
restore a source-suppressed diagnostic.

Excluded diagnostics are omitted from the `Org` API and all `CheckForIssues` formats.
They do not contribute to the CLI exit status, which is derived from the remaining report, but
remain in the internal error state so exclusions cannot make an invalid workspace valid
or bypass structural validation. Reporting policies use the filtered set, so an excluded error no
longer suppresses unused diagnostics on the same type. The legacy `plugins.exclude` location
follows the same compatibility and precedence rules described above.

### Environment Variables

| Variable                        | Description                                                                                                                                                                                             |
|---------------------------------|---------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------|
| `APEXLINK_CACHE_DIR`            | Cache directory path, defaults to `$HOME/.apexlink_cache`. The `--cache-dir` option takes precedence.                                                                                                   |
| `APEXLS_BLOCK_PREFETCH_THREADS` | JVM threads used to parse method bodies ahead of validation during a load. Use `0` to disable, `2` for two threads, or `4` (the default). Prefetching speeds up cold loads and increases peak memory. |

`APEXLS_BLOCK_PREFETCH_THREADS` sets the starting value for every JVM entry point, including
`Batch` and `CheckForIssues`. An unset or empty variable uses the default. An invalid value
is logged at info level and disables prefetching. A thread count set through the API or the
`benchmark-load` `--block-prefetch-threads` option takes precedence.

## Development

### Building

The build is a cross project for JS and JVM; SBT commands are aggregated, but can also be executed separately with `sbt apexlsJVM/[cmd]` or `sbt apexlsJS/[cmd]`.

Available build commands:

- `sbt build` - Creates packaged jar or js bundle for testing and release.
- `sbt apexlsJS/Dev/build` - Creates fast optimised js bundle for debugging.
- `sbt pack` / `sbt "pack [version]"` - Do a local published release of the most recent tag or given value.
  - **WARNING:** This can override the remote releases, clear your `~/.ivy2/local` directory to revert.
- `sbt test` - Execute full test run.
- `sbt clean` - Removes most build files and artifacts.
- `sbt scalafmtAll` - Reformat code files using scalafmt

### Testing

In addition to the regular automated tests, we system test against a number of sample projects collected in the [apex-samples](https://github.com/apex-dev-tools/apex-samples) repository. Follow the README instructions in apex-samples to checkout the submodules. To run the tests:

  ```sh
  # Set SAMPLES env var to samples repo location
  export SAMPLES=<abs path to apex-samples>

  # Exec test script
  cd js/npm
  npm run test-samples
  ```

System test failures relating to the snapshots may highlight regressions. Though if an error is expected or the samples have changed, instead use `npm run test-snapshot` to update the snapshots, then commit the changes.

The tag version of apex-samples used by builds is set in the [build file](.github/workflows/Build.yml).

### Release

Releases are automated via workflow on publishing a release. Create a `v` prefixed tag at the same time on the commit to be released (e.g. `v1.0.0`).

Snapshot releases can also be created at any time by executing the `Publish` workflow on a branch. The versioning will be in the format `X.X.X+Y-yyyy-SNAPSHOT`; the latest tag followed by recent commit info.

### Updating To New API Version

See [doc page](doc/API_Updates.md).

## License

The source code forked from [apex-link](https://github.com/nawforce/apex-link) & [pkgforce](https://github.com/nawforce/pkgforce) uses a 3-clause BSD licence. Additional contributions:

- The antlr4c3 CodeCompletionCore.java has been embedded under a MIT licence.
