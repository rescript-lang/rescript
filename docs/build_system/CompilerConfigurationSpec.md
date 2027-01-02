## ReScript build configuration

This document lists configuration fields recognized by the build system and whether
their behavior is implemented. The public schema is maintained in the
[ReScript manual](https://rescript-lang.org/docs/manual/build-configuration-schema/).
Compatibility fields can remain implemented here after they stop being
recommended for new projects.

| Parameter             | JSON type               | Remark                                                      | Implemented? |
| --------------------- | ----------------------- | ----------------------------------------------------------- | :----------: |
| name                  | string                  |                                                             |     [x]      |
| namespace             | boolean                 |                                                             |     [x]      |
| namespace             | string                  |                                                             |     [x]      |
| namespace-entry       | string                  | Entry module of the namespace; requires `namespace`         |     [x]      |
| sources               | string                  |                                                             |     [x]      |
| sources               | array of string         |                                                             |     [x]      |
| sources               | Source                  |                                                             |     [x]      |
| sources               | array of Source         |                                                             |     [x]      |
| ignored-dirs          | array of string         |                                                             |     [_]      |
| dependencies          | array of string         |                                                             |     [x]      |
| dependencies          | array of Dependency     | See [Features.md](./Features.md). Build system extension.   |     [x]      |
| dev-dependencies      | array of string         |                                                             |     [x]      |
| dev-dependencies      | array of Dependency     | See [Features.md](./Features.md). Build system extension.   |     [x]      |
| features              | map of string to array  | See [Features.md](./Features.md). Build system extension.   |     [x]      |
| module-variants       | array of string         | Recognized module filename suffixes.                        |     [x]      |
| allowed-dependents    | array of string         | Packages that may depend on this one; default: any          |     [x]      |
| generators            | array of Rule-Generator |                                                             |     [_]      |
| cut-generators        | boolean                 |                                                             |     [_]      |
| jsx                   | JSX                     |                                                             |     [x]      |
| gentypeconfig         | Gentype                 |                                                             |     [x]      |
| compiler-flags        | array of string         |                                                             |     [x]      |
| warnings              | Warnings                |                                                             |     [x]      |
| ppx-flags             | array of string         |                                                             |     [x]      |
| pp-flags              | array of string         |                                                             |     [_]      |
| js-post-build         | Js-Post-Build           | Path respects `in-source` setting; stdout/stderr are logged |     [x]      |
| package-specs         | array of Module-Format  |                                                             |     [_]      |
| package-specs         | Package-Spec            |                                                             |     [x]      |
| package-specs         | array of Package-Spec   |                                                             |     [x]      |
| entries               | array of Target-Item    |                                                             |     [_]      |
| bs-external-includes  | array of string         |                                                             |     [_]      |
| sourceMap             | false                   |                                                             |     [x]      |
| sourceMap             | Source-Map              |                                                             |     [x]      |
| suffix                | Suffix                  |                                                             |     [x]      |
| reanalyze             | Reanalyze               | Reanalyze config; ignored by the build system               |     [x]      |
| experimental-features | ExperimentalFeatures    |                                                             |     [x]      |
| editor                | object                  | VS Code tooling only; ignored by the build system           |     [x]      |

### Source

| Parameter        | JSON type                | Remark                                                  | Implemented? |
| ---------------- | ------------------------ | ------------------------------------------------------- | :----------: |
| dir              | string                   |                                                         |     [x]      |
| type             | "dev"                    |                                                         |     [x]      |
| feature          | string                   | See [Features.md](./Features.md). Build system extension. |     [x]      |
| files            | array of string          |        |     [_]      |
| files            | File-Object              |        |     [_]      |
| generators       | array of Build-Generator |        |     [_]      |
| public           | "all"                    |        |     [_]      |
| public           | array of string          |        |     [_]      |
| resources        | array of string          |        |     [_]      |
| subdirs          | boolean                  |        |     [x]      |
| subdirs          | string                   |        |     [_]      |
| subdirs          | array of string          |        |     [x]      |
| subdirs          | Source                   |        |     [_]      |
| subdirs          | array of Source          |        |     [x]      |
| group            | string                   |        |     [_]      |
| group            | Group                    |        |     [_]      |
| internal-depends | array of string          |        |     [_]      |

### File-Object

| Parameter | JSON type       | Remark | Implemented? |
| --------- | --------------- | ------ | :----------: |
| slow-re   | string          |        |     [_]      |
| excludes  | array of string |        |     [_]      |

### Build-Generator

| Parameter | JSON type       | Remark | Implemented? |
| --------- | --------------- | ------ | :----------: |
| name      | string          |        |     [_]      |
| edge      | array of string |        |     [_]      |

### Rule-Generator

| Parameter | JSON type | Remark | Implemented? |
| --------- | --------- | ------ | :----------: |
| name      | string    |        |     [_]      |
| command   | string    |        |     [_]      |

### JSX

| Parameter       | JSON type       | Remark | Implemented? |
| --------------- | --------------- | ------ | :----------: |
| version         | JSX-Version     |        |     [x]      |
| module          | string          | "react" or the path of another JSX module, such as "MyLib.Jsx" |     [x]      |
| elements        | string          | The module that defines the host elements, such as `<div>` |     [x]      |
| preserve        | boolean         | Keep the JSX in the output; with React, it requires `version` |     [x]      |

### JSX-Version

enum: 4

### Gentype

| Parameter              | JSON type                      | Remark                                                | Implemented? |
| ---------------------- | ------------------------------ | ----------------------------------------------------- | :----------: |
| module                 | "esmodule" \| "commonjs"       | From a single `package-specs` object, else "esmodule" |     [x]      |
| moduleResolution       | "node" \| "node16" \| "bundler" | As in tsconfig.json; default: "node"                  |     [x]      |
| exportInterfaces       | boolean                        | Default: false                                        |     [x]      |
| generatedFileExtension | string                         | Default: ".gen.tsx"                                   |     [x]      |
| shims                  | map of string to string        | ReScript module to TypeScript module                  |     [x]      |
| shims                  | array of string                | The same, written as "From=To"                        |     [x]      |
| debug                  | map of string to boolean       | Debug output, such as "all" or "translation"          |     [x]      |

### Source-Map

| Parameter      | JSON type                        | Remark                                          | Implemented? |
| -------------- | -------------------------------- | ----------------------------------------------- | :----------: |
| enabled        | "dev" \| "always"                | Required; "dev" means only in watch mode        |     [x]      |
| mode           | "linked" \| "inline" \| "hidden" | Required                                        |     [x]      |
| sourcesContent | boolean                          | Include the ReScript source; default: false     |     [x]      |
| sourceRoot     | string                           |                                                 |     [x]      |

### Reanalyze

| Parameter  | JSON type                   | Remark | Implemented? |
| ---------- | --------------------------- | ------ | :----------: |
| analysis   | array of Reanalyze-Analysis |        |     [x]      |
| suppress   | array of string             |        |     [x]      |
| unsuppress | array of string             |        |     [x]      |
| transitive | boolean                     |        |     [x]      |

### Reanalyze-Analysis

enum: "all" | "dce" | "exception" | "termination"

### ExperimentalFeatures

An object of feature flags to enable experimental compiler behavior. Only supported by the build system.

- Keys: feature identifiers (PascalCase)
- Values: boolean (true to enable)

Currently supported features:

- LetUnwrap: Enable `let?` syntax.

### Warnings

| Parameter | JSON type | Remark | Implemented? |
| --------- | --------- | ------ | :----------: |
| number    | string    |        |     [x]      |
| error     | boolean   |        |     [x]      |
| error     | string    |        |     [x]      |

### Js-Post-Build

| Parameter | JSON type | Remark                            | Implemented? |
| --------- | --------- | --------------------------------- | :----------: |
| cmd       | string    | Receives absolute path to JS file |     [x]      |

The path passed to the command respects the `in-source` setting:

- `in-source: true` → path next to the source file (e.g., `src/Foo.js`)
- `in-source: false` → path in `lib/<module>/` directory (e.g., `lib/es6/src/Foo.mjs`)

The command runs in the root of the package whose `rescript.json` defines it, also when `rescript` is started elsewhere.

stdout and stderr from the command are logged.

### Package-Spec

| Parameter | JSON type     | Remark | Implemented? |
| --------- | ------------- | ------ | :----------: |
| module    | Module-Format |        |     [x]      |
| in-source | boolean       |        |     [x]      |
| suffix    | Suffix        |        |     [x]      |

### Module-Format

enum: "esmodule" | "commonjs"

default: "esmodule"

### Suffix

A string such as ".js", ".mjs", ".cjs", ".jsx" or ".res.js". Default: ".js"

### Target-Item

Not really usable by ReScript, likely to be removed.

| Parameter | JSON type        | Remark | Implemented? |
| --------- | ---------------- | ------ | :----------: |
| kind      | Target-Item-Kind |        |     [_]      |
| main      | string           |        |     [_]      |

### Target-Item-Kind

enum: "native" | "bytecode" | "js"

### Group

What is this even for? The spec says it is not even implemented in ReScript. Likely to be removed.

| Parameter | JSON type | Remark | Implemented? |
| --------- | --------- | ------ | :----------: |
| name      | string    |        |     [_]      |
| hierarchy | boolean   |        |     [_]      |
