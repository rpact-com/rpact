# Instructions for Coding Agents

## Required Windows preflight check

On Windows, at the beginning of the first task, before making changes or
running development, build, or test workflows, compare the current
environment with the last successful preflight check stored in
`_dev/windows-preflight.json` relative to the repository root. This is a
local cache: do not commit it or include it in the built package (`_dev`
is already excluded from both).

- Always obtain the active R installation’s `R.version.string` and
  [`R.home()`](https://rdrr.io/r/base/Rhome.html) from the R
  installation actually used by the current session or task. Do not
  infer them from another installed R executable.
- Obtain a system ID consisting of the computer name and the Windows
  version, including its build and update revision. For example, use
  `$env:COMPUTERNAME` and `DisplayVersion`, `CurrentBuildNumber`, and
  `UBR` from `HKLM:\SOFTWARE\Microsoft\Windows NT\CurrentVersion` in
  PowerShell.
- Read the cache and compare `rVersion`, `rHome`, and `systemId` with
  these current values. If all values match and `status` is `passed`,
  reuse the successful result and skip the full Rtools compatibility and
  compilation checks. Do not repeat those checks merely because a new
  task or session starts.
- Run the full check below only if the cache is missing, unreadable,
  incomplete, or not marked `passed`, or if the R version, R
  installation path, or system ID has changed. A changed R version
  always requires a new full check.
- If the current environment cannot be identified, stop and explain what
  could not be verified; do not reuse an unverifiable cached result.

For a required full check:

- Identify the R installation actually used by the current session or
  task. Obtain its full version from `R.version.string` and its
  installation path from [`R.home()`](https://rdrr.io/r/base/Rhome.html)
  using that same R installation. Do not infer the active version from
  another installed R executable.
- Determine the Rtools release required for that R version using the
  official Rtools compatibility guidance. Do not assume that the newest
  installed Rtools release is compatible.
- Verify that the matching Rtools installation is usable by that R
  session, including its build tools and C/C++ compilers. Use a
  toolchain diagnostic that verifies compilation with the active R
  installation; finding an installation directory alone is not
  sufficient.
- If matching Rtools is missing, incompatible, or unusable, stop the
  task and notify the user. The message must state the active R version
  and installation path, the expected Rtools release, and the reason the
  check failed. Ask the user to install or configure the matching Rtools
  and make it accessible to the active R installation before work
  resumes.
- If compatibility or usability cannot be established, stop and explain
  what could not be verified rather than proceeding with an unverified
  toolchain.

After the full check succeeds, create `_dev` if needed and write the
JSON cache with `status = "passed"`, `rVersion`, `rHome`, `systemId`,
the verified `rtoolsRelease`, `rtoolsHome`, and `checkedAt` (an ISO 8601
UTC timestamp). Use the values actually verified, and replace the cache
only after all required checks succeed. On failure, invalidate any
existing successful cache by setting `status = "failed"`; never record
an unsuccessful or unverified check as passed. If saving the cache
fails, report that limitation; the next task must perform the full check
again. If a later build reveals a toolchain failure, invalidate the
cache so that the next task checks the toolchain again.

## Agent working files and directories

Agents such as Codex must store all task-specific working files and
directories under `_dev/agents/`, relative to the rpact repository root.
Create this directory if it does not yet exist, before writing any
working files.

Use descriptive task-specific subdirectories there for scratch scripts,
exploratory checks, temporary test fixtures, logs, test output,
temporary package libraries, and other intermediate artifacts. Do not
create new agent working files directly in `_dev/` or elsewhere in the
repository.

This rule concerns temporary working artifacts. Maintained source files,
documentation, and permanent regression tests belong in their prescribed
locations; follow `rpact.tests/AGENTS.md` for rpact tests. The Windows
preflight cache retains its explicitly required path,
`_dev/windows-preflight.json`.

## Task-specific guidance

Read and follow the applicable instruction files before starting work.
If a task spans multiple categories, apply all relevant files:

- **Bug fixing or refactoring:** Read
  [.github/agents/rpact_bugfix_refactor.agent.md](https://docs.rpact.org/main/agents/rpact_bugfix_refactor.agent.md).
- **General development:** Read
  [.github/agents/rpact_general.agent.md](https://docs.rpact.org/main/agents/rpact_general.agent.md).
- **Creating unit tests or improving test coverage:** Read
  [.github/agents/rpact_testcoverage.agent.md](https://docs.rpact.org/main/agents/rpact_testcoverage.agent.md)
  and the authoritative test instructions in the resolved
  `rpact.tests/AGENTS.md` (for a sibling checkout, see
  [../rpact.tests/AGENTS.md](https://docs.rpact.org/rpact.tests/AGENTS.md)).
  Locate that package using configured projects or workspace folders; do
  not assume a machine-specific path. Before creating, modifying,
  generating, or running rpact tests or test templates, follow that
  file, its referenced instructions, and applicable subdirectory
  instructions. If it cannot be located or accessed, ask for its path
  and workspace access before proceeding with tests.
- **Tasks involving GitHub:** Read
  [.github/agents/rpact_github.agent.md](https://docs.rpact.org/main/agents/rpact_github.agent.md).

## NEWS entries

**Only the latest version (the topmost version section) of `NEWS.md` may
be edited. All older version sections are immutable historical release
notes.** Never add, change, delete, move, reformat, or duplicate entries
in an older version, even if an entry appears incorrect or concerns the
same feature. Read older versions only to establish release history;
finding a matching entry there never authorizes editing it. Document
changes to previously released functionality exclusively in the latest
version.

Before editing, identify the exact boundaries of the topmost version
section: from the first version heading up to, but not including, the
next version heading. Restrict every insertion and replacement to that
range. Repeated subsection headings such as `## New features` are not
sufficient edit anchors; never use a file-wide replacement that could
affect older version sections. All instructions below to append, revise,
or extend entries apply only within this topmost version section.

Before adding or updating an entry in `NEWS.md`, review the existing
entries in the latest version and read earlier versions as historical
reference only. Classify the change relative to previously released
functionality, not merely relative to the last commit.

- Append new list entries at the bottom of the relevant subsection’s
  list within the latest version, never at the top. Keep existing
  entries in their current order; revise an existing entry in place when
  it covers the change.
- First determine whether the change introduces a genuinely new feature
  by checking whether that feature already appears in earlier NEWS
  entries. Function or class names alone do not establish that it is the
  same feature; compare the functionality described.
- Then check whether the latest version already contains an entry for
  the same topic or feature, especially under `## New features`. If a
  new feature is already described there, further development since the
  last commit is a refinement of that unreleased feature. Revise and,
  where needed, extend its existing entry to describe the resulting
  functionality. Do not add another standalone feature bullet for that
  refinement.
- Add a standalone entry under `## New features` only for a genuinely
  new feature that is not already covered by an entry in the latest
  version.
- For a bug fix or optimization, add an entry under
  `## Improvements, issues, and changes` only if it does not concern an
  unreleased new feature already listed under `## New features` in the
  latest version. Fixes and optimizations of such features belong in the
  existing feature entry, not in a separate improvements bullet. For
  changes to previously released functionality, use the latest version’s
  improvements subsection and revise an existing entry there if it
  already covers the same change. Never revise the entry in the version
  that originally introduced the functionality.

After editing `NEWS.md`, inspect the diff and verify that all older
version sections, starting with the second version heading, are
byte-for-byte unchanged from their pre-edit state. If the edit touched
that historical content, undo only those unintended changes before
completing the task, preserving any changes that were already present
before the task.

## Parameter applicability and visibility

In rpact, parameter applicability and visibility must always be
controlled exclusively through the existing parameter-type system. The
parameter type is the single source of truth, not a separate
output-specific visibility rule.

Before changing which parameters are displayed, inspect the
parameter-type methods in
[R/class_core_parameter_set.R](https://docs.rpact.org/main/R/class_core_parameter_set.R)
and comparable initialization and calculation code in
[R/class_design_plan.R](https://docs.rpact.org/main/R/class_design_plan.R)
and
[R/class_simulation_results.R](https://docs.rpact.org/main/R/class_simulation_results.R).
For example, single-group design plans mark `meanRatio` and
`allocationRatioPlanned` as `C_PARAM_NOT_APPLICABLE`, and survival
simulation result initialization marks dropout fields as not applicable
until their applicability is established.

- Mark a parameter that is not applicable or should not be displayed
  with
  `object$.setParameterType(parameterName, C_PARAM_NOT_APPLICABLE)`. For
  example:

  ``` r

  result$.setParameterType("dropoutObservationTime1", C_PARAM_NOT_APPLICABLE)
  ```

- Set the type where the object’s state is established: in
  initialization or calculation/update code that knows whether the
  parameter is applicable. When conditions change, set the appropriate
  type again. Do not blindly mark every calculated field as
  `C_PARAM_GENERATED` if some fields remain inapplicable.

- Retain a computed field’s value when it is needed for direct access or
  further calculations. Do not erase it, replace it with `NA`/`NULL`, or
  alter its format merely to suppress its display; set its parameter
  type instead.

- Print, summary, formatting, comparison and export code must consume
  the established types using existing methods such as
  `isNotApplicableParameter()`, `isGeneratedParameter()` and
  `.getGeneratedParameters()`. Do not change an object’s parameter types
  as a side effect of printing or formatting.

- Do not introduce parallel visibility flags, parameter-name lists or
  regular expressions that hide fields independently of their parameter
  types. Helpers and formatter early returns that bypass parameter types
  are violations, not patterns to copy. If such a rule is being changed,
  move its applicability decision into the object’s parameter-type
  assignment and remove the redundant output filter.

- Keep explicit display controls (such as preview limits) and existing
  export options (such as `includeAllParameters`) separate from
  applicability. They must not become a second mechanism for deciding
  whether a parameter applies.

- When changing applicability, verify both the assigned types and the
  affected output paths, including console and Markdown where supported.
  Check applicable and inapplicable cases, type transitions where
  supported, and continued direct access to retained values. Follow the
  repository’s test instructions.

## Required error handling in R code

All errors raised explicitly by rpact code under `R/` must use the
appropriate error helper from
[R/f_error_handling.R](https://docs.rpact.org/main/R/f_error_handling.R).
Direct calls to [`stop()`](https://rdrr.io/r/base/stop.html) (including
[`base::stop()`](https://rdrr.io/r/base/stop.html), rethrowing caught
conditions, and calls hidden behind aliases or new wrappers) are
prohibited. The only permitted direct call is the existing
`stop(condition)` in `.stopWithError()` in `R/f_error_handling.R`; keep
this as the single central error-signalling point. Existing violations
elsewhere are not examples to follow.

Before adding or changing an error path, read `R/f_error_handling.R` and
inspect comparable calls in the package, especially in
`R/f_core_assertions.R` and `R/class_design_optimal.R`. Reuse a suitable
existing assertion when it already performs the required validation and
supplies the appropriate error metadata. Otherwise, call the most
specific helper below rather than calling `.stopWithError()` or
`.createCondition()` directly.

| Helper | Use for |
|----|----|
| `stopMissingArgument()` | A required argument is absent. |
| `stopArgumentUnknown()` | An unknown or unsupported argument name. |
| `stopIllegalArgument()` | An invalid argument type, value, or option not covered by a more specific helper. |
| `stopArgumentOutOfRange()` | An argument value outside its allowed bounds. |
| `stopArgumentLengthOutOfBounds()` | An argument with an invalid length. |
| `stopIndexOutOfBounds()` | An invalid index. |
| `stopConflictingArguments()` | Mutually incompatible arguments or parameterizations. |
| `stopIncompleteArguments()` | A partially supplied set of arguments requiring companion parameters. |
| `stopIllegalDataInput()` | Invalid input data or inconsistent dataset contents. |
| `stopRuntimeIssue()` | An internal, execution, or computational failure rather than invalid user input. |

### Supply structured diagnostic information

A message alone is insufficient for new or revised error calls. These
helpers feed the configurable condition factories
(`rpact.error.factory.*`) and provide consistent exception prefixes,
codes, categories, and condition classes. Supply the diagnostic
information as **named helper arguments**, not just as text in the
message:

- Always specify `functionName`: the function or method whose validation
  or operation failed. In a reusable assertion, propagate the caller’s
  function name when its interface supports this; otherwise use the
  assertion’s name, following comparable existing calls.
- For argument or data errors, specify `parameter` (the relevant name or
  names) and `value` (the actual offending value). Preserve the value’s
  R type rather than converting it to display text. Do not evaluate a
  missing argument just to populate `value`; omit it or use `NULL` when
  no value exists.
- Specify `constraint` to describe the violated requirement. For
  dependent or conflicting inputs, also supply `relatedParameter` and
  `relatedValue`.
- Use the helper’s specific fields when applicable: `lowerBound` and
  `upperBound` for ranges or indices; `expectedLength` and
  `actualLength` for lengths; `index` for invalid indexing;
  `missingParameters` and `definedParameters` for incomplete argument
  sets. Describe open or closed bounds in `constraint` as well.
- Supply a stable, meaningful `diagnosticId` for the failure rule. Reuse
  an existing ID for the same rule; follow the existing dotted naming
  convention (for example, `validation.values_outside_interval`). Do not
  put runtime values, translated messages, or line numbers in an ID, or
  reuse an unrelated ID merely because the helper is the same.
- Add `context = list(...)` with named entries for useful additional
  facts not covered by the dedicated fields, such as the affected stage,
  object position, allowed choices, or computational operation. For
  runtime failures without an offending argument, supply the relevant
  operational context. Include only information available at the failure
  site; do not invent values or fill irrelevant fields with
  placeholders.
- Use only formal metadata arguments supported by the chosen helper. Its
  `...` arguments are concatenated into the message by
  `.getErrorMessage()`; arbitrary named entries in `...` do **not**
  become structured metadata. Put additional diagnostic fields in the
  named `context` list.

Keep the message clear and actionable, using the existing English
message style. The helpers add the exception prefix themselves. When
replacing an existing error, preserve its substantive explanation and
validation behavior unless the task requires a change. When handling a
caught error, include its useful explanation and context in the
appropriate helper call rather than rethrowing it with `stop(e)`.

For example, a length check following the pattern in
`R/class_design_optimal.R` should include both the actual inputs and
their lengths (the call belongs inside the failing validation branch):

``` r

stopArgumentLengthOutOfBounds(
    "Must provide exactly one weight in weightsLR per entry of thetaLR.",
    functionName = "getDesignOptimalConditionalError",
    parameter = "weightsLR",
    value = weightsLR,
    constraint = "one weight per thetaLR entry",
    relatedParameter = "thetaLR",
    relatedValue = thetaLR,
    expectedLength = length(thetaLR),
    actualLength = length(weightsLR),
    diagnosticId = "validation.weights_length_matches_effects"
)
```

The example ID illustrates the naming convention; check existing IDs
before assigning one. A choice validation can additionally use
`context = list(allowedValues = allowedValues)`, with the actual choices
from the validation branch, rather than embedding those choices only in
the message.

### Review before completing R code changes

- Inspect the diff for every new or modified error path: verify the
  helper’s semantics, message, and applicable structured fields.
- Search for direct calls, for example with
  `rg -n '\b(base::)?stop\s*\(' R -g '*.R'`, and review matches as code
  rather than counting documentation or comments. Confirm that the
  changes introduce no direct
  [`stop()`](https://rdrr.io/r/base/stop.html) calls and that any such
  calls in the error paths being changed are replaced with the
  appropriate enriched helpers. The target for the package is exactly
  one direct call, in `.stopWithError()`.
- For behavior changes, run relevant tests and verify the error category
  and metadata where applicable, following the test instructions in
  [rpact.tests/AGENTS.md](https://docs.rpact.org/rpact.tests/AGENTS.md).
  Do not assume metadata will be attached by the default `simpleError`
  fallback; inspect metadata through an appropriate configured condition
  factory when testing it.

## Required warning and message handling in R code

- Use the appropriate warning helper in
  [R/f_warning_handling.R](https://docs.rpact.org/main/R/f_warning_handling.R)
  for warnings issued by rpact. Supply meaningful diagnostic metadata
  where applicable. The only direct
  [`warning()`](https://rdrr.io/r/base/warning.html) call in package R
  code is the existing `base::warning(condition)` in
  `.warnWithContext()`.
- Use `.rpactMessage()` in
  [R/f_message_handling.R](https://docs.rpact.org/main/R/f_message_handling.R)
  for console notices and `.rpactStartupMessage()` for suppressible
  package startup notices. The corresponding base calls belong only in
  this file. Keep the shared console formatter responsible for automatic
  line wrapping.
- Review direct calls to
  [`warning()`](https://rdrr.io/r/base/warning.html),
  [`message()`](https://rdrr.io/r/base/message.html), and
  [`packageStartupMessage()`](https://rdrr.io/r/base/message.html) in
  executable package R code when changing these paths. User-facing code
  examples may demonstrate public base R functions.

## Braces in R conditionals

Always use curly braces for every `if`, `else if`, and `else` branch in
rpact R code, even when a branch contains only one statement or R would
allow the braces to be omitted. This also applies to early returns and
conditional expressions used in assignments. Put the branch body on
separate lines and indent it with four spaces; write `} else {` and
`} else if (...) {` on the same line.

For example, do not write:

``` r

if (!is.call(call)) return(FALSE)
```

Write:

``` r

if (!is.call(call)) {
    return(FALSE)
}
```

Apply the same rule to both branches of an
`if (...) { ... } else { ... }` statement. When adding or modifying
conditional logic, ensure every branch uses braces; existing unbraced
conditionals are not examples to follow.

## Braces in R loops

Always use curly braces for every `for`, `while`, and `repeat` loop,
even when its body contains only one statement. Put the opening brace on
the same line as the loop header, the body on separate lines indented
with four spaces, and the closing brace on its own line. Do not use
inline loop bodies.

For example:

``` r

for (parameter in names(limits)) {
    .assertComparisonLimit(limits[[parameter]], parameter, "summary.TrialComparison")
}
```

Apply this rule to nested loops as well. Existing unbraced loops are not
examples to follow.

## Header for new R source files

Every new `.R` file must begin with the complete header from
[.github/templates/r-source-header.txt](https://docs.rpact.org/main/.github/templates/r-source-header.txt).
Copy the template verbatim, preserving the `## |` comment style, and
leave a blank line between the header and the file’s code or Roxygen
documentation. Use this general header without adding a file-specific
title or copyright years. Preserve any required third-party copyright
and license notices in addition to the header; do not overwrite them or
apply incompatible licensing to third-party code. For generated `.R`
files, arrange for the generation workflow to include the header while
preserving required generator notices.

The template is a maintained development resource, not package R code.
Keep it under `.github/templates/`, outside `R/` and `inst/`. The
existing `.Rbuildignore` rules exclude `.github` and `AGENTS.md` from
the source package; retain these exclusions so the template and agent
instructions do not affect CRAN checks.

## R source formatting and syntax

Follow the established style in files such as
`R/class_core_parameter_set.R`, `R/class_dictionary.R`,
`R/f_core_utilities.R`, and `R/f_design_group_sequential.R` in the rpact
repository:

- Use four spaces per indentation level, never tabs.
- Use braced, multiline function bodies, including short functions, S3
  generics and methods, R6 methods, and anonymous functions. Put `{` on
  the same line as the end of the function signature and `}` on its own
  line.
- Prefer explicit `return(value)` in named functions and R6 methods that
  return a value, including early returns. Preserve intentional
  invisible returns with `return(invisible(value))`. Do not add
  artificial return values to functions whose purpose is a side effect.
- Use `<-` for assignments and `=` for named arguments and default
  argument values. Preserve `=` where R syntax requires it, such as R6
  member lists.
- Put spaces around assignment, comparison, and binary
  arithmetic/logical operators and around `=` in argument lists. Put a
  space after commas and after control-flow keywords: `if (...)`,
  `for (...)`, `while (...)`. Write function calls and declarations
  without a space before `(`: `length(x)` and `function(x)`.
- Do not put spaces just inside parentheses or brackets, or around `$`,
  `@`, `::`, or `:::`. Keep unary operators next to their operand, such
  as `!valid`.
- Write one statement per line; do not join statements with semicolons.
  Use blank lines between functions and between logical steps within a
  function. Keep related assignments together.
- Wrap long signatures and calls at argument boundaries. Indent
  continuation lines consistently with the surrounding code, and use one
  argument per line when that makes a long call easier to read. For
  multiline calls with a separate closing parenthesis, align it with the
  start of the call. Do not compress nested logic into a long
  single-line expression.
- Prefer double-quoted strings; use single quotes when they avoid
  escaping embedded double quotes. Write `TRUE` and `FALSE`, not `T` and
  `F`.
- Use descriptive `camelCase` names for variables, arguments, functions,
  and helpers. Avoid single-letter names for arguments and local
  variables. When assigning directly from an object or list, usually
  keep the field name, for example
  `informationRates <- design$informationRates`. Use a more specific
  name when it clarifies the value’s role or a transformation. Choose
  names and structure the code so that the control flow and calculations
  are usually understandable without comments. Use comments to explain
  domain-specific reasoning or numerical subtleties. Preserve
  established interfaces and conventions such as S3 method names, class
  names, `C_...` constants, and leading dots on internal rpact helpers;
  do not rename existing interfaces merely for style.

Apply these conventions to new or edited code. Avoid reformatting
unrelated legacy code, and preserve evaluation, visibility, and
numerical behavior. When reviewing generated code, check loops and
function bodies as well as conditionals; syntactically valid one-line
forms do not satisfy this style.

## Roxygen documentation formatting

When creating or updating Roxygen documentation, use the following
source-code format consistently, even when Roxygen could infer sections
from their order:

- Begin and end every documentation block with an empty Roxygen comment
  line (`#'`). Keep these separator lines free of trailing whitespace.
- Separate logical sections with an empty Roxygen comment line,
  including before `@return`, `@details`, `@examples`, and `@export`.
  Keep consecutive `@param` entries together as one parameter section.
- Always write an explicit `@title` tag on its own line, followed by the
  title on the next Roxygen line. Do not use an untagged first line as
  an implicit title.
- Always introduce a description with an explicit `@description` tag on
  its own line, followed by the description text on subsequent Roxygen
  lines. Do not rely on an untagged paragraph being interpreted as the
  description.
- Likewise, put section tags such as `@details` and `@examples` on their
  own lines above their content. Keep named tags and short entries such
  as `@param x ...`, `@rdname ...`, and `@return ...` inline as shown
  below; `@export` occupies its own line.
- Use actual Roxygen syntax in R source: do not add Markdown bold
  markers to tags or literal HTML entities such as `&#x20;` to represent
  blank lines.
- Write new or revised comments immediately above internal functions as
  Roxygen blocks using `#'`. Put `@noRd` as the final tag before the
  closing empty `#'` line. Preserve the existing Roxygen tags for public
  help topics.

For example:

``` r

#'
#' @title
#' Access Objects in a Trial Comparison
#'
#' @rdname extract.TrialComparison
#'
#' @description
#' Extracts a contained object by name or position.
#'
#' @param x A `TrialComparison`.
#' @param i A single object name or a positive integer position.
#' @param name An object name, supplied literally after `$`.
#' @param ... Further indices are not supported.
#' @param exact Whether character indices must match exactly, as for list `[[`.
#'   `$` always matches exactly.
#'
#' @return The contained object by reference, or NULL for an unknown name.
#'
#' @details
#' Duplicate names select the first occurrence. Numeric positions refer to the
#' stored object order. R6 members take precedence for `$`: `x$add` is the method
#' even when an object is named "add"; use `x[["add"]]` to select that object.
#' `[[` selects contained objects first and falls back to existing R6 members for
#' other character names. This also preserves existing internal field access.
#' These methods provide extraction; replacing collection entries is not supported.
#' Use [getComparison()] or `$add()` to build or extend the collection.
#'
#' @examples
#' comparison <- getComparison(fixed = getDesignFixed(),
#'     sequential = getDesignGroupSequential(kMax = 2))
#' identical(comparison$fixed, comparison[["fixed"]])
#' identical(comparison[[1]], comparison$fixed)
#'
#' @export
#'
```

## Documenting new R6 classes and additional fields

Whenever a new R6 class is introduced or an existing class gains fields,
complete the following documentation workflow as part of the same task.
Constructor documentation alone is not sufficient documentation of a
class and its fields.

1.  Inspect comparable classes, for example `R/class_time_accrual.R`,
    `R/class_time_piecewise_survival.R`, and
    `R/class_time_piecewise_survival_multigroup.R`. Give each new class
    its own Roxygen block immediately before its
    [`R6::R6Class()`](https://r6.r-lib.org/reference/R6Class.html)
    declaration, with `@name`, explicit `@title` and `@description`,
    field templates, and useful `@details` and `@seealso` entries.
    Follow the Roxygen formatting rules above. Use `@keywords internal`
    for internal class generators, following existing classes; do not
    export a class generator merely to document it. Explain how users
    obtain instances through the supported constructor functions.

2.  Inventory the public data fields of the affected class and its
    relevant base classes. Document all public data fields, including
    inherited fields needed to understand a specialized class. Update
    the base-class documentation when a shared field is added. Internal
    implementation members such as dot-prefixed fields are not
    automatically part of this inventory. Check actual field values and
    their use in the implementation before describing their types,
    dimensions, defaults, or statistical meaning.

3.  Maintain field descriptions centrally in
    `man-raw/class_field_descriptions.xlsx`, not directly in generated
    `man-roxygen/field_*.R` files or as duplicated inline `@field`
    prose. Inspect the workbook’s existing conventions and preserve
    unrelated sheets, values, formatting, and workbook features. In the
    `field_templates` sheet, reuse a suitable existing row or add a
    complete row containing `field_name_readable`, `field_id`,
    `field_name_unique`, `field_description`, `field_type`, and the
    applicable `is_unique` value following existing rows. `field_id`
    must be the actual R field name; `field_name_unique` determines the
    template filename. Select an existing type from
    `field_type_descriptions`; use `C_DATATYPE_NONE` when the
    description itself explains a type that the existing type
    descriptions cannot express. Describe units, dimensions and their
    order, group or scenario roles, optional `NULL`/`NA` values, and
    supplied versus derived values where relevant. Do not leave new
    descriptions as TODOs: the generator normally excludes them.

4.  Reuse a template only if its meaning and type fit the field in the
    affected class. When the same field name has different semantics or
    dimensions in different classes, add a separate workbook row with
    the same `field_id` and a distinct `field_name_unique`, following
    existing suffix conventions. For example, `lambdaControl_piecewise`
    documents the interval-specific vector without changing the existing
    scalar `lambdaControl` description.

5.  Read `man-raw/create_class_field_descriptions.R` and run its
    template generation and diagnostic commands from the rpact
    repository root, with `rpact.dev` available. The current commands
    are:

    ``` r

    rpact.dev::createFieldDescriptionRoxygenTemplates(
        overwrite = TRUE,
        analyzeIssues = FALSE
    )
    rpact.dev::searchForRefClassFieldIssues()
    ```

    Review the generated diff, because `overwrite = TRUE` regenerates
    templates beyond the affected class. Preserve unrelated work and
    investigate any pre-existing discrepancy between the workbook and
    generated templates; do not silently introduce unrelated
    documentation changes. Make corrections in the workbook and
    regenerate the affected templates rather than editing generated
    descriptions by hand.

6.  Reference the generated templates in each affected class’s Roxygen
    block, using actual Roxygen syntax, for example:

    ``` r

    #' @template field_piecewiseSurvivalTime
    #' @template field_lambdaControl_piecewise
    #' @template field_hazardRatio
    ```

    Use `field_<field_name_unique>` as the template name. Do not add
    Markdown bold markers around `@template`. Explain class-specific
    relationships and interpretation in `@details` while keeping field
    descriptions central.

7.  Regenerate the affected `man/*.Rd` files with the package’s Roxygen
    configuration and review their content and links. Keep unrelated
    help files intact; a targeted generation must not delete other
    documentation topics. Verify that every field in the inventory
    appears with the correct description and that the generated
    templates match the workbook, including their appended type
    descriptions. Parse/check the affected Rd files with
    [`tools::parse_Rd()`](https://rdrr.io/r/tools/parse_Rd.html) and
    [`tools::checkRd()`](https://rdrr.io/r/tools/checkRd.html). Inspect
    diagnostic output rather than trusting an issue count: if the field
    checker fails to read a class, a reported zero issues does not
    establish coverage. Perform the field inventory and Rd comparison
    directly in that case and report the diagnostic limitation. If a
    full documentation run is blocked by an unrelated failure, generate
    and validate the affected topics separately where possible and
    report the remaining limitation.

The `man-raw` directory is currently gitignored. Its workbook is still
the authoritative local source and must be updated alongside the
generated templates and Rd files. Do not force-add it or change ignore
rules unless requested. Mention this local source change when reporting
completion. If the workbook or generator is unavailable, locate the
maintained copy or ask for its location; do not invent a replacement
source or silently maintain only the generated output.

## New vignettes

- Create new rpact vignettes as Quarto (`.qmd`) files in the separate
  website project `rpact-org_website`. Do not create new `.Rmd`
  vignettes in the `rpact` package’s `vignettes` directory.
- Before creating a vignette, locate `rpact-org_website` using the
  coding agent’s configured projects and workspace folders, and verify
  that its `vignettes` directory exists and is accessible. Do not assume
  a machine-specific absolute path.
- If the website project or its `vignettes` directory cannot be located
  or accessed, ask the user to provide the correct path and make it
  accessible to the coding agent. Do not create the vignette in the
  `rpact` repository as a fallback.
- Choose the appropriate topic directory under
  `rpact-org_website/vignettes`: `analysis`, `getting-started`,
  `planning`, or `utilities`.
- Always create a new directory named after the vignette in `snake_case`
  within the selected topic directory, and save the vignette as
  `index.qmd` inside it. Use this structure:
  `rpact-org_website/vignettes/<topic>/<vignette_name>/index.qmd`.
- Before drafting, read the applicable instructions in the website
  project and inspect existing vignettes, especially those in the
  selected topic directory. Follow their layout, overall structure, and
  writing style, including established conventions for metadata,
  headings, and code examples.
