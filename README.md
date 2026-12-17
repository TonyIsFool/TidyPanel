<div align="center">
<h1>TidyPanel</h1>
<p><strong>Spend tokens on reasoning. Let code clean the tables.</strong></p>
<p>Local CSV and Excel data cleaning for AI agents, with an R package and JSON command-line interface.</p>
<p>
  <img src="https://img.shields.io/badge/cleaning-AI_tokens_0-167D68?style=flat-square" alt="The local cleaning step consumes 0 AI model tokens">
  <img src="https://img.shields.io/badge/R-4.1%2B-276DC3?style=flat-square" alt="R 4.1 or later">
  <a href="LICENSE.md"><img src="https://img.shields.io/badge/license-MIT-555555?style=flat-square" alt="MIT license"></a>
</p>
<p><a href="#validation-coverage"><strong>1330 verified public-data source groups</strong></a> across 5 subject areas.</p>
<p><a href="#download-and-install"><img src="https://img.shields.io/badge/Download_%26_Install-R_source-0969DA?style=for-the-badge" alt="Download and install the R source package"></a></p>
<p><a href="#for-ai-agents">For AI Agents</a> | <a href="#quick-start">Quick Start</a> | <a href="#four-small-examples">Four Examples</a> | <a href="AGENTS.md">Agent Guide</a> | <a href="#contact">Research &amp; Contact</a></p>
</div>

**CSV / Excel / TSV / TXT / RDB -> local cleaning -> files + audit -> agent reasoning.**

TidyPanel handles supported table preparation in local R code: **0 model calls,
0 AI inference tokens, no AI API key** for the cleaning step. Your agent spends
its context on the question, not on rewriting routine cleanup code.

| Routine work, handled locally | What your agent receives |
| --- | --- |
| Supported table layouts and column-name cleanup | Cleaned files and complete column metadata |
| Common numeric formats and declared missing tokens | Row/column counts, missing counts and warnings |
| Optional wide-to-long reshaping | Local artifacts and an operation audit |
| A repeatable command-line workflow | One JSON request and one JSON response |

Full observations stay in local files. **Data-row previews are off by default**;
the response can still include an audit preview, paths and warnings. Agent
instructions, tool calls and content sent to a model can still consume tokens;
total savings depend on the workflow. Review results before analysis.

## For AI Agents

**Find the contract. Run the cleaner. Read only what you need.**

After [installing the public package](#download-and-install), inspect the contract
from the extracted source folder:

```sh
Rscript --vanilla exec/tidypanel.R describe
```

`describe` prints the `tidypanel.clean` contract. It does **not** create
`request.json`. For a first run, pick one of the four fictional examples in
`tool.examples`. Set `request.output_dir` to a new path outside the package.
Create the parent directory if needed, but let TidyPanel create the output
directory. Write **only the `request` object** to `request.json` as UTF-8 JSON,
then run:

```sh
Rscript --vanilla exec/tidypanel.R clean --request request.json
```

For caller data, declare missing markers from that source instead of guessing.

- [AGENTS.md](AGENTS.md): compact setup, invocation and result-handling guide.
- [llms.txt](llms.txt): lightweight repository documentation index.
- [Full Agent contract](#agent-workflow): inputs, outputs, limits and failure handling.

These are discoverable documentation entry points, not a hosted API, MCP server
or automatic registration with every agent.

## Validation Coverage

### Public Data From Around The World. Tested Beyond Toy Examples.

| **1330** | **5** | **0** |
| :---: | :---: | :---: |
| Public-data source groups, deduplicated | Distinct subject areas | AI inference tokens for local cleaning |

**The 5 distinct subject areas covered:**

| Subject area | Examples of tables checked |
| --- | --- |
| Economics and public statistics | Prices, exchange rates and population series |
| Weather and environment | Station observations and climate tables |
| Science and health | Measurements and aggregate indicators |
| Transport and geography | Counts, schedules and coded reference tables |
| Energy and industry | Consumption and production observations |

**Real-world tables, not just tidy demos.** Cumulative project validation draws on
public data from international organizations, national data portals and scientific
services. It covers native-file cleaning, cleaning of prepared tables, and
clear rejection of unsupported layouts.

**Counting rule:** source groups include databases, data services, repositories and
research publishing projects. Repeated files, formats, stations and time windows
from the same source count once; known redistributions are grouped upstream.
Some sources are aggregations and may share underlying observations. This is
project-level validation coverage, not a count of independent original databases
or a compatibility guarantee for this simplified package.

The local cleaning step makes no model calls; agent messages and shared results
can still consume tokens.

Four small fictional CSVs are included for a first run. Development datasets
are not distributed.

## Download And Install

**R 4.1 or later, with a writable R library.** No AI service is required.

1. On this GitHub repository, select **Code > Download ZIP**.
2. Extract the ZIP and set `source_dir` to the folder containing **DESCRIPTION**.
3. Run the code below in R. It does not open a file picker or mirror-selection menu.

```r
install.packages(
  c("dplyr", "stringr", "stringi", "readxl", "jsonlite"),
  repos = "https://cloud.r-project.org"
)
source_dir <- "path/to/extracted/TidyPanel"
install.packages(source_dir, repos = NULL, type = "source")
```

An agent can also install the source directory through `Rscript`, after the
dependencies above are installed. R must be available on its PATH:

```sh
Rscript --vanilla -e "install.packages(commandArgs(TRUE)[1], repos = NULL, type = 'source')" "path/to/extracted/TidyPanel"
```

<details>
<summary>Prefer a file picker for manual installation?</summary>

After installing the dependencies, run this in an interactive R session and
select **DESCRIPTION** in the extracted package folder:

```r
install.packages(dirname(file.choose()), repos = NULL, type = "source")
```

</details>

<details>
<summary>Already have a built R source archive?</summary>

```r
install.packages("TidyPanel_0.2.147.tar.gz", repos = NULL, type = "source")
```

A built source archive also includes the example guide:

```r
vignette("TidyPanel_introduction", package = "TidyPanel")
```

</details>

## Quick Start

Run a bundled example without preparing your own file:

```r
library(TidyPanel)

input <- system.file(
  "extdata", "demo_03_subtotals.csv",
  package = "TidyPanel", mustWork = TRUE
)
result <- read_messy_panel(input, auto_pivot = TRUE, return_audit = TRUE)

result$data
result$audit
```

The total row is removed and the two yearly columns become a four-row long
table. Replace `input` with your own file path; omit `auto_pivot = TRUE`
to keep wide columns.

If a measure you need starts with a subtotal label such as `Total`, the
reader may drop that column. Give the measure a descriptive name without
the subtotal prefix in a prepared input table. Check that it remains in
`result$data`; `Subtotal Columns Amputated` in the audit reports detected
subtotal column removals.

## Agent Workflow

**One request -> one JSON response -> complete local result files.**

Call the cleaner, then reason over the result. TidyPanel performs the supported
cleanup locally without invoking a model; your agent chooses the task and how
much of the resulting data to read. The data preview is off by default;
`preview_rows` does not suppress the separate audit preview.

Install the matching **v0.2.147 public source package** first. The launcher
checks the installed edition and version before loading it. This is a local
process interface, not an MCP server or automatic global tool registration.

From the extracted source folder, [prepare the request](#for-ai-agents) or
use the JSON below as `request.json` with a fresh output directory. Then run:

```sh
Rscript --vanilla exec/tidypanel.R clean --request request.json
```

Send a UTF-8 JSON object in the request file, or use `clean --request -` and
send the same object on standard input, then close that input stream:

```json
{
  "input": "inst/extdata/demo_03_subtotals.csv",
  "output_dir": "../tidypanel-job-001",
  "na_strings": [""],
  "auto_pivot": true
}
```

This request uses one of the four fictional demos, not an additional dataset.
For another source, declare its own missing markers and choose its intended
Excel `sheet` or ZIP `archive_member`. Use absolute local paths or resolve
relative paths from the directory where you launch `Rscript`, not the
directory containing `request.json`.

Pass `.csv.gz`, `.tsv.gz`, `.txt.gz` or `.rdb.gz` directly as `input`;
manual extraction is not required. Keep the compressed source instead of
creating a separate unpacked input copy. `archive_member` selects a file
inside a ZIP archive, not a gzip stream.

If a ZIP contains multiple supported tables, list its entries with
`utils::unzip("tables.zip", list = TRUE)$Name` and pass the exact entry name
as `archive_member`, including any folder prefix (for example,
`"tables/data.csv"`). Leave it unset for a ZIP with exactly one supported table.
A ZIP with no supported table fails explicitly; omit `archive_member` for non-ZIP inputs.

| Interface | Contract |
| --- | --- |
| Input | One local tabular file, a new output directory and explicit `na_strings`. Unknown keys, URLs and network-share paths are rejected. |
| Discovery | `describe` returns the schema, limits, result fields, exit codes and four fictional example request templates. |
| Output | Exactly one JSON response on stdout. Reader chatter goes to stderr; bounded warning messages are retained in the response. |
| Full results | `artifacts` names the cleaned RDS, convenience CSV, audit CSV and complete column metadata JSON. |
| Data preview | Off by default. Opt in with `preview_rows`; limits are 10 rows, 20 columns and 160 characters per displayed label or value. |
| Audit preview | Included separately on success, with at most 8 audit rows, 2 columns and 160 characters per displayed label or value. |
| Failure | A nonzero exit code and `status: "error"`. Do not treat partial output directories as successful jobs. |

On success, `status` is `"ok"`, with `row_count`, `column_count`,
`artifacts`, `preview`, `audit_preview` and warning fields. Start with the
counts and artifact paths; read only the data needed for the question.
A preview, path, warning or audit can contain sensitive caller information.
Redact it or keep it local unless sharing with the selected model is authorized.

After a zero exit code, use the JSON text from stdout alone as `response_text`.
In R, get the artifact paths from that response:

```r
reply <- jsonlite::fromJSON(response_text, simplifyVector = FALSE)
stopifnot(identical(reply$status, "ok"))
artifacts <- reply$artifacts
```

For type-preserving use in trusted R workflows, read `readRDS(artifacts$rds)$data`.
When importing `artifacts$csv`, use the column metadata to load identifier
columns as text. If blank fields should be read as missing, set
`na.strings = ""` explicitly so R does not treat the literal text `NA` as
missing. For the **Numbers** demo, keep `001` as text rather than reading it as `1`:

```r
read.csv(artifacts$csv, colClasses = c(record_code = "character"), na.strings = "")
```

Use the RDS if you need to distinguish a literal empty string from a missing value.

For a first job, select an entry from `tool.examples` in the `describe` response
and use its `request` object. Each template names an installed demo file and its
missing markers; the subtotal example also enables pivoting. Choose a new
`output_dir` before running or repeating a job. `describe` does not read caller
tables or write files. Its installed demo paths can identify your local environment,
so keep the response local unless sharing it is authorized.

<details>
<summary>Installed entry point, limits and exit codes</summary>

To locate the launcher after installation, without relying on the source folder:

```r
system.file("exec", "tidypanel.R", package = "TidyPanel", mustWork = TRUE)
```

Pass that returned path to `Rscript --vanilla`. R callers can alternatively
use `TidyPanel::tidypanel_cli()`; it returns an exit status without terminating R.
The bundled launcher exits with that status.

If the launcher returns `edition_mismatch`, check the package selected by the
same Rscript environment:

```sh
Rscript --vanilla -e "p <- find.package('TidyPanel'); print(read.dcf(file.path(p, 'DESCRIPTION'), fields = c('Version', 'Config/TidyPanel/Edition')))"
```

For this launcher, the version must be `0.2.147` and the edition `public`.
If no package is found or either value differs, install the matching public
source package into the library used by that Rscript session.

| Exit code | Meaning |
| --- | --- |
| 0 | Completed successfully; review any warnings. |
| 2 | Invalid arguments, malformed JSON or invalid request fields. |
| 3 | Missing dependencies or a nonmatching installed edition/version. |
| 4 | Cleaning failed, an archive has unsafe paths, or output is not one table. |
| 5 | Output directory unavailable or artifact writing failed. |

Requests are limited to 65,536 bytes. Only options listed by `describe` are
accepted. `na_strings: []` declares no caller missing tokens. `sheet` selects
one name or positive whole-number index, not `"ALL"`. `auto_pivot` defaults to false.
For one missing marker, send an array such as `"na_strings": ["NA"]`,
not a bare string. With `jsonlite::toJSON(..., auto_unbox = TRUE)`, use
`na_strings = list("NA")` to keep the single item in a JSON array.
`preview_rows` defaults to 0; `preview_columns` defaults to 8 and
`preview_chars` to 80. Preview cells are text, with null for missing positions;
their column indices map to the complete schema in the metadata artifact.

The output directory must be new, have an existing parent and stay outside
the installed package and launcher package folders. Existing files are never
overwritten by the job interface. A failed write may leave a partial new
directory; retain it for inspection and choose a new directory for a retry.
The interface inherits the caller's filesystem permissions and is not a sandbox.

The RDS artifact retains the full cleaned R table and audit for a compatible
trusted R environment. CSV is a convenience export with empty fields for
missing values; it cannot preserve every type or distinguish every literal
empty string from missingness. Consult column metadata before cross-language
reading. The audit records supported operations and may be empty; it is not a
complete cell-by-cell history. Preserve the source and review the result before
analysis. This interface adds no new cleaning rules, unit inference or analysis
model, and sends no files to an AI service.

</details>

## Four Small Examples

| CSV | Try it for |
| --- | --- |
| [Numbers](inst/extdata/demo_01_numbers.csv) | Grouped amounts, negatives and leading-zero codes |
| [Dates](inst/extdata/demo_02_dates.csv) | Calendar dates and missing readings |
| [Subtotals](inst/extdata/demo_03_subtotals.csv) | Total-row removal and wide-to-long reshaping |
| [Missing Tokens](inst/extdata/demo_04_missing_tokens.csv) | Explicit missing-marker selection without changing genuine zeros |

Exactly four fictional CSVs, each with three input records. No personal
records, development datasets or regression fixtures are distributed.
See the [example guide](vignettes/TidyPanel_introduction.Rmd) for all four workflows.

<details>
<summary>Cleaning notes and supported-layout boundaries</summary>

**Automatic inference:** `infer_data_types()` is a separate, heuristic operation.
It can convert categorical text to logical values and turn nonmatching values
into missing values when a threshold is met. A successful run or a stricter
threshold is not proof that category meanings were preserved. Use recognized
`_code` or `_id` names for identifier fields, retain the source, and review output
types and missing counts. The Agent job interface uses `read_messy_panel()`;
it does not apply an extra standalone inference pass.

**Text encoding:** Automatic decoding is heuristic: plausible numbers do not
validate headings or labels. If text looks wrong, confirm the source encoding
and supply a separately decoded, explicitly named observation table.

Stable categorical labels in headerless numeric tables and paired free/total
measurements are retained. For numeric text reports, provide the observation
section as a plain table or data frame rather than including report metadata.
Commented delimited headers retain their labels, including whitespace after
the comment marker and quoted separators in field names or records.
Explicit TAB records remain tab-delimited when labels contain spaces.
Explicit two-column `field,value` tables retain every uniquely named record,
including blank trailing values and long text. Hash characters inside delimited
fields are treated as data rather than silently truncating the field.
Explicit identifier suffixes remain distinct from financial measurement labels.
Fields named exactly `site` preserve literal identifiers, including leading zeros.
Fields named `ident` or ending in `_ident` retain text codes without filling
missing positions. A qualified `iso_country` column retains literal `NA` only
with at least two distinct other uppercase two-letter code observations.
Coded reference catalogs require a separately prepared named observation table.
Sectioned observation exports must be supplied as separately prepared named tables.
Prefaced measurement exports require a separately prepared named observation table.
Prefaced monthly series exports require a separately prepared named observation table.
Qualified numeric total-uncertainty measurements are retained, while ordinary
subtotal columns remain removable.
Related measurement fields such as `site_count` remain eligible for numeric cleaning.
Sampled averages retain their values when time and integer observation-count
fields establish a measurement context. Sources with delimited metadata
preambles must be supplied as plain observation tables.
Headerless whitespace records with quoted labels must be converted to CSV or
supplied as an explicitly named data frame; unsupported mixed separators fail
clearly rather than silently combining fields.
Numeric-context `NaN` placeholders become missing values without changing pure
text labels. For scientific exports with a separate unit descriptor row, remove
that row before supplying a named observation table. Customize `na_strings`
when literal codes overlap with default missing markers.
Numeric missing markers can also overlap with genuine measurements. Choose
`na_strings` from the source's definitions; retain numeric markers that the
source uses as observations by excluding them from that list.
Hyphenated English month dates are converted only when every observed date is
valid, independently of the time locale. Explicit date identifier fields remain
text. Qualified population income measures retain their labels.
Sparse country-year records remain present even when their measurements are
missing. Explicitly qualified total-energy measurements are not treated as
subtotal columns. Missing values in explicitly labelled calendar fields are
not filled from neighboring records.
Lowercase `na` is recognized in numeric contexts while pure text labels and
recognized identifier fields remain literal. Exclude it from a custom
`na_strings` when the marker has a different meaning in your table.

Explicit mixed-case `ID` suffixes remain identifier text and use `_id` in
cleaned names. Sparse digit identifiers are not treated as prose footnotes.
Type inference retains literal `Trace` observations unless the caller explicitly
includes them in `na_strings`; it does not assign an invented exact measurement.
Clock-bearing values and date suffixes remain text during type inference;
fractional serial days are not reduced to dates. Explicit flag fields retain
their literal tokens. Unit-qualified total rain, snow, and precipitation fields
and their corresponding flags are retained as measurements.
Slash-dated series exports require a separately prepared named observation
table; unsupported metadata layouts fail clearly instead of merging labels.
In both the reader and standalone inference, compact mixed digit/letter fields
with leading-zero evidence stay text rather than losing letters or padding.
This lexical protection does not validate code meanings or arbitrary punctuation.
Existing compact-month calendar handling keeps precedence over this code guard.
Scientific notation and formatted decimal amounts retain
numeric conversion. Unsupported name-first reference exports require a named
table with an identifier column first.
Sectioned control-record reports require a separately prepared named
observation table; the simplified public reader does not combine their sections.

Large-table subtotal checks retain the existing row-selection rules while
avoiding repeated per-record matching.

In R, the reader requires `na_strings` to be a character vector without missing
elements or dimensions, or `NULL` as the existing no-marker alias. Invalid
declarations fail before input is read. JSON requests still use arrays;
`[]` declares no caller markers.
Standalone inference reuses missing-marker normalization within each call;
matching rules, conversion thresholds and the four examples are unchanged.

Row detection classifies bounded chunks rather than retaining several full-table
logical masks. Auxiliary header counters are also limited to the current row chunk.
This reduces temporary storage without changing supported cleaning rules.
The source table and cleaned output still need to fit in memory;
this is not an out-of-core reader.

</details>

## Contact

**Advanced cleaning research.** The public edition is available for the
workflows documented above. More advanced methods for complex tables are
still under research and are not included in the public package.

Have a table or workflow the public edition doesn't cover? Feel free to email
**Tony Lu** at [xulunt123@gmail.com](mailto:xulunt123@gmail.com) anytime. A short
description or a redacted example is enough to start. Please do not send
personal or confidential data.
