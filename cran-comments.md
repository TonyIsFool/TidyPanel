# Release (v0.2.159)

Explicit FY headings with a figure dash (U+2012) or em dash (U+2014)
now follow the existing consecutive-year rule. The change does not
convert values or interpret bare ranges as fiscal years.

## Previous Arabic Percent Maintenance (v0.2.158)

The Arabic percent sign (U+066A) in column headings now follows the same
naming rules as ASCII %. This changes names only, not measurement values.

## Previous Small Percent Maintenance (v0.2.157)

Column headings with the small percent sign (U+FE6A) now follow the same
naming rules as headings with ASCII %. Values are not rescaled.

## Previous Slash Label Maintenance (v0.2.156)

Slash-separated column labels with three-digit years now retain their
component order and leading zeros as text. Dates with two- and four-digit
years follow the existing rules.

## Previous Fiscal Width Maintenance (v0.2.155)

Explicit FY ranges now accept fullwidth and small hyphens. Tables
using these characters reshape like tables with ASCII hyphens, without
changing data values or relaxing the consecutive-year check.

## Previous Fiscal Hyphen Maintenance (v0.2.154)

Explicit FY intervals with a typographic hyphen or nonbreaking hyphen
now reshape like FY intervals with a standard hyphen. Year validation
and the values under the headings are unchanged.

## Previous Fiscal Slash Maintenance (v0.2.153)

An explicit FY heading with a fullwidth slash now follows the same
rules as its ASCII equivalent. Consecutive fiscal years keep their
labels during reshaping. Measurement values are unchanged.

## Previous Time Label Maintenance (v0.2.152)

Time units at the end of a heading now survive name normalization when
enclosed in paired fullwidth parentheses. For example, Sales (days) and
its fullwidth counterpart both become revenue_days. Values are unchanged.

## Previous Percent Label Maintenance (v0.2.151)

Terminal percent labels (pct, percent, percentage) in paired fullwidth
parentheses now match their ASCII equivalents. Only column names change;
measurement values are not rescaled.

## Previous Category Maintenance (v0.2.150)

Hyphenated categorical headings now follow the same rules as spaced
headings. For example, Sales-Status stays sales_status instead of being
mapped to revenue alongside Sales. The Agent interface and the four
fictional examples are unchanged.

## Previous Trailing Slash Maintenance (v0.2.149)

Column headings ending in a slash now keep the final letter of the
preceding word. For example, Height/ becomes height, not heigh.
Separate footnote markers such as the a/ in Rate a/ are still removed.
The Agent request schema and four fictional examples are unchanged.

## Previous Percent Heading Maintenance (v0.2.148)

Column names now retain a trailing (pct), (percent) or (percentage)
label just like (%), regardless of capitalization or horizontal padding.
The label alone does not rescale values. Percentage points are not
treated as percentages. The Agent request schema and demos are unchanged.

## Previous Time Unit Heading Maintenance (v0.2.147)

Time units in column headings now tolerate spaces and tabs inside the
parentheses. For example, Delay ( days ) and Delay (days) both retain
the days suffix. Values are not rescaled. The Agent request schema and
four fictional examples are unchanged.

## Previous Fiscal Year Heading Maintenance (v0.2.146)

Explicit FY headings with an en dash now follow the same consecutive-year
rule as headings with a hyphen. This keeps valid fiscal periods consistent
when reshaping wide tables. The Agent request schema and four fictional
examples are unchanged.

## Previous Percent Heading Maintenance (v0.2.145)

Column name cleaning now treats the fullwidth percent sign like the ASCII
percent sign. Percentage headings keep the same naming convention without
rescaling values. The Agent request schema and four fictional examples are
unchanged.

## Previous Slash Heading Maintenance (v0.2.144)

Slash-form column headings that cannot be parsed as dates are standardized as
text instead of being replaced by position-only names. Successful date
conversions and the table's cell values are unchanged. The Agent request
schema and the four fictional examples are unchanged.

## Previous Worksheet Recommendation Maintenance (v0.2.143)

The structure report's recommended cleaning call selects the worksheet that
was actually analyzed, rather than always selecting the first sheet.
The reader, Agent request schema and four fictional examples are unchanged.

## Previous Time-Gap Maintenance (v0.2.142)

The optional post-cleaning time-gap check skips infinite times, so they
cannot create spurious gaps. Finite time-gap results, missing counts, the
reader, the Agent request schema and the four fictional examples are unchanged.

## Previous IQR Maintenance (v0.2.141)

The post-cleaning IQR check uses at least four finite numeric observations,
so infinities do not crash or distort this check. Missing-value counts,
the reader, the Agent request schema and the four fictional examples are unchanged.

## Previous Unit-Label Maintenance (v0.2.140)

The standalone unit-normalization helper keeps the original headers of
nonnumeric columns when no observations can be scaled. Existing scaling,
the reader, the Agent request schema and the four fictional examples are unchanged.

## Previous Excel Index Maintenance (v0.2.139)

The R reader rejects fractional and other invalid numeric Excel sheet indices
before reading a worksheet, rather than silently truncating them or passing
them to the Excel parser. Valid worksheet selection, the Agent request schema
and the four fictional examples are unchanged.

## Previous ZIP Selection Maintenance (v0.2.138)

The reader rejects a ZIP member selection on non-ZIP inputs and reports when
a ZIP contains no supported table. Supported member selection and valid-input
cleaning are unchanged, along with the JSON schema and four fictional examples.

## Previous Missing-Marker Maintenance (v0.2.137)

The reader rejects missing-marker declarations other than character vectors
without missing elements or dimensions or the existing NULL no-marker alias.
Standalone inference lazily reuses
normalized markers for ordinary per-column missing-token matching.
Matching rules, valid-input results, conversion thresholds, JSON contracts and
the four fictional three-record demonstrations remain unchanged. No datasets
or additional cleaning-format support are included.

## Previous Reader Option Checks

The reader validates its four logical switches before processing input.
Each switch requires one nonmissing TRUE or FALSE; invalid declarations fail
with a concise parameter-specific error. Parser errors no longer print a
diagnostic call stack. Valid-input cleaning rules, the JSON schema and the
four fictional three-record demonstrations are unchanged.

## Previous Column-Name Matching Maintenance

Column-name cleanup reuses its typo-matching targets across columns and checks
adjacent letter swaps only when the existing edit-distance rule has no match.
Matching rules, precedence, cleaned names and values are unchanged. The JSON
schema and four fictional three-record demonstrations remain unchanged.

## Previous Inference Input Checks

Standalone type inference now rejects unsupported input objects, missing-marker
vectors with missing elements, and thresholds that are not one finite numeric
value in [0, 1]. Invalid arguments fail before coercion. Valid-input inference,
reader behavior and JSON request/result fields are unchanged. The public launcher
and reported package version match this patch. Exactly four fictional
three-record CSV demonstrations remain bundled; no datasets are added.

## Previous Four-Example Update

Adds a fourth independently invented, three-record CSV demonstration for explicit
missing-token selection. The JSON describe response now includes all four example
request templates with installed input paths, explicit missing markers, pivot
choices and previews disabled. Discovery does not read caller tables or write
files. Existing request keys, result contracts and cleaning algorithms are unchanged.
No development corpus, regression fixtures or private cleaning stages are included.

## Previous Compact-Code Maintenance

Mixed compact digit/letter columns with leading-zero evidence retain their text
in the reader and standalone inference, including letter-first tokens. This
prevents rare nonnumeric codes from becoming missing and preserves padding in
numeric-majority fields. Plain decimal/exponent representations keep baseline
conversion, and existing compact-month calendar handling retains precedence.
This is lexical retention, not a source-schema or code validator.

## Previous Auxiliary-Counter Maintenance

Auxiliary header counters now cover only the current row chunk, rather than every
source row. Candidate positions and names are restored without changing row
classification, output data or audits. Tile-end arithmetic remains bounded before
addition. This is memory maintenance, not expanded cleaning-format support.

## Previous Memory Maintenance

Row detection accumulates the existing classification counts in bounded chunks,
avoiding multiple full-table logical masks. Cleaning decisions, output order,
missing handling, audits and the three fictional examples are unchanged. This
reduces temporary allocations; it does not stream the complete cleaning pipeline
or remove the need to fit the source and result in memory.

## Previous Interface Update

Adds a local JSON cleaning launcher around the existing public reader. Requests
are bounded and typed; preview values are opt-in. Existing output directories
and output inside package folders are refused. Structured responses, exit codes
and local artifacts support agent callers without a hosted service. The existing
cleaning functions and the same three fictional examples are unchanged. No
development or validation materials are distributed.

## Previous Maintenance

Column-name matching now explicitly qualifies its standard-library distance
function, including in minimal R sessions. Unicode source literals use portable
escapes without changing their values. The source build includes the compiled
guide for the same three fictional examples. No new datasets are included.

Explicit TAB records retain labels containing spaces. Named two-column
field/value tables preserve every unique record, blank trailing values and
literal hash characters. Site and ident fields retain their identifier text;
qualified iso_country fields preserve literal NA code values. Qualified numeric
total-uncertainty fields are retained instead of removed as subtotal columns.
Unsupported sectioned and prefaced exports require a separately prepared named
observation table. Public documentation reflects these baseline behaviors.

Mixed compact codes with zero-padded evidence retain their original text.
Unsupported name-first reference exports require an identifier column first.
Subtotal-label checks now avoid repeated per-record matching in large tables.
Established row-selection rules are unchanged.

Unsupported slash-dated series exports now require a separately prepared named
observation table instead of merging metadata into column labels.

This release includes reviewed baseline cleaning fixes and four independently
invented demonstrations, each with three fictional input records. Examples
cover numbers, dates, subtotal rows with optional wide-to-long reshaping, and
caller-declared missing tokens.
Additional aggregate-table regressions were added to the separate validation
suite. No development corpus or validation material is distributed.

Baseline fixes preserve clock precision, complete date lexemes, explicit
identifier suffixes, literal quality flags, and unit-qualified precipitation
totals. Fractional serial days are not silently reduced to dates.

This release ships exactly four small fictional CSV demonstrations. Training
data, validation datasets, regression fixtures, and development test sources
are not included. Regression validation is performed separately before release.

The examples demonstrate numeric cleaning, calendar dates, subtotal removal
with optional wide-to-long reshaping, and explicit missing-token selection.
No personal records are distributed.

Cleaning fixes retain measurement labels, paired free/total measurements, and
complete headerless categorical records. Numeric report sections must be
provided as plain tables rather than silently mixed with report metadata.
Commented delimited headers preserve labels and quoted field boundaries without
turning comment-prefix whitespace into extra columns.
Explicit identifier suffixes are protected from approximate financial mappings.
Sampled averages are retained when a time axis and integer observation-count
fields establish a measurement context. Delimited metadata preambles require
a plain observation table rather than being silently interpreted as records.
Headerless whitespace records with quoted labels require CSV or an explicitly
named data frame. Mixed separators are rejected instead of silently collapsing
numeric fields and losing records.
Numeric-context `NaN` missing markers are recognized while pure text labels are
retained. Scientific unit descriptor rows require a separately prepared named
observation table with an appropriate missing-value lexicon for literal codes.
Hyphenated English month dates are checked as complete calendar values without
depending on the time locale. Explicit date identifiers remain text. Qualified
population income measures are not collapsed into corporate-profit labels.
Sparse country-year records are retained, including missing-only measurements.
Explicitly qualified total-energy measurements are retained rather than removed
as subtotals. Missing calendar fields are not filled from adjacent observations.
Lowercase numeric missing markers no longer force otherwise numeric year columns
or pivoted values to text. Pure categories and recognized identifiers retain
literal lowercase markers; the user-supplied missing lexicon remains configurable.

Author and contact metadata use Tony Lu and xulunt123@gmail.com. Build metadata
uses a neutral public identity, without a local account name or path.
