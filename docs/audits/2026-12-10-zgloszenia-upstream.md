# Zgłoszenia do jamovi (upstream) — szkice do akceptacji

Zadanie 22, punkt „zgłosić do jamovi”. NIC NIE ZOSTAŁO WYSŁANE. Treści
zgłoszeń są po angielsku, gotowe do wklejenia jako issue w
https://github.com/jamovi/jamovi/issues.

Stan sprawdzony 2026-12-10 na `upstream/main` (1d95e11a, wersja 28.21.0.0):

| Punkt z DECYZJE.md | Stan w upstreamie | Zgłosić? |
|---|---|---|
| `read_dataset` bez .omv/.omt | nadal jest | tak (zgłoszenie 1) |
| `import_from` zeruje wiersze przed odczytem źródeł | nadal jest | tak (zgłoszenie 2) |
| `jsonlines.ts` bez bufora linii i bez `stream: true` | nadal jest | tak (zgłoszenie 3) |
| `Analysis.set_svg` używa `self.dataset.instance_path` | naprawione (`self.project.instance_path`) | nie |
| padające testy klienta (`svg.test.ts`, `formatio.test.ts`, `htmlelementcreator.test.ts`) | przechodzą w upstream/main i u nas (vitest, 71/71) | nie |

Do decyzji przed wysłaniem: czy w zgłoszeniach podać link do poprawek
w forku (commity `fed12b55`, `4243a645` i poprawka `read_dataset`
z wersji 1.1.1) — wymaga to publicznego repozytorium.

---

## Zgłoszenie 1

**Title:** Import (merge) of a .omv or .omt file fails with "Unrecognised file format"

**Body:**

`formatio.read_dataset()`, which `Instance._on_import` uses for every file
added with *Import*, only dispatches through `readers` (`_import()`).
The `omv` module has no `get_readers()`, so the jamovi formats themselves
are not in `readers`, and `read()` is the only function that special-cases
`omv`/`omt`.

Steps to reproduce:
1. Open any data set.
2. Import (merge) a second data set saved by jamovi as `.omv` (or a `.omt`
   template).

Expected: the rows of the .omv data set are appended, as for .csv or .sav.
Actual: the import fails with "Unrecognised file format" (raised by `_import()`).

Suggested fix: in `read_dataset()`, for `ext in ('omv', 'omt')` read the
file into the stand-alone data set (e.g. an `omv.read(..., dataset=...)`
variant that fills only the data set and skips the analyses), and keep
`_import()` for the other formats.

Checked on main (28.21.0.0, 1d95e11a).

---

## Zgłoszenie 2

**Title:** A failed import leaves the current data set empty

**Body:**

`DataSetModel.import_from()` calls `self.set_row_count(0)` before it
iterates `sources`. In `Instance._on_import` the sources are a lazy async
iterator (`MultipleDataSets`) that reads each file only when it is reached.
If reading any of the files fails (missing file, a format error, a
permission error, a .omv as in the issue on importing .omv files), the
exception propagates after the rows are already cleared: the user gets
"Unable to import …" and the data that were open are gone (only undo, if
available, brings them back).

Steps to reproduce:
1. Open a data set with some rows.
2. Import two files where the second one cannot be read (e.g. a truncated
   .csv, or a file deleted between choosing and importing).

Expected: an error, and the open data set unchanged.
Actual: an error, and an empty data set (0 rows; the columns stay).

Suggested fix: read every source first (into the stand-alone `DataSetModel`s
the iterator already creates), and only then clear the rows and copy the
cells across; or restore the previous rows when an exception is raised.
We do the former in our fork and have tests for it (a missing file, a
format error, and the first of several files failing).

Checked on main (28.21.0.0, 1d95e11a).

---

## Zgłoszenie 3

**Title:** jsonlines parse() loses messages split across chunks and corrupts multi-byte UTF-8

**Body:**

`client/main/utils/jsonlines.ts` parses each chunk of the response body on
its own:

- it splits the chunk on `\n` and parses only the last (or second last)
  piece, without keeping an unfinished line for the next chunk. When a
  JSON line is split between two network chunks, both halves fail to
  parse; progress messages are dropped and, if the final line is the one
  split, `parse()` resolves with the previous message or `null` instead of
  the result;
- `utf8Decoder.decode(value)` is called without `{ stream: true }`, so a
  multi-byte character (e.g. Polish "ą", "ł") split between chunks is
  decoded as U+FFFD, which then breaks `JSON.parse` of that line or
  corrupts a string in it.

This is easy to miss locally (one chunk per response), but happens behind
proxies and on slow connections, and with large responses.

Expected: the stream is decoded with `decode(value, { stream: true })`
(and a final `decode()` at the end), complete lines are parsed as they
arrive, and the unfinished tail is kept until the next chunk; at the end a
non-empty unfinished tail is parsed or reported as a truncated response.

Checked on main (28.21.0.0, 1d95e11a). We have a fix with tests
(fragmented lines, a character split across chunks, a truncated response).
