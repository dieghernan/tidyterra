# NA

## Prose punctuation

- Never use semicolons in prose, including headings, descriptions,
  comments, documentation, commit messages and user-facing messages.
- Use separate sentences or rephrase the text.
- This also applies to prose assembled dynamically by code, including
  text separators used by [`paste()`](https://rdrr.io/r/base/paste.html)
  or [`paste0()`](https://rdrr.io/r/base/paste.html). Use `", "` to
  separate items.
- Preserve semicolons only where required by code syntax or verbatim
  material.
- Never use the Oxford comma in lists.

## R execution locale

- Check the locale once per session, before the requested work:

  ``` sh
  Rscript -e "Sys.getlocale(); l10n_info()[['UTF-8']]"
  ```

- If the result is `TRUE` and R starts without locale warnings, change
  nothing.

- Otherwise, set `LC_ALL` in the shell before starting R.
  [`Sys.setlocale()`](https://rdrr.io/r/base/locales.html) is not
  enough, because child R processes do not inherit it.

- On Windows, R rejects `C.UTF-8`, a value that some agent shells set.
  Override it in PowerShell:

  ``` powershell
  $env:LC_ALL = "en_US.UTF-8"
  ```

- On Linux and macOS, use a UTF-8 locale listed by `locale -a`:

  ``` sh
  export LC_ALL=C.UTF-8 # or en_US.UTF-8
  ```

- If each command runs in a new shell, set `LC_ALL` in the same call as
  every `Rscript` command.

- Restart any R session that was already open with the wrong locale.

- After setting `LC_ALL`, run the check again. Never ignore or suppress
  locale warnings.

- If UTF-8 is unavailable, use another valid locale and report the
  fallback. If no valid locale works, stop and report the problem.

## This package

This repository includes review agents under `.github/agents/` and
skills under `.agents/skills/`, installed from
`dieghernan/agent-skills`. When an AI task names one of these agents or
skills, load the repo-local definition first, before using any global
user-level copy:

- `review-comments`: load `.github/agents/review-comments.agent.md`
  together with `.agents/skills/proofread-comments/SKILL.md`.
- `review-docs`: load `.github/agents/review-docs.agent.md` together
  with `.agents/skills/proofread-docs/SKILL.md`.
- `proofread-comments`: load
  `.agents/skills/proofread-comments/SKILL.md`.
- `proofread-docs`: load `.agents/skills/proofread-docs/SKILL.md`.

Treat `.github/agents/` and `.agents/skills/` as the portable
definitions for this package. The skill source of truth is
`dieghernan/agent-skills`. Use
`npx skills update --source dieghernan/agent-skills -p -y` to update
installed copies, then review the changes and `skills-lock.json`. Avoid
editing installed skills directly or adding hard-coded user profile
paths.

If a requested repo-local agent or skill is missing, say so briefly and
fall back to the best available global or built-in workflow.

To lint this package, load it and run the linters in the same R process,
then run jarl:

``` sh
Rscript -e "devtools::load_all(); devtools::lint()"
jarl check .
```

## Package development

### Key commands

(All these functions have been optimized for agentic use, so they can be
called directly without other arguments.)

``` r

# Executing code
devtools::load_all()
code

# Tests
devtools::test() # all tests
devtools::test(filter = "^{name}") # tests for files starting with {name}
devtools::test_active_file("R/{name}.R") # tests for R/{name}.R
devtools::test_active_file("R/{name}.R", desc = 'blah') # single test with exact description "blah" (no regexp)

# Test coverage
devtools::test_coverage() # all files
devtools::test_coverage_active_file("R/{name}.R") # coverage for R/{name}.R from tests in tests/testthat/test-{name}.R

# Documentation
devtools::document() # redocument package
pkgdown::check_pkgdown() # check website

# Run complete R CMD check
devtools::check()
```

### Running R

There are three possible ways to run code, listed in rough order of
desirability:

- If you’re running inside Posit Assistant or otherwise have an
  `executeCode()` tool available, use it to run code in a session that
  the user can also interact with.

- Otherwise, if an R REPL (e.g. `mcp__r__repl` or `btw::run_r`) is
  available, use that. Note that `mcp__r__repl` uses a sandbox that
  blocks network requests and reads/writes outside of the current
  directory.

- Otherwise, use `Rscript -e "code"`.

On Windows, `Rscript` may not be on the `PATH`. If it is not found,
locate R in the registry and add it for the current process only:

``` powershell
$r_keys = "HKLM:\SOFTWARE\R-core\R", "HKCU:\SOFTWARE\R-core\R"
$r_home = (Get-ChildItem $r_keys -ErrorAction SilentlyContinue |
  Get-ItemProperty | Where-Object InstallPath |
  Sort-Object { [version]($_.PSChildName -replace "[^\d.].*") } |
  Select-Object -Last 1).InstallPath
if ($r_home) { $env:PATH = "$r_home\bin;$env:PATH" }
```

If each command runs in a new shell, repeat this in the same call as
`Rscript`. Do not change the user’s `PATH` permanently or hard-code a
versioned R path. If R is not in the registry either, stop and ask the
user for its location.

### Code style

- Follow the tidyverse style guide
- Always run `air format .` after generating code.
- Use the base pipe operator (`|>`), not the magrittr pipe (`%>%`).
- Use `\() ...` for single-line anonymous functions. For all other
  cases, use `function() {...}`.

### Test style

- Tests for `R/{name}.R` go in `tests/testthat/test-{name}.R`.
- All new code should have an accompanying test.
- If there are existing tests, place new tests next to similar existing
  tests.
- Strive to keep your tests minimal with few comments.
- Never put code in a `test-{name}.R` file outside of a `test_that()`
  block. Instead, use `tests/testthat/helper.R` or
  `tests/testthat/helper-{name}.R`.
- Avoid `expect_true()` and `expect_false()` in favor of a specific
  expectation with a better failure message. A few expectations in newer
  releases that you might not know about are `expect_all_true()`,
  `expect_all_equal()` and `expect_r6_class()`.
- When testing errors and warnings:
  - Only use `expect_error()` or `expect_warning()` if the error or
    warning has a known class.
  - Generally, prefer `expect_snapshot(error = TRUE)` for errors and
    `expect_snapshot()` for warnings because these allow the user to
    review the full text of the output.
- Avoid the `.package` argument to `local_mocked_bindings()`. That
  argument modifies the namespace of another package, which is not good
  practice. Instead create a mockable version of the function in the
  current package. See `?local_mocked_bindings` for more details.

### Documentation

- Every user-facing function should be exported and have roxygen2
  documentation.
- Following the tidyverse documentation guide, document internal
  functions with roxygen2 comments and `@noRd` to suppress `.Rd`
  generation. Keep them unexported and do not add `@noRd` blocks to the
  pkgdown reference index.
- Add missing internal documentation only when documentation
  completeness is in scope, not during a proofreading-only task.
  Preserve existing internal help topics and shared `@rdname` topics
  unless changing them is explicitly requested. Do not suppress them
  automatically.
- Wrap roxygen2 comments to 80 characters.
- Whenever you add a new (non-internal) documentation topic, also add
  the topic to the pkgdown configuration file, `pkgdown/_pkgdown.yml` or
  `_pkgdown.yml`.
- Always re-document the package after changing a roxygen2 comment.
- Use
  [`pkgdown::check_pkgdown()`](https://pkgdown.r-lib.org/reference/check_pkgdown.html)
  to check that all topics are included in the reference index.

### `NEWS.md`

- Every user-facing change should be given a bullet in `NEWS.md`.
- Changes that shouldn’t get a bullet:
  - Small documentation changes.
  - Internal refactorings.
  - Fixes to bugs introduced in the current dev version.
- Each bullet should briefly describe the change to the end user and
  mention the related issue in parentheses.
- A bullet can consist of multiple sentences but should not contain any
  newlines (i.e. DO NOT line wrap).
- If the change is related to a function, put the name of the function
  early in the bullet.
- If the change is related to an issue, include the issue number in
  parentheses.
- Only include a GitHub username if the PR was created by someone who
  isn’t an author.
- Order bullets alphabetically by function name. Put all bullets that
  don’t mention function names at the beginning.

## Specialized skills

- Do you need to deprecate a function or argument? Read the output of
  `usethis::learn_tidy_skill("deprecate")`.
- Are you adding input checking to an existing function or writing a new
  exported function? Read the output of
  `usethis::learn_tidy_skill("arg-checking")`.

## Git

- If the user asks you to commit, use markdown in the commit message,
  and don’t line wrap.
- If the commit fixes an issue, include `Fixes #num.` on its own line.
- Only push when the user explicitly requests it.

## Writing

- Use sentence case for headings.
- Use US English, unless the `Language` field in `DESCRIPTION` sets
  another language.
- Refer to the R language or environment as `\R` in roxygen2 and `**R**`
  in Markdown, R Markdown and Quarto prose.

### Proofreading

If the user asks you to proofread a file, act as an expert proofreader
and editor with a deep understanding of clear, engaging and
well-structured writing.

Work paragraph by paragraph, always starting by making a TODO list that
includes individual items for each top-level section.

Fix spelling, grammar and other minor problems without asking the user.
Label any unclear, confusing or ambiguous sentences with a FIXME
comment.

Only report what you have changed.
