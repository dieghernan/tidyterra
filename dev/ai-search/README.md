# Documentation assistant

The pkgdown site's experimental assistant uses Cloudflare AI Search instance `tidyterra-ai-search` in
namespace `default`. Its public chat component is pinned to version 0.0.43 in
`pkgdown/_pkgdown.yml`. The search API token is never sent to the browser.

Only the published site's root home page, reference and articles are indexed.
The workflow reads them from the root of the `gh-pages` branch. The HTML decides
which pages enter, so redirects and `noindex` pages stay out, and the Markdown
copy that pkgdown publishes next to each page is what gets uploaded. Links are
made absolute and lead to the HTML pages, and a `Source:` line gives each page's
address for citations. Printed R output is kept because the assistant relies on
it for its examples. Code comments that start a line change from `#` to `#'`,
because Cloudflare takes them for headings and would split the examples there.
The assistant does not run R.

## Update the index

After a successful `pkgdown-gh-pages` workflow for a released version,
`ai-search.yaml` reads the published `gh-pages` branch, updates the index and
applies the system prompt from `settings.json` after a successful sync. The
version comes from `DESCRIPTION` in the commit that was built, whether from
`main`, `release` or a tag. Development versions, such as 1.3.1.9000, never
change the index or the prompt. Automatic updates require the repository
variable `AI_SEARCH_AUTO_SYNC` to be set to `true`; the workflow can also be run
manually.

This follows pkgdown's automatic development mode. The workflow and the sync
always run from `main`, and wait until the released `tidyterra-chat.mjs`
understands Markdown keys (`pageFromKey()`); otherwise the released chat would
stop listing the sources it consulted.

Configure this repository variable and secrets before enabling automated updates:

- `AI_SEARCH_AUTO_SYNC`: set to `true` to enable updates after pkgdown deploys.
- `CLOUDFLARE_ACCOUNT_ID`: the account containing the tidyterra instance.
- `CLOUDFLARE_API_TOKEN_SEARCH`: a token with AI Search Edit and Run permissions.

Local commands, from this directory, using Node.js 24:

```sh
npm test
node sync.mjs site --dry-run
node --env-file=.env sync.mjs site
```

Here `site` is a checkout of the published `gh-pages` branch. Alternatively pass
a complete pkgdown build directory. Use the release root, not `docs/dev`, to keep
source links and version information consistent. A local `.env` may contain
`CLOUDFLARE_ACCOUNT_ID` and `CLOUDFLARE_API_TOKEN`; it is ignored by Git. Set
`AI_SEARCH_INSTANCE` to sync a test instance instead of the published one.
Dry runs write the prepared documents to the ignored `preview` directory.

Every key carries a hash of its content, for example
`reference/filter.Spat.0123456789ab.md`. Comparing keys with the remote inventory
shows what changed, so there is no manifest to store or recover. The sync:

1. Validates all documents before making any remote change.
2. Uploads the missing ones in batches of up to five, two seconds apart, and
   refreshes the inventory after each batch. Faster uploads were throttled.
3. Waits until Cloudflare reports every document as `completed`. Indexing takes
   several minutes, and the wait ends with an error after 20 minutes.
4. Deletes the versions that were replaced and the pages that no longer exist.

Previous versions stay in the index until step 4, so a failed run never leaves a
page absent. Documents that Cloudflare could not index and uploads that failed
temporarily are tried up to three times. Requests retry HTTP 429 responses up to
five times, honoring `Retry-After` with a cumulative wait budget of five minutes.
To resume after a failure, run the workflow again. To restore earlier content,
sync from a known-good pkgdown build.

## Cloudflare settings

`settings.json` records the instance settings for this prototype. The GitHub
workflow applies its system prompt and syncs documentation; it does not reconcile
other instance settings. Apply changes to the public endpoint, authorized hosts,
rate limit and MCP settings in the Cloudflare dashboard or through a supported
Cloudflare configuration command, then verify the instance settings there.
Changing `settings.json` alone does not apply those values remotely.
The public endpoint allows the published site and local preview hosts,
has a rate limit of 20 requests per minute and disables MCP. CORS is a browser
restriction, not authentication. Only public documentation belongs in this index.
The assistant's system prompt requires grounded answers, source links and an
explicit admission when the documentation is insufficient. Conversation query
rewriting is disabled in the widget to keep the first prototype's usage simple.

The widget explains that questions are processed by Cloudflare and responses can
contain mistakes. Monitor AI Search and model usage in the Cloudflare dashboard;
generation costs are separate from retrieval allowances.

The widget asks the model not to reason (`chat_template_kwargs`), which Gemma 4
does by default at a higher cost, and shows page names where an answer cites an
index key. Publish widget changes before changing the model. Builds from `main`
only update `dev/`, so a change also needs a commit to the root of `gh-pages`,
and to `release` before that branch is built again.

The widget inherits gitdevr's Bootstrap color variables, body and monospace fonts,
heading font and border radius. These stay synchronized with the site's light
and dark modes. When minimized, the chat body is inert while the visible header
controls remain available to keyboard users.

The initial upload indexed all 80 pages from the published site (276 vectors,
zero indexing errors). The first quality evaluation after the quota reset found
6 passing, 2 partial and 4 failing answers. See the
[evaluation report](evaluations/2026-10-23-review.md) and recorded API responses.
The [final evaluation](evaluations/2026-11-04-review.md) found 8 passing,
2 partial and 2 failing answers. RGB plotting, hypsometric tints and two-column
facets passed. Raster layer selection, the vector filtering example and
resolution claims around `maxcell = Inf` remain quality limitations.

`smoke.mjs` runs three public chat requests and saves responses under `preview/`.
Run it only after Cloudflare reports indexing complete. It checks HTTP responses
but does not wait for indexing or automatically validate source URLs, citations
or answer quality; inspect the saved responses.
For the full evaluation, run `node evaluate.mjs` from this directory; optionally
pass case IDs from `evaluation-cases.json` to select a subset. Follow-up case
`10-followup` requires `09-followup-base` in the same run. Each run consumes live
API quota and writes its evidence to a new timestamped directory under
`evaluations/`.

The suite contains 20 cases. Cases 01–12 retain the original questions for
comparison with the recorded evaluations. Cases 13–20 add raster layer
selection and renaming, value extraction, missing values, vector aggregation,
row binding across CRSs, categorical colors, raster coercion and CRS handling.
The [extended evaluation](evaluations/2026-11-05-review.md) covers cases 13–20
with 3 passes, 2 partial answers and 3 failures. Combined with the previous
12-case evaluation, the latest recorded results total 11 passes, 4 partial
answers and 5 failures out of 20 across two evaluation dates.

After manually reviewing recorded R blocks, `node validate-examples.mjs` executes
the selected example cases in isolated R processes, with explicit fixtures for
the conversation cases. Its process logs include actual R errors and a success
marker; failures produce a nonzero exit status. `node summarize-evaluation.mjs`
checks cited URLs and totals API-reported usage. Successful HTTP responses and
executable examples alone do not establish factual correctness.

Before publishing changes, test factual questions, a question outside the docs,
source links, keyboard operation and narrow viewports. Updating source files
does not publish the pkgdown site; the normal deployment workflow does that.
