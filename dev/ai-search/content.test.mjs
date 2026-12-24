import assert from 'node:assert/strict';
import test from 'node:test';
import { SITE, documentKey, includePage, indexable, managedKey, prepareMarkdown } from './content.mjs';

test('only one pkgdown version and documentation sections are indexed', () => {
  for (const path of ['index.html', 'reference/filter.html', 'articles/faqs.html']) assert.ok(includePage(path));
  for (const path of ['dev/index.html', 'BS5/index.html', '404.html', 'news/index.html', 'reference/filter.md']) {
    assert.equal(includePage(path), false);
  }
});

test('the HTML leaves out redirects and noindex pages', () => {
  const redirect = '<meta http-equiv="refresh" content="0;url=x">';
  const hidden = '<meta content="noindex" name="robots">';
  assert.equal(indexable(redirect), false);
  assert.equal(indexable(hidden), false);
  assert.equal(indexable('<meta name="robots" content="noindex">'), false);
  assert.equal(indexable(redirect, { development: true }), false);
  assert.equal(indexable(hidden, { development: true }), true);
  assert.equal(indexable('<meta name="description" content="x"><p>noindex</p>'), true);
});

test('links lead to HTML pages and code comments do not look like headings', () => {
  const code = [
    '``` r',
    '# Keep large values',
    '  # Indented',
    `x[["a"]](b.md) |> filter(a > 1) # [no](${SITE}index.md)`,
    '#> # A tibble: 90 × 3',
    '#>       x     y',
    '```'
  ];
  const markdown = [
    '# Filter',
    `[\`faqs\`](${SITE}articles/faqs.md#raster), [other](other.md)`,
    '![Map.](figures/a.png) [terra](https://example.org/README.md "Title") [top](#value)',
    ...code
  ].join('\r\n');
  assert.equal(prepareMarkdown(markdown, 'reference/filter.html'), [
    `Source: ${SITE}reference/filter.html`,
    '',
    '# Filter',
    `[\`faqs\`](${SITE}articles/faqs.html#raster), [other](${SITE}reference/other.html)`,
    `![Map.](${SITE}reference/figures/a.png) [terra](https://example.org/README.md "Title") [top](${SITE}reference/filter.html#value)`,
    ...code.map(line => line === '# Keep large values' ? "#' Keep large values" : line),
    ''
  ].join('\n'));
  assert.throws(() => prepareMarkdown(' \n', 'index.html'), /Empty Markdown/);
});

test('development pages use development addresses', () => {
  assert.equal(
    prepareMarkdown('[Other](other.md)', 'reference/example.html', { development: true }),
    `Source: ${SITE}dev/reference/example.html\n\n[Other](${SITE}dev/reference/other.html)\n`
  );
});

test('keys change with the content and only managed keys can be removed', () => {
  const key = documentKey('reference/filter.Spat.html', 'a');
  assert.match(key, /^reference\/filter\.Spat\.[0-9a-f]{12}\.md$/);
  assert.notEqual(key, documentKey('reference/filter.Spat.html', 'b'));
  for (const managed of [key, 'index.html', 'articles/faqs.html']) assert.ok(managedKey(managed));
  for (const other of ['notes.md', 'reference/filter.md', 'dev/index.html']) assert.equal(managedKey(other), false);
});
