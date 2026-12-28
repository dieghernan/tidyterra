import assert from 'node:assert/strict';
import { readFile } from 'node:fs/promises';
import { test } from 'node:test';
import {
  failureNotice, observeChatSources, pageFromKey, pageLink, protectMarkdown, sourceRoot, withoutFailures,
  withoutReasoning
} from '../../pkgdown/assets/tidyterra-chat.mjs';

test('links chat sources to the published documentation', () => {
  assert.equal(sourceRoot, 'https://dieghernan.github.io/tidyterra/');
  assert.equal(
    new URL('reference/geom_spatraster.html', sourceRoot).href,
    'https://dieghernan.github.io/tidyterra/reference/geom_spatraster.html'
  );
});

test('index keys and Markdown addresses lead to the HTML pages', () => {
  assert.equal(pageFromKey('index.0123456789ab.md'), 'index.html');
  assert.equal(pageFromKey('reference/filter.Spat.0123456789ab.md'), 'reference/filter.Spat.html');
  assert.equal(pageFromKey('articles/faqs.html'), 'articles/faqs.html');
  for (const key of ['reference/filter.Spat.md', 'dev/index.html', 'notes.txt', undefined]) {
    assert.equal(pageFromKey(key), null);
  }
  assert.equal(pageLink(sourceRoot + 'reference/filter.Spat.0123456789ab.md#value'), sourceRoot + 'reference/filter.Spat.html#value');
  assert.equal(pageLink(sourceRoot + 'articles/faqs.md'), sourceRoot + 'articles/faqs.html');
  assert.equal(pageLink('https://example.org/README.md'), 'https://example.org/README.md');
});

test('citations show page names instead of index keys', () => {
  const key = 'reference/filter.Spat.0123456789ab.md';
  const page = sourceRoot + 'reference/filter.Spat.html';
  const link = { type: 'link', label: 'reference/filter.Spat', href: page };
  for (const [content, rest] of [
    ['[' + key + '](' + page + ')', ''],
    ['[[' + key + '](' + page + ')]', '[]'],
    ['[' + key + ']', ''],
    ['[[' + key + ']]', '[]'],
    ['`' + key + '`', ''],
    ['See ' + key + '.', 'See .']
  ]) {
    const { text, tokens, prefix } = protectMarkdown(content);
    assert.deepEqual(tokens, [link], content);
    assert.equal(text.replace(prefix + '0END', ''), rest);
  }
  assert.equal(protectMarkdown('[[' + key + '], [index.0123456789ab.md]]').tokens[1].label, 'tidyterra overview');
  assert.equal(protectMarkdown('[filter.Spat.0123456789ab.md](' + page + ')').tokens[0].label, 'filter.Spat');
  assert.equal(protectMarkdown('[filter.Spat.0123456789ab.md]').text, 'filter.Spat');
  assert.equal(pageLink(sourceRoot + 'reference/filter.Spat.0123456789ab.html'), page);
  assert.deepEqual(protectMarkdown('```r\n# ' + key + '\n```').tokens, [{ type: 'block', text: '# ' + key }]);
});

test('questions are sent with reasoning disabled', () => {
  const body = { messages: [{ role: 'user', content: 'q' }], stream: true };
  assert.deepEqual(withoutReasoning(body), { ...body, chat_template_kwargs: { enable_thinking: false } });
});

test('failures hide technical errors and offer the search first at the usage limit', () => {
  const limit = failureNotice('HTTP error! status: 429');
  assert.match(limit.text, /usage limit/);
  assert.deepEqual(limit.actions, ['search', 'retry']);
  for (const error of ['HTTP error! status: 500', 'Failed to fetch', '']) {
    const { text, actions } = failureNotice(error);
    assert.doesNotMatch(text, /HTTP|fetch|limit/);
    assert.deepEqual(actions, ['retry', 'search']);
  }
});

test('a failed answer leaves the conversation together with its question', () => {
  const messages = ['q1', 'a1', 'q2', 'failed', 'q3', 'a3'];
  assert.deepEqual(withoutFailures(messages, item => item === 'failed'), ['q1', 'a1', 'q3', 'a3']);
  assert.deepEqual(withoutFailures(['q1', 'failed'], item => item === 'failed'), []);
});

test('system prompt cites the published documentation, not the dev site', async () => {
  const settings = JSON.parse(
    await readFile(new URL('./settings.json', import.meta.url), 'utf8')
  );
  assert.match(settings.system_prompt_ai_search, /https:\/\/dieghernan\.github\.io\/tidyterra\//);
  assert.doesNotMatch(settings.system_prompt_ai_search, /tidyterra\/dev\//);
});

test('AI Search workflow deploys the published docs and repository prompt', async () => {
  const workflow = await readFile(
    new URL('../../.github/workflows/ai-search.yaml', import.meta.url),
    'utf8'
  );
  const workflowRun = workflow.split(/^  workflow_run:.*\n/m)[1]?.split('\n\npermissions:')[0];
  assert.ok(workflowRun);
  assert.doesNotMatch(workflowRun, /branches:/);
  assert.match(workflow, /vars\.AI_SEARCH_AUTO_SYNC == 'true'/);
  assert.match(workflow, /cf ai-search update tidyterra-ai-search --namespace default --system-prompt-ai-search "\$prompt" > \/dev\/null\n/);
  assert.equal(workflow.split("if: ${{ steps.release.outputs.ready == 'true' }}").length, 4);
  assert.match(workflow, /is not a release\. The index was not changed/);
  assert.ok(workflow.indexOf('      - name: Sync Cloudflare AI Search') < workflow.indexOf('      - name: Update AI Search assistant prompt'));
  assert.match(workflow, /run: node sync\.mjs site\n/);
  assert.match(workflow, /AI_SEARCH_MAX_UPLOADS: '5'/);
  assert.doesNotMatch(workflow, /site\/dev|--development/);
});

test('protects underscores in Markdown links without rewriting code examples', () => {
  const url = 'https://example.test/geom_spatraster.html';
  const link = '[`geom_spatraster()`](' + url + ')';
  const { text, tokens, prefix } = protectMarkdown(link + ' and `' + url + '`.');
  assert.equal(text, prefix + '0END and ' + prefix + '1END.');
  assert.deepEqual(tokens, [
    { type: 'link', label: 'geom_spatraster()', href: url },
    { type: 'inline', text: url }
  ]);
  assert.deepEqual(protectMarkdown('```r\n' + link + '\n```').tokens, [
    { type: 'block', text: link }
  ]);
});

test('preserves code underscores, Markdown characters and indentation literally', () => {
  const code = 'r_name <- "\u003cscript\u003e"\n  geom_spatraster(data = r_name) # **literal**';
  const result = protectMarkdown('`r_name`\n\n```r\n' + code + '\n```\n\n_after_');
  assert.equal(result.text, result.prefix + '1END\n\n' + result.prefix + '0END\n\n_after_');
  assert.deepEqual(result.tokens, [
    { type: 'block', text: code },
    { type: 'inline', text: 'r_name' }
  ]);
});

test('observes split SSE sources and forwards the original stream', async () => {
  const chunks = [{ item: { key: 'reference/geom_spatraster.html' } }];
  const sse = 'event: chunks\r\ndata: ' + JSON.stringify(chunks) + '\r\n\r\n' +
    'data: {"choices":[{"delta":{"content":"Café"}}]}\n\ndata: [DONE]\n\n';
  const bytes = new TextEncoder().encode(sse);
  const stream = new ReadableStream({
    start(controller) {
      for (const byte of bytes) controller.enqueue(Uint8Array.of(byte));
      controller.close();
    }
  });
  const found = [];
  const observed = observeChatSources(stream, items => found.push(items));
  assert.equal(await new Response(observed).text(), sse);
  assert.deepEqual(found, [chunks]);
});
