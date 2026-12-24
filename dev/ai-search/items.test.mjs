import assert from 'node:assert/strict';
import test from 'node:test';
import { listItems, uploadDocument } from './items.mjs';

test('documents are uploaded as Markdown under their key', async () => {
  let file;
  await uploadDocument(async (path, options) => {
    assert.equal(path, '/items');
    assert.equal(options.method, 'POST');
    file = options.body.get('file');
  }, { key: 'index.0123456789ab.md', content: '# tidyterra' });
  assert.equal(file.name, 'index.0123456789ab.md');
  assert.equal(file.type, 'text/markdown');
  assert.equal(await file.text(), '# tidyterra');
});

test('only an existing key is accepted as a failed upload', async () => {
  const fail = status => async () => { throw Object.assign(new Error('failed'), { status }); };
  await uploadDocument(fail(409), { key: 'a', content: 'b' });
  await assert.rejects(uploadDocument(fail(403), { key: 'a', content: 'b' }), /failed/);
});

test('list all pages before syncing, even without total_pages', async () => {
  const requests = [];
  const result = await listItems(async path => {
    requests.push(path);
    return { result: [{ id: requests.length }], result_info: { total_count: 2 } };
  });
  assert.deepEqual(result, [{ id: 1 }, { id: 2 }]);
  assert.match(requests[1], /page=2&/);
});

test('incomplete listings fail before any document can be replaced', async () => {
  await assert.rejects(listItems(async () => ({ result: [] })), /Missing pagination/);
  await assert.rejects(listItems(async () => ({
    result: [], result_info: { total_count: 2 }
  })), /Incomplete item listing/);
});
