import assert from 'node:assert/strict';
import test from 'node:test';
import { executeSync } from './execute.mjs';

const doc = n => ({ key: `reference/p${n}.${String(n).padStart(12, '0')}.md`, content: `# ${n}` });
const failure = status => Object.assign(new Error(`failed (${status})`), { status });

// A small stand-in for the instance. Items are indexed when the sync waits.
function setup({ existing = [], onUpload = () => {}, index = () => 'completed', ...options } = {}) {
  let id = 0;
  let clock = 0;
  const items = existing.map(item => ({ source_id: 'builtin', status: 'completed', id: `old-${id++}`, ...item }));
  const calls = [];
  const waits = [];
  const cf = async (path, { method = 'GET', body } = {}) => {
    if (method === 'GET') return { result: items.map(item => ({ ...item })), result_info: { total_count: items.length } };
    if (method === 'DELETE') {
      const position = items.findIndex(item => path === `/items/${item.id}`);
      calls.push(`DELETE ${items.splice(position, 1)[0].key}`);
      return;
    }
    const key = body.get('file').name;
    calls.push(`POST ${key}`);
    onUpload(key, calls);
    items.push({ id: `new-${id++}`, key, source_id: 'builtin', status: 'queued' });
  };
  const run = documents => executeSync({
    cf, documents, uploadDelayMs: 2000, pollMs: 15000, log: () => {}, now: () => clock,
    sleep: async ms => {
      waits.push(ms);
      clock += ms;
      if (ms === 15000) for (const item of items) if (item.status === 'queued') item.status = index(item.key, calls);
    },
    ...options
  });
  return { run, items, calls, waits };
}

test('previous versions are deleted only after every new one is indexed', async () => {
  const { run, calls } = setup({ existing: [
    { key: 'reference/p1.html' }, { key: 'reference/gone.aaaaaaaaaaaa.md' },
    { key: 'notes.md' }, { key: 'reference/p2.html', source_id: 'r2:other' }
  ] });
  assert.deepEqual(await run([doc(1), doc(2)]), { uploaded: 2, deleted: 2 });
  assert.deepEqual(calls, [
    `POST ${doc(1).key}`, `POST ${doc(2).key}`,
    'DELETE reference/p1.html', 'DELETE reference/gone.aaaaaaaaaaaa.md'
  ]);
});

test('unchanged documents need no requests beyond the listing', async () => {
  const { run, calls, waits } = setup({ existing: [{ key: doc(1).key }] });
  assert.deepEqual(await run([doc(1)]), { uploaded: 0, deleted: 0 });
  assert.deepEqual([calls, waits], [[], []]);
});

test('uploads are spaced and the inventory is refreshed after each batch', async () => {
  const { run, calls, waits } = setup();
  await run(Array.from({ length: 12 }, (_, n) => doc(n)));
  assert.equal(calls.length, 12);
  assert.equal(waits.filter(ms => ms === 2000).length, 12);
});

test('a document that fails to index is replaced and tried again', async () => {
  const { run, calls } = setup({ index: (key, calls) => calls.length === 1 ? 'error' : 'completed' });
  await run([doc(1)]);
  assert.deepEqual(calls, [`POST ${doc(1).key}`, `DELETE ${doc(1).key}`, `POST ${doc(1).key}`]);
});

test('persistent indexing errors stop the sync and keep previous versions', async () => {
  const { run, items } = setup({ existing: [{ key: 'reference/p1.html' }], index: () => 'error' });
  await assert.rejects(run([doc(1)]), /after 3 attempts/);
  assert.ok(items.some(item => item.key === 'reference/p1.html'));
});

test('temporary upload failures are retried but authorization failures are not', async () => {
  for (const error of [failure(429), failure(503), new DOMException('late', 'TimeoutError')]) {
    const { run, calls } = setup({ onUpload: (key, calls) => { if (calls.length === 1) throw error; } });
    await run([doc(1)]);
    assert.equal(calls.length, 2);
  }
  const { run, calls } = setup({ onUpload: () => { throw failure(403); } });
  await assert.rejects(run([doc(1)]), /403/);
  assert.equal(calls.length, 1);
});

test('indexing that never finishes stops the sync and keeps previous versions', async () => {
  const { run, items } = setup({ existing: [{ key: 'reference/p1.html' }], index: () => 'queued', timeoutMs: 60000 });
  await assert.rejects(run([doc(1)]), /Still indexing reference\/p1\./);
  assert.ok(items.some(item => item.key === 'reference/p1.html'));
});
