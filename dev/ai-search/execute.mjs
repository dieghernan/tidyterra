import { setTimeout as delay } from 'node:timers/promises';
import { deleteItem, listItems, uploadDocument } from './items.mjs';
import { managedKey } from './content.mjs';

function temporary(error) {
  return error.name === 'TimeoutError' || error instanceof TypeError ||
    error.status === 429 || error.status >= 500;
}

// Uploads the documents that are missing, waits until Cloudflare has indexed
// all of them and only then removes the versions that they replace, so no page
// is ever absent. An interrupted run is resumed by running it again.
export async function executeSync({
  cf,
  documents,
  maxUploads = 5,
  maxAttempts = 3,
  uploadDelayMs = 2000,
  pollMs = 15000,
  timeoutMs = 20 * 60 * 1000,
  sleep = delay,
  now = Date.now,
  log = console.log
}) {
  const wanted = new Set(documents.map(doc => doc.key));
  const attempts = new Map();
  // The inventory may lag behind the requests that already succeeded.
  const accepted = new Set();
  const removed = new Set();
  let deadline = now() + timeoutMs;
  let reported;

  for (;;) {
    // Refresh the remote inventory before each batch.
    const items = new Map((await listItems(cf))
      .filter(item => item.source_id === 'builtin' && !removed.has(item.id))
      .map(item => [item.key, item]));
    const missing = documents.filter(doc =>
      items.has(doc.key) ? items.get(doc.key).status === 'error' : !accepted.has(doc.key));

    if (!missing.length) {
      const indexing = documents.filter(doc => items.get(doc.key)?.status !== 'completed');
      if (!indexing.length) break;
      if (now() >= deadline) {
        throw new Error(
          `Still indexing ${indexing.map(doc => doc.key).join(', ')}. Previous versions were kept.`
        );
      }
      if (indexing.length !== reported) log(`Waiting for ${indexing.length} documents to be indexed.`);
      reported = indexing.length;
      await sleep(pollMs);
      continue;
    }

    log(`${missing.length} documents to upload, ${documents.length - missing.length} present.`);
    // Small, spaced batches: Cloudflare throttled faster uploads.
    for (const doc of missing.slice(0, maxUploads)) {
      const attempt = (attempts.get(doc.key) ?? 0) + 1;
      if (attempt > maxAttempts) {
        throw new Error(
          `Could not index ${doc.key} after ${maxAttempts} attempts. Previous versions were kept.`
        );
      }
      attempts.set(doc.key, attempt);
      if (items.has(doc.key)) {
        await deleteItem(cf, items.get(doc.key));
        removed.add(items.get(doc.key).id);
        accepted.delete(doc.key);
      }
      try {
        await uploadDocument(cf, doc);
        accepted.add(doc.key);
        log(`Uploaded ${doc.key}`);
      } catch (error) {
        if (!temporary(error)) throw error;
        log(`Upload of ${doc.key} failed (attempt ${attempt}/${maxAttempts}): ${error.message}`);
      }
      await sleep(uploadDelayMs);
    }
    deadline = now() + timeoutMs;
  }

  let deleted = 0;
  for (const item of await listItems(cf)) {
    if (item.source_id !== 'builtin' || !item.id || !managedKey(item.key) || wanted.has(item.key)) continue;
    await deleteItem(cf, item);
    deleted++;
    log(`Deleted ${item.key}`);
  }
  return { uploaded: attempts.size, deleted };
}
