export async function listItems(cf) {
  const existing = [];
  for (let page = 1; ; page++) {
    const body = await cf(`/items?source=builtin&page=${page}&per_page=50`);
    const result = body.result ?? body;
    const batch = Array.isArray(result) ? result : result.items;
    if (!Array.isArray(batch)) throw new Error('Unrecognized item listing; refusing to sync.');
    existing.push(...batch);
    const info = body.result_info ?? result.result_info;
    if (!info || !Number.isInteger(info.total_count)) {
      throw new Error('Missing pagination information; refusing to sync.');
    }
    if (existing.length >= info.total_count) break;
    if (!batch.length) throw new Error('Incomplete item listing; refusing to sync.');
  }
  return existing;
}

export async function uploadDocument(cf, { key, content }) {
  const body = new FormData();
  body.append('file', new Blob([content], { type: 'text/markdown' }), key);
  try {
    await cf('/items', { method: 'POST', body });
  } catch (error) {
    // The key identifies the content, so an existing key is the same document,
    // for example after an upload whose response was lost.
    if (error.status !== 409) throw error;
  }
}

export async function deleteItem(cf, item) {
  await cf(`/items/${encodeURIComponent(item.id)}`, { method: 'DELETE' });
}
