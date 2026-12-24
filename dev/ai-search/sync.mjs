import { mkdir, readdir, readFile, writeFile } from 'node:fs/promises';
import { join, resolve } from 'node:path';
import { createCloudflareClient } from './client.mjs';
import { documentKey, includePage, indexable, prepareMarkdown } from './content.mjs';
import { executeSync } from './execute.mjs';

// Fewer pages than this means a broken build, not a smaller documentation.
const MINIMUM_PAGES = 50;

const args = process.argv.slice(2);
const root = resolve(args.find(arg => !arg.startsWith('--')) || '../../docs');
const dryRun = args.includes('--dry-run');
const development = args.includes('--development');

async function pages() {
  const paths = ['index.html'];
  for (const section of ['reference', 'articles']) {
    for (const name of await readdir(join(root, section))) paths.push(`${section}/${name}`);
  }
  return paths.filter(includePage).sort();
}

// Validate and prepare the entire tree before making remote changes.
const documents = [];
for (const path of await pages()) {
  const file = join(root, path);
  if (!indexable(await readFile(file, 'utf8'), { development })) continue;
  const markdown = await readFile(file.replace(/\.html$/, '.md'), 'utf8');
  const content = prepareMarkdown(markdown, path, { development });
  documents.push({ path, key: documentKey(path, content), content });
}

if (
  documents.length < MINIMUM_PAGES ||
  !documents.some(doc => doc.path === 'index.html') ||
  !documents.some(doc => doc.path.startsWith('reference/'))
) {
  throw new Error(
    `Expected a complete pkgdown tree, but found ${documents.length} indexable pages.`
  );
}

if (dryRun) {
  await mkdir('preview', { recursive: true });
  await writeFile('preview/documents.json', JSON.stringify(documents, null, 2));
  console.log(`Validated ${documents.length} documents from ${root}. No remote changes.`);
} else {
  const { CLOUDFLARE_ACCOUNT_ID: account, CLOUDFLARE_API_TOKEN: token } = process.env;
  if (!account || !token) {
    throw new Error('Set CLOUDFLARE_ACCOUNT_ID and CLOUDFLARE_API_TOKEN.');
  }
  const maxUploads = Number(process.env.AI_SEARCH_MAX_UPLOADS ?? 5);
  if (!Number.isSafeInteger(maxUploads) || maxUploads < 1 || maxUploads > 5) {
    throw new Error('AI_SEARCH_MAX_UPLOADS must be an integer from 1 to 5.');
  }

  const instance = process.env.AI_SEARCH_INSTANCE ?? 'tidyterra-ai-search';
  const base = `https://api.cloudflare.com/client/v4/accounts/${account}/ai-search/namespaces/default/instances/${instance}`;
  const cf = createCloudflareClient(base, token);
  const { uploaded, deleted } = await executeSync({ cf, documents, maxUploads });
  console.log(`Index complete: ${documents.length} documents, ${uploaded} uploaded, ${deleted} deleted.`);
}
