import { createHash } from 'node:crypto';

export const SITE = 'https://dieghernan.github.io/tidyterra/';

const PAGE = '(?:index|(?:reference|articles)/[^/]+)';
const MANAGED = new RegExp(`^${PAGE}\\.(?:html|[0-9a-f]{12}\\.md)$`);

export function includePage(path) {
  return new RegExp(`^${PAGE}\\.html$`).test(path);
}

// Files that this sync names. The HTML keys of earlier versions count too, so
// that they are removed once their Markdown replacements are indexed.
export function managedKey(key) {
  return MANAGED.test(key);
}

// The published HTML decides which pages are indexed: redirects stay out and,
// except on the development site, so do noindex pages.
export function indexable(html, { development = false } = {}) {
  const has = pattern => (html.match(/<meta\b[^>]*>/gi) ?? []).some(tag => pattern.test(tag));
  if (has(/http-equiv=["']?refresh\b/i)) return false;
  return development ||
    !has(/^(?=[^>]*name=["']?robots\b)(?=[^>]*noindex)/i);
}

// Prepares the Markdown copy that pkgdown publishes next to each page. Links
// become absolute and lead to HTML pages, because the assistant cites them.
// Cloudflare splits documents at lines that look like headings, even inside code
// blocks, so "# comment" becomes "#' comment" there: examples stay whole and the
// code still runs. The rest of the code, including R output, is not changed.
export function prepareMarkdown(markdown, path, { development = false } = {}) {
  if (!markdown.trim()) throw new Error(`Empty Markdown copy of ${path}`);
  const url = new URL(path, development ? `${SITE}dev/` : SITE).href;

  const resolveLink = (match, href) => {
    if (!URL.canParse(href, url)) return match;
    const target = new URL(href, url);
    if (target.href.startsWith(SITE)) target.pathname = target.pathname.replace(/\.md$/, '.html');
    return `](${target.href}`;
  };

  let fence = '';
  const lines = markdown.replaceAll('\r\n', '\n').trim().split('\n').map(line => {
    const mark = /^\s*(`{3,}|~{3,})/.exec(line)?.[1];
    if (mark && !fence) {
      fence = mark;
      return line;
    }
    if (fence) {
      if (mark?.startsWith(fence) && line.trim() === mark) fence = '';
      return line.replace(/^#{1,6}(?=\s|$)/, "#'");
    }
    return line.replace(/\]\(([^()\s]+)(?=[)\s])/g, resolveLink);
  });

  return `Source: ${url}\n\n${lines.join('\n')}\n`;
}

// The key carries the content's hash, so comparing keys is enough to know what
// changed and a new version never collides with the one it replaces.
export function documentKey(path, content) {
  const hash = createHash('sha256').update(content, 'utf8').digest('hex').slice(0, 12);
  return path.replace(/\.html$/, `.${hash}.md`);
}
