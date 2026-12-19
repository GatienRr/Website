// Stamp a static page when its public files change, independent of visit or upload time.
import { createHash } from 'node:crypto';
import { readFileSync, writeFileSync, watch } from 'node:fs';
import { dirname, join, relative, resolve, sep } from 'node:path';
import { fileURLToPath } from 'node:url';

const root = fileURLToPath(new URL('../', import.meta.url));
const page = join(root, 'index.html');
const modified = /"dateModified"\s*:\s*"(\d{4}-\d{2}-\d{2})"/;
const footer = /<time id="site-updated" [^>]*data-revision="([a-f0-9]*)"[^>]*>[^<]*<\/time>/;
const normalize = text => text.replace(/\r\n/g, '\n');

function revision(html) {
  // Exclude the two generated fields, so a second run is a no-op.
  const hash = createHash('sha256').update(normalize(html.replace(modified, '').replace(footer, '')));
  const files = new Set();
  function add(base, url) {
    if (/^(?:[a-z]+:|[/#])/i.test(url)) return;
    const path = resolve(base, url.split(/[?#]/)[0]);
    if (path.startsWith(root) && path !== page) files.add(path);
  }
  for (const [, url] of html.matchAll(/\b(?:href|src|data-cover)=["']([^"']+)["']/g)) add(root, url);
  for (const path of files) {
    const text = /\.(css|js|mjs|svg|html|json)$/i.test(path);
    const data = text ? normalize(readFileSync(path, 'utf8')) : readFileSync(path);
    hash.update('\0' + relative(root, path).split(sep).join('/') + '\0').update(data);
    if (path.endsWith('.css')) {
      for (const [, url] of data.matchAll(/url\(\s*["']?([^"')\s]+)/g)) add(dirname(path), url);
    }
  }
  return hash.digest('hex').slice(0, 24);
}

function update() {
  const html = readFileSync(page, 'utf8');
  const date = html.match(modified)?.[1];
  const previous = html.match(footer)?.[1];
  if (!date || previous === undefined) throw new Error('Missing dateModified or #site-updated in index.html');
  const current = revision(html);
  const day = previous === current ? date :
    new Intl.DateTimeFormat('sv-SE', { timeZone: 'Europe/Paris' }).format(new Date());
  const label = new Intl.DateTimeFormat('en-US', { month: 'long', year: 'numeric', timeZone: 'UTC' })
    .format(new Date(day));
  const result = html.replace(modified, '"dateModified": "' + day + '"')
    .replace(footer, '<time id="site-updated" datetime="' + day.slice(0, 7) +
      '" data-revision="' + current + '">' + label + '</time>');
  // Keep the sitemap on the same day as the page metadata.
  const map = join(root, 'sitemap.xml');
  const listed = readFileSync(map, 'utf8');
  const dated = listed.replace(/<lastmod>[^<]*<\/lastmod>/, '<lastmod>' + day + '</lastmod>');
  if (dated !== listed) {
    if (process.argv.includes('--check')) throw new Error('Run node scripts/update-date.mjs');
    writeFileSync(map, dated);
    console.log('Updated sitemap.xml:', day);
  }
  if (result === html) return console.log('Up to date:', day);
  if (process.argv.includes('--check')) throw new Error('Run node scripts/update-date.mjs');
  writeFileSync(page, result);
  console.log('Updated index.html:', day);
}

update();

// Optional for live editing outside a Codex session. Stop with Ctrl+C.
if (process.argv.includes('--watch')) {
  let timer;
  watch(root, { recursive: true }, () => {
    clearTimeout(timer);
    timer = setTimeout(() => {
      try { update(); } catch (error) { console.error(error.message); }
    }, 350);
  });
}
