// Live acceptance probe for an Atlas deploy (thin repo MarineSensitivity/atlas PIN bump): loads the public
// Atlas in headless Chromium and prints the Scores picker's option groups, the selected layer, the legend text,
// the bundle it served and the host it fetched boot.json from. A deploy is accepted only when the groups are
// non-empty (2026-11-09: a build passed every CI gate and served an empty picker for two days).
//
// Run from a checkout that has Playwright installed (oceanmetrics/atlas):
//   cd ~/Github/oceanmetrics/atlas && node --input-type=module -e "$(cat ~/Github/MarineSensitivity/workflows/scripts/atlas_live_probe.mjs)" -- x https://marinesensitivity.org/atlas/
// GitHub Pages caches index.html for 600 s: wait until the printed bundle hash changes before trusting a probe.

import { chromium } from 'playwright';
const url = process.argv.at(-1);
const browser = await chromium.launch(); const page = await browser.newPage();
const reqs = [];
page.on('response', r => { const u = r.url(); if (/boot\.json|assets\/index-.*\.js$/.test(u)) reqs.push(r.status() + ' ' + u.replace('https://', '')); });
await page.goto(url + (url.includes('?') ? '&' : '?') + 'cb=' + Date.now(), { waitUntil: 'networkidle', timeout: 90000 }).catch(e => console.log('goto', e.message.slice(0, 120)));
await page.waitForTimeout(4000);
const info = await page.evaluate(() => {
  const sel = document.querySelector('select');
  const groups = sel ? Array.from(sel.querySelectorAll('optgroup')).map(g => g.label + ' (' + g.querySelectorAll('option').length + ')') : [];
  const legend = (document.querySelector('[class*=legend]') || {}).innerText || '';
  return { groups, selected: sel ? sel.value : null, legend: legend.replace(/\s+/g, ' ').slice(0, 80) };
});
console.log(JSON.stringify({ ...info, requests: reqs }));
await browser.close();
process.exit(info.groups.length ? 0 : 1);
