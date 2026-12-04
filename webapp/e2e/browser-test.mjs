// End-to-end browser checks for the Saez–Zucman site: sliders, the bracket editor, presets, shareable links,
// hover tooltips, the figures, and the standalone single-file build.
//
// Usage: node webapp/e2e/browser-test.mjs <siteDir> [standaloneHtml] [--screenshots <dir>]
// (normally via `./mill webapp.browserTest`). See webcommon/e2e/harness.mjs.

import { pathToFileURL } from "node:url";
import { run } from "../../webcommon/e2e/harness.mjs";

await run(async ({ BASE, S, evalJs, go, settle, shot, stats, check, step, helpers, shotsDir, standalone }) => {
  // ---- Simulator
  await go(BASE + "#/simulator", ".stat .value");
  await evalJs(helpers);
  await step("simulator: initial revenue is zero", async () => {
    const s = await stats(); check("simulator: initial revenue is zero", s[0] === "0.00%", s);
  });
  await step("simulator: a 5% VAT raises revenue", async () => {
    await evalJs(`__set(document.getElementById('lv-vat.rate'), '0.05')`); await settle();
    const s = await stats(); check("simulator: a 5% VAT raises revenue", /^\+\d/.test(s[0]) && s[0] !== "+0.00%", s);
    const hash = await evalJs("decodeURIComponent(location.hash)");
    check("simulator: the URL carries the plan", hash.includes('"vat.rate":0.05'), hash);
    await evalJs(`__set(document.getElementById('lv-vat.rate'), '0')`); await settle();
  });
  let bracketRevenue = null;
  let sharedHash = null;
  await step("brackets: add, type a threshold, set a rate", async () => {
    await evalJs(`[...__brackets('Income tax brackets').querySelectorAll('button')].find(b => b.textContent.includes('Add bracket')).click()`);
    await settle();
    check("brackets: 'Add bracket' adds a row", (await evalJs(`__rows('Income tax brackets').length`)) === 13);
    await evalJs(`{ const rows = __rows('Income tax brackets'); const t = rows[rows.length - 1].querySelector('input[type=text]');
      __set(t, '3m', 'input'); __set(t, '3m', 'change'); }`);
    await settle();
    const ts = await evalJs(`__rows('Income tax brackets').map(r => r.querySelector('input[type=text]').value)`);
    check("brackets: a typed threshold ($3m) is kept and sorted into place",
      ts.join(",") === "$0,$77k,$165k,$315k,$400k,$600k,$1m,$2.5m,$3m,$5m,$10m,$25m,$50m", ts);
    await evalJs(`__set(__rows('Income tax brackets').find(r => r.querySelector('input[type=text]').value === '$3m')
      .querySelector('input[type=range]'), '0.6')`);
    await settle();
    const s = await stats();
    bracketRevenue = s[0];
    check("brackets: a 60% rate above $3m raises revenue", /^\+\d/.test(s[0]) && s[0] !== "+0.00%", s);
    await evalJs(`{ const t = __rows('Income tax brackets')[3].querySelector('input[type=text]'); __set(t, 'abc', 'input'); __set(t, 'abc', 'change'); }`);
    await settle();
    const restored = await evalJs(`__rows('Income tax brackets')[3].querySelector('input[type=text]').value`);
    check("brackets: an invalid threshold is rejected and restored", restored === "$315k", restored);
    sharedHash = await evalJs("location.hash");
    await shot("simulator-brackets");
  });
  await step("presets: loading Warren", async () => {
    await evalJs(`{ const sel = document.querySelector('.panel select'); sel.value = 'warren';
      sel.dispatchEvent(new Event('change', { bubbles: true })); }`);
    await settle();
    const s = await stats();
    check("presets: loading Warren gives +10.19% (health not counted)", s[0] === "+10.19%", s);
  });
  await step("links: a shared link reproduces the plan", async () => {
    await go(BASE + sharedHash, ".stat .value");
    const s = await stats();
    check("links: a shared link reproduces the plan", bracketRevenue && s[0] === bracketRevenue, { expected: bracketRevenue, got: s[0] });
  });

  // ---- Figures page
  await step("figures page", async () => {
    await go(BASE + "#/figures", ".plans-table");
    const n = await evalJs(`document.querySelectorAll('.chart svg').length`);
    check("figures: all 8 charts render", n === 8, n);
    const tabs = await evalJs(`[...document.querySelectorAll('.tabs .tab')].map(t => t.textContent)`);
    check("figures: only the Saez–Zucman tabs", tabs.join("|") === "The 2020 plans|Build your own", tabs);
    const rev = await evalJs(`[...document.querySelectorAll('.plans-table tbody tr')].map(r => [r.cells[0].textContent, r.cells[1].textContent])`);
    const want = { "Biden": "+1.51%", "Buttigieg": "+3.88%", "Sanders": "+2.91%", "Warren": "+3.24%" };
    const got = Object.fromEntries(rev.filter(([k]) => k in want));
    check("figures: revenue table reproduces the published figures", Object.keys(want).every((k) => got[k] === want[k]), got);
    const box = await evalJs(`(() => { const r = document.querySelector('[aria-label^="Total tax rates by income group for each plan"] svg').getBoundingClientRect();
      return [r.left + r.width * 0.85, r.top + r.height * 0.5]; })()`);
    await S("Input.dispatchMouseEvent", { type: "mouseMoved", x: box[0], y: box[1] });
    await settle();
    const tip = await evalJs(`document.querySelector('.tooltip')?.innerText ?? ''`);
    check("figures: hovering a chart shows a tooltip with every plan", ["Sanders", "Warren", "Biden", "Current law"].every((s) => tip.includes(s)), tip.split("\n").slice(0, 3));
    const totals = await evalJs(`(() => {
      const tables = [...document.querySelectorAll('details.data table')];
      const head = (t) => [...t.querySelectorAll('thead th')].map((h) => h.textContent);
      const col = (t, name) => { const j = head(t).indexOf(name); return [...t.querySelectorAll('tbody tr')].map((r) => r.cells[j].textContent); };
      const plans = tables.find((t) => head(t).includes('Current law (2018)'));
      const cur = tables.find((t) => head(t)[1] === 'Total tax');
      return plans && cur ? [col(plans, 'Current law (2018)'), col(cur, 'Total tax')] : null; })()`);
    check("figures: the by-tax table's 'Total tax' column matches the current-law curve",
      totals !== null && totals[0].length > 100 && totals[0].every((v, i) => v === totals[1][i]), totals && totals.map((c) => c.slice(-3)));
    await evalJs(`{ const sel = document.getElementById('plan-select'); sel.value = 'sanders';
      sel.dispatchEvent(new Event('change', { bubbles: true })); }`);
    await settle();
    const sub = await evalJs(`[...document.querySelectorAll('.plan-name')].map(e => e.textContent)`);
    check("figures: the plan selector updates every detail chart", sub.length >= 5 && sub.every((t) => t === "Sanders"), sub);
    await shot("figures");
    if (shotsDir) {
      await evalJs(`document.documentElement.dataset.theme = 'dark'`);
      await settle();
      await shot("figures-dark");
      await evalJs(`document.getElementById('plan-select').scrollIntoView({ block: 'center' })`);
      await settle();
      await shot("figures-plan-select-dark");
      await evalJs(`delete document.documentElement.dataset.theme`);
      await settle();
      await shot("figures-plan-select");
      await evalJs(`[...document.querySelectorAll('h2')].find((h) => h.textContent.startsWith('Long-run effects')).scrollIntoView()`);
      await settle();
      await shot("figures-longrun");
    }
  });

  // ---- Standalone single-file build
  if (standalone) {
    await step("standalone build", async () => {
      await go(pathToFileURL(standalone).href + "#/figures", ".plans-table");
      const cells = await evalJs(`[...document.querySelectorAll('.plans-table tbody tr')].map(r => r.cells[1].textContent)`);
      check("standalone: the single-file build works from disk", cells.includes("+3.24%"), cells);
    });
  }
});
