// End-to-end browser checks for the general model's site: the country picker, the bracket editor, presets,
// shareable links, every country at current law, and the standalone single-file build.
//
// Usage: node general/webapp/e2e/browser-test.mjs <siteDir> [standaloneHtml] [--screenshots <dir>]
// (normally via `./mill general.webapp.browserTest`). See webcommon/e2e/harness.mjs.

import { pathToFileURL } from "node:url";
import { run } from "../../../webcommon/e2e/harness.mjs";

await run(async ({ BASE, evalJs, go, settle, shot, stats, check, step, helpers, sleep, standalone }) => {
  const pickSelect = (sel, v) => evalJs(`{ const s = document.querySelector(${JSON.stringify(sel)}); s.value = ${JSON.stringify(v)};
    s.dispatchEvent(new Event('change', { bubbles: true })); }`);
  let countryHash = null, countryRevenue = null;
  await step("countries: France by default, current law raises nothing", async () => {
    await go(BASE, ".stat .value");
    await evalJs(helpers);
    const s = await stats();
    check("countries: France by default, current law raises nothing",
      s[0] === "0.00%" && (await evalJs(`document.getElementById('country-select').value`)) === "FR", s);
    const t0 = await evalJs(`__rows('Income tax brackets').map(r => r.querySelector('input[type=text]').value)`);
    check("countries: France's thresholds are shown in euros", t0.length >= 2 && t0.every((t) => t.startsWith("€")), t0);
    const help = await evalJs(`document.getElementById('base-share-help').textContent`);
    check("countries: the base share is given for an adult's own income (France: λ = 55%; €11.3k applies from €20.7k)",
      help.includes("55% of their own pretax national income") && help.includes("applies from a pretax national income of about €20.7k"), help);
  });
  await step("countries: a 60% top-rate plan raises revenue, only at the top", async () => {
    await pickSelect(".panel select", "top60"); await settle();
    const s = await stats();
    countryRevenue = s[0];
    check("countries: a 60% top-rate plan raises revenue", /^\+\d/.test(s[0]) && s[0] !== "+0.00%", s);
    // stats: revenue, per year, bottom 50%, middle 40%, top 10%, top 1%, top 0.1%
    const deltas = await evalJs(`[...document.querySelectorAll('.stat')].slice(2).map(e => [e.querySelector('.value').textContent, e.querySelector('.delta').textContent])`);
    check("countries: the bottom 50% pays the same, the top 0.1% pays more",
      deltas[0][1].endsWith(deltas[0][0]) && !deltas[4][1].endsWith(deltas[4][0]), deltas);
    countryHash = await evalJs("location.hash");
    check("countries: the URL carries the country and the plan",
      decodeURIComponent(countryHash).includes("country=FR") && decodeURIComponent(countryHash).includes('"pit.schedule"'), countryHash);
    await shot("countries");
  });
  await step("countries: switching country resets the plan", async () => {
    await pickSelect("#country-select", "JP"); await settle();
    const s = await stats();
    const t = await evalJs(`__rows('Income tax brackets').map(r => r.querySelector('input[type=text]').value)`);
    const title = await evalJs(`[...document.querySelectorAll('h2')].map(h => h.textContent).find(h => h.startsWith('Income tax rate'))`);
    check("countries: switching to Japan shows its current law, in yen",
      s[0] === "0.00%" && t.every((x) => x.startsWith("¥")) && title.endsWith("Japan"), { s: s[0], t, title });
  });
  await step("countries: a shared link reproduces the plan", async () => {
    await go(BASE + countryHash, ".stat .value");
    const s = await stats();
    check("countries: a shared link reproduces the plan", countryRevenue && s[0] === countryRevenue, { expected: countryRevenue, got: s[0] });
    const legacy = countryHash.replace(/^#\/\?/, "#/countries?");
    await go(BASE + legacy, ".stat .value");
    const s2 = await stats();
    check("countries: a link from the earlier combined site (#/countries?…) opens too", s2[0] === countryRevenue, { legacy, got: s2[0] });
  });
  await step("countries: every country renders", async () => {
    const codes = await evalJs(`[...document.querySelectorAll('#country-select option')].map(o => o.value)`);
    const bad = [];
    for (const c of codes) {
      await pickSelect("#country-select", c); await sleep(60);
      const s = await stats();
      if (s[0] !== "0.00%" || s.some((v) => v.includes("NaN"))) bad.push([c, s]);
    }
    check(`countries: all ${codes.length} countries render at current law`, codes.length >= 30 && bad.length === 0, bad.slice(0, 3));
  });

  if (standalone) {
    await step("standalone build", async () => {
      await go(pathToFileURL(standalone).href + "#/?country=JP", ".stat .value");
      const title = await evalJs(`[...document.querySelectorAll('h2')].map(h => h.textContent).find(h => h.startsWith('Income tax rate'))`);
      check("standalone: the single-file build works from disk", title && title.endsWith("Japan"), title);
    });
  }
});
