// End-to-end: the plan editor, compiled from F# to WasmGC (dist/PlanEditor.wasm), runs in a real Chromium.  It draws everything on one canvas, so it is driven by keys and pointer events,
// and judged by what it keeps (localStorage), what it puts on the clipboard and what it draws.  The logic itself is checked by tests/PlanEditor.Session under .NET.
//   bash build/build.sh && node tests/e2e/editor.mjs [shots-dir]
import { readFileSync, writeFileSync } from 'node:fs';
import { fileURLToPath } from 'node:url';
import { serve, launch, checker } from '@fsharp-wasm/runtime/testing';

const shots = process.argv[2];
const { server, base } = await serve(fileURLToPath(new URL('../../dist', import.meta.url)));
const { check, failures } = checker();
const { browser, page, errors } = await launch();

const PREFIX = 'fsharp-wasm.plan-editor/';
const kept = () => page.evaluate((prefix) => {
  const index = JSON.parse(localStorage.getItem(prefix + 'projects') ?? 'null');
  if (!index) return null;
  const list = index.body ?? index.data ?? index;
  return { raw: localStorage.getItem(prefix + 'project/' + list.current) ?? '', current: list.current, count: list.items.length };
}, PREFIX);
const quiet = () => page.waitForTimeout(1200);   // the autosave waits 700 ms
const press = async (...keys) => { for (const k of keys) { await page.keyboard.press(k); await page.waitForTimeout(40); } };
const type = async (text) => {
  const lines = text.split('\n');
  for (let i = 0; i < lines.length; i++) {
    if (i) await press('Enter');
    if (lines[i]) await page.keyboard.type(lines[i], { delay: 8 });
  }
  await page.waitForTimeout(80);
};
// a key of a keyboard with another layout: Playwright inserts such a character without a key, a German keyboard presses it
const layoutKey = (key) => page.evaluate((k) => document.getElementById('gfx').dispatchEvent(new KeyboardEvent('keydown', { key: k, bubbles: true, cancelable: true })), key);
const picture = async (name) => { await page.waitForTimeout(250); if (shots) await page.screenshot({ path: `${shots}/${name}.png` }); };

const open = async () => {
  await page.goto(`${base}/site/`);
  await page.waitForFunction(() => document.getElementById('status-banner').hidden || /✗|Error/.test(document.getElementById('status')?.textContent ?? ''), null, { timeout: 30000 });
  await page.waitForTimeout(600);
};

try {
  await page.context().grantPermissions(['clipboard-read', 'clipboard-write'], { origin: base });
  await page.setViewportSize({ width: 1280, height: 800 });
  await open();
  check('the module loads', await page.evaluate(() => document.getElementById('status-banner').hidden), await page.textContent('#status'));
  await quiet();
  let state = await kept();
  check('the first start makes and keeps the welcome document', state?.count === 1 && state.raw.includes('Welcome to the plan editor'), JSON.stringify(state)?.slice(0, 120));
  await picture('1-welcome');

  // into the source, and type a document over the welcome text
  await page.mouse.click(300, 115);
  await press('Control+a');
  await type('# Plan\n\n## Goals\n\nShip the compiler in March.\n\n- [ ] tag it\nwrite the notes');
  await quiet();
  state = await kept();
  check('what is typed is kept, the list continued', state.raw.includes('Ship the compiler in March.') && state.raw.includes('- [ ] write the notes'), state.raw.slice(0, 200));

  // comment on "March"
  await press('Control+Home', 'ArrowDown', 'ArrowDown', 'ArrowDown', 'ArrowDown', 'End', 'ArrowLeft');
  for (let i = 0; i < 5; i++) await press('Shift+ArrowLeft');
  await press('Control+m');
  await type('Give a date: 3 M');
  await layoutKey('ä');
  await type('rz, not "soon"');
  await picture('2-composing');
  await press('Control+Enter');
  await quiet();
  state = await kept();
  check('the comment is kept on its passage, with what the keyboard made', state.raw.includes('"March"') && state.raw.includes('3 März'), state.raw.slice(-300));
  await picture('3-commented');

  // a reply, and the tree opened to show it (the buttons of the card are at the foot of the comment column)
  await page.mouse.click(997, 747);
  await type('Which time zone?');
  await press('Control+Enter');
  await page.mouse.click(940, 240);
  await quiet();
  state = await kept();
  check('a reply is kept, and the tree shows it', state.raw.includes('Which time zone?'), state.raw.slice(-200));
  await picture('3b-reply');

  await press('Control+Shift+C');
  await page.waitForTimeout(300);
  const bundle = await page.evaluate(() => navigator.clipboard.readText());
  check('the review for the AI is on the clipboard', bundle.includes('⟦C1⟧March⟦/C1⟧') && bundle.includes('Instruction: Give a date'), bundle.slice(0, 200));

  await page.evaluate((text) => navigator.clipboard.writeText(text),
    '<document>\n# Plan\n\n## Goals\n\nShip the compiler on 3 March.\n\n- [ ] tag it\n- [ ] write the notes\n</document>\n<answers>\nC1: dated\n</answers>\n');
  await press('Control+Shift+V');
  await page.waitForTimeout(400);
  await picture('4-answer');
  await press('Enter');
  await quiet();
  state = await kept();
  check('the answer is applied and the comment is done', state.raw.includes('on 3 March.') && state.raw.includes('"done"'), state.raw.slice(-300));
  await press('Control+z');
  await quiet();
  state = await kept();
  check('one undo takes the revision back', !state.raw.includes('on 3 March.') && state.raw.includes('"open"'), state.raw.slice(-300));
  await press('Control+y');

  await press('Control+k');
  await type('export');
  await picture('5-palette');
  await press('Enter');
  await picture('6-export');
  await press('Escape', 'Control+2');
  await picture('7-preview');
  await press('Control+0', 'F1');
  await picture('8-help');
  await press('Escape');
  await quiet();

  const before = (await kept()).raw;
  await open();
  await quiet();
  state = await kept();
  check('a reload opens the same document with its comments', state.raw === before && state.count === 1, state.raw.slice(0, 120));
  await picture('9-reloaded');

  // a second tab of the same origin: what one types, the other has, over the Ghost protocol
  const [other] = await Promise.all([page.waitForEvent('popup'), page.evaluate((url) => { window.open(url, '_blank'); }, `${base}/site/`)]);
  other.on('pageerror', (e) => errors.push(e.message));
  other.on('console', (m) => { if (m.type() === 'error') errors.push(m.text()); });
  await other.setViewportSize({ width: 1280, height: 800 });
  await other.waitForFunction(() => document.getElementById('status-banner').hidden, null, { timeout: 30000 });
  await other.waitForTimeout(800);
  const typeInto = async (tab, text) => {
    await tab.bringToFront();
    await tab.mouse.click(300, 115);
    await tab.keyboard.press('Control+End');
    await tab.keyboard.type(text, { delay: 8 });
    await tab.waitForTimeout(300);
  };
  // what a tab has, read from the tab itself: the review it puts on the clipboard
  const has = async (tab) => {
    await tab.bringToFront();
    await tab.keyboard.press('Control+Shift+C');
    await tab.waitForTimeout(300);
    return tab.evaluate(() => navigator.clipboard.readText());
  };
  await typeInto(other, ' from the second tab');
  const first = await has(page);
  check('what is typed in a second tab reaches the first', first.includes('from the second tab'), first.slice(0, 300));
  await typeInto(page, ', and back from the first');
  const second = await has(other);
  check('and back', second.includes('from the second tab, and back from the first'), second.slice(0, 300));
  if (shots) await other.screenshot({ path: `${shots}/9b-second-tab.png` });
  await other.close();
  await page.bringToFront();
  await quiet();
  state = await kept();
  check('both keep the same document', state.raw.includes('from the second tab, and back from the first') && state.count === 1, state.raw.slice(0, 300));

  // a Word document with comments, through the browser's own file dialog
  const chooser = page.waitForEvent('filechooser');
  await page.keyboard.press('Control+o');
  await (await chooser).setFiles(fileURLToPath(new URL('../fixtures/review.docx', import.meta.url)));
  await page.waitForTimeout(600);
  await quiet();
  state = await kept();
  check('a Word document is imported with its text', state.raw.includes('# Rollout') && state.raw.includes('We ship the editor **next month** to the team.'), state.raw.slice(0, 400));
  check('and with its comments on their passages', state.raw.includes('Ann: Name the date.') && state.raw.includes('Bob: One day is enough.') && state.raw.includes('two days'), state.raw.slice(0, 600));
  if (shots) await page.screenshot({ path: `${shots}/9c-word.png` });

  // the Word file goes back out: unchanged as the very file, changed with its changes tracked
  const downloaded = async (act) => {
    const waiting = page.waitForEvent('download');
    await act();
    const file = await waiting;
    return { name: file.suggestedFilename(), bytes: readFileSync(await file.path()) };
  };
  const asWord = () => downloaded(async () => {
    await press('Control+k');
    await page.waitForTimeout(200);
    await page.keyboard.type('Download as Word');
    await page.waitForTimeout(200);
    await page.keyboard.press('Enter');
  });
  const same = await asWord();
  const original = readFileSync(fileURLToPath(new URL('../fixtures/review.docx', import.meta.url)));
  check('unchanged, the Word file goes back out byte for byte', same.name === 'review.docx' && same.bytes.equals(original), `${same.name} ${same.bytes.length} ${original.length}`);
  await page.mouse.click(300, 400);
  await press('Control+End');
  await press('Enter', 'Enter');
  await page.keyboard.type('Ship it.');
  await quiet();
  const changed = await asWord();
  await quiet();
  check('changed, the change is tracked in it', changed.bytes.includes('<w:ins ') && changed.bytes.includes('Ship it.') && changed.bytes.includes('w:author="Plan editor"'), `${changed.bytes.length}`);
  if (shots) writeFileSync(`${shots}/review-revised.docx`, changed.bytes);

  // and a PDF with annotations
  const pdf = page.waitForEvent('filechooser');
  await page.keyboard.press('Control+o');
  await (await pdf).setFiles(fileURLToPath(new URL('../fixtures/review.pdf', import.meta.url)));
  await page.waitForTimeout(600);
  await quiet();
  state = await kept();
  check('a PDF is imported with its text and its annotations', state.raw.includes('- write the guide') && state.raw.includes('Bob: Remove this.'), state.raw.slice(0, 600));
  if (shots) await page.screenshot({ path: `${shots}/9d-pdf.png` });

  // a picture the document carries with it is drawn; one from elsewhere is not fetched unasked
  const fetched = [];
  page.on('request', (r) => { if (r.url().includes('example.invalid')) fetched.push(r.url()); });
  // pixels of the picture's colour on the canvas
  const magenta = () => page.evaluate(() => {
    const c = document.getElementById('gfx'), d = c.getContext('2d').getImageData(0, 0, c.width, c.height).data;
    let n = 0;
    for (let i = 0; i < d.length; i += 4) if (d[i] === 255 && d[i + 1] === 0 && d[i + 2] === 255) n++;
    return n;
  });
  const data = await page.evaluate(() => {
    const c = Object.assign(document.createElement('canvas'), { width: 240, height: 120 });
    Object.assign(c.getContext('2d'), { fillStyle: '#f0f' }).fillRect(0, 0, 240, 120);
    return c.toDataURL();
  });
  const paste = async (text) => { await page.evaluate((t) => navigator.clipboard.writeText(t), text); await press('Control+v'); await page.waitForTimeout(400); };
  await page.mouse.click(300, 400);
  await press('Control+End');
  await paste(`\n\n## Jump target\n\n${'A line of filler.\n\n'.repeat(30)}![a chart](${data})\n\n![a logo](https://example.invalid/logo.png)\n\n[back to the target](#jump-target)`);
  await quiet();
  await page.mouse.move(680, 450);
  await page.mouse.wheel(0, 6000);
  await page.waitForTimeout(600);
  check('a picture in the document is drawn', await magenta() > 1000, String(await magenta()));
  check('a picture from elsewhere is not fetched unasked', fetched.length === 0, fetched.join(' '));
  await picture('9e-picture');

  // the plan as paper, its picture in it
  const paper = await downloaded(() => press('Control+Shift+E'));
  check('Ctrl+Shift+E downloads the plan as a PDF with its picture and bookmarks',
    paper.name.endsWith('.pdf') && paper.bytes.subarray(0, 8).toString() === '%PDF-1.4' && paper.bytes.includes('/Subtype /Image') && paper.bytes.includes('/Type /Outlines'), `${paper.name} ${paper.bytes.length}`);
  if (shots) writeFileSync(`${shots}/plan.pdf`, paper.bytes);
  // a link to a heading of the document leads there: the preview leaves the end
  await page.mouse.click(549, 747);
  await page.waitForTimeout(600);
  check('a link to a heading scrolls to it', await magenta() === 0, String(await magenta()));
  await picture('9f-followed');
  await page.mouse.move(680, 450);
  await page.mouse.wheel(0, 6000);
  await page.waitForTimeout(400);

  await page.setViewportSize({ width: 390, height: 780 });
  await page.waitForTimeout(400);
  await picture('10-phone');
  await page.mouse.click(168, 74);   // the preview alone
  await page.mouse.move(195, 450);
  await page.mouse.wheel(0, 8000);
  await page.waitForTimeout(600);
  check('on a phone the picture fits the preview', await magenta() > 1000, String(await magenta()));
  await picture('11-phone-preview');

  // columns and boxes: drawn in the preview, and kept in the web page
  await page.setViewportSize({ width: 1280, height: 800 });
  await press('Control+0');
  await page.mouse.click(300, 400);
  await press('Control+End');
  await paste('\n\n## Who\n\n::: columns\n::: box round fill=#eef2ff\n**Teacher** enters marks.\n:::\n::: box ellipse fill=#dafbe1\nCollect\n:::\n::: box diamond stroke=#d29922 width=1\nCheck?\n:::\n:::');
  await quiet();
  await page.mouse.move(680, 450);
  await page.mouse.wheel(0, 8000);
  await page.waitForTimeout(600);
  await picture('12-columns');
  await press('Control+2');   // the preview alone is wide enough for them to stand side by side
  await page.mouse.move(400, 450);
  await page.mouse.wheel(0, 8000);
  await page.waitForTimeout(600);
  await picture('13-columns-wide');
  const web = await downloaded(async () => {
    await press('Control+k');
    await page.waitForTimeout(200);
    await page.keyboard.type('Download as web page');
    await page.waitForTimeout(200);
    await page.keyboard.press('Enter');
  });
  check('the plan goes out as a web page, its columns and shapes in it',
    web.name.endsWith('.html') && ['<div class="columns">', '<ellipse ', '<polygon ', 'background:#eef2ff'].every((part) => web.bytes.includes(part)), `${web.name} ${web.bytes.length}`);
  if (shots) writeFileSync(`${shots}/plan.html`, web.bytes);

  // a diagram: boxes arranged by their links, in the preview and on paper
  await press('Control+0');
  await page.mouse.click(300, 400);
  await press('Control+End');
  await paste('\n\n## Flow\n\n::: diagram\n::: box round name=draft fill=#eef2ff\nDraft the plan\n:::\n::: box diamond name=check\nComments?\n:::\n::: box round name=ai\nThe AI edits\n:::\n::: box round name=done fill=#dafbe1\nDone\n:::\n\ndraft -> check\ncheck -> ai: yes\nai -> check\ncheck -> done: no\n:::\n');
  await quiet();
  await press('Control+2');
  await page.mouse.move(400, 450);
  await page.mouse.wheel(0, 8000);
  await page.waitForTimeout(600);
  await picture('14-diagram');
  const diagram = await downloaded(() => press('Control+Shift+E'));
  // a filled triangle is the head of a link
  check('the PDF has the diagram with its links', diagram.bytes.includes('(Comments?)') && diagram.bytes.includes('(yes)') && !diagram.bytes.includes('(Draft the plan \u2192'), `${diagram.bytes.length}`);
  if (shots) writeFileSync(`${shots}/diagram.pdf`, diagram.bytes);

  // the server is gone: the page, the module and the documents are still there
  check('a service worker holds the site', await page.evaluate(() => Promise.race([navigator.serviceWorker.ready.then(() => true), new Promise((r) => setTimeout(r, 10000, false))])));
  server.closeAllConnections();
  server.close();
  await page.setViewportSize({ width: 1280, height: 800 });
  await open();
  check('it opens without a server', await page.evaluate(() => document.getElementById('status-banner').hidden), await page.textContent('#status'));
  state = await kept();
  check('with the documents kept', state?.raw.includes('# Rollout'), state?.raw.slice(0, 200));

  check('no errors on the page', errors.length === 0, errors.join('\n'));
} finally {
  await browser.close();
  server.close();
}
process.exit(failures() ? 1 : 0);
