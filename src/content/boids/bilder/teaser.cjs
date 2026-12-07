// Rendert teaser.html (Titelbild von »Ein Schwarm aus drei Regeln«) mit
// Playwright zu teaser.png; daraus wird bilder/teaser-base.webp, und
// src/scripts/journal-club/paper-on-teaser.py legt den Anfang der ersten Seite
// des Papers darauf und schreibt ../teaser.webp. Aus e2e/ heraus, wo Playwright installiert ist:
//   cd e2e && node ../src/content/boids/bilder/teaser.cjs
const path = require('path');
const { chromium } = require(require.resolve('playwright', { paths: [process.cwd()] }));
(async () => {
    const browser = await chromium.launch();
    const page = await browser.newPage({ viewport: { width: 1600, height: 900 } });
    await page.goto('file://' + path.join(__dirname, 'teaser.html'));
    await page.waitForFunction(() => document.title === 'fertig', null, { timeout: 120000 });
    const png = path.join(__dirname, 'teaser.png');
    await page.locator('#sky').screenshot({ path: png });
    await browser.close();
    console.log('teaser.png');
})();
