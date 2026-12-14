import fs from 'node:fs';
import path from 'node:path';
import type { APIRequestContext } from '@playwright/test';
import { expect, test } from './fixtures';
import { E2E_LOGIN_CODE, loginAsE2eUser } from './workspace';

// The class page has tabs with one job each; the chosen tab stays in
// the address. »Lernende« shows the server's cards and each Workspace live.
test('the class page: tabs, menu and the Workspaces of the group', async ({ page }, testInfo) => {
  test.setTimeout(90_000);
  const errors: string[] = [];
  page.on('pageerror', (e) => errors.push(e.message));
  await loginAsE2eUser(page, 'e2e-teacher@example.com', testInfo);
  await page.goto('/klasse?group=E2E&activity=bif');

  await expect(page.getByRole('tab', { name: 'Fortschritt' })).toHaveAttribute('aria-selected', 'true');
  await expect(page.locator('table.class-board')).toBeVisible();
  await page.getByRole('button', { name: 'Jetzt nachsehen' }).click();
  await expect(page.locator('.class-live-menu .class-live-check').first()).toBeVisible();
  await page.keyboard.press('Escape');
  // »zuletzt« for every row, and the line of who is quiet (shown only while
  // the class is at work)
  await expect(page.locator('table.class-board thead th.cb-last')).toHaveText('zuletzt');
  await expect(page.locator('table.class-board tbody tr').first().locator('td.cb-last')).toHaveAttribute('data-updated', /^\d+$/);
  await expect(page.locator('.cb-quiet-line')).toHaveCount(1);
  // This teacher has no school: instead of »Neue Gruppe«, why and whom to ask.
  await expect(page.locator('.class-group-new-note')).toContainText('Schule zugeordnet');

  await page.getByRole('tab', { name: 'Überblick' }).click();
  await expect(page).toHaveURL(/tab=ueberblick/);
  await expect(page.locator('#class-panel-ueberblick table.class-overview')).toBeVisible();

  await page.getByRole('tab', { name: /Lernende/ }).click();
  await expect(page).toHaveURL(/tab=lernende/);
  await expect(page.locator('#class-panel-fortschritt')).toBeHidden();
  await expect(page.locator('.class-people-table')).toBeVisible();
  // The server's CPU, RAM and disk in one small line, once the values are there.
  await expect(page.locator('.class-server-line')).toBeVisible({ timeout: 20_000 });
  await expect(page.locator('.class-server-cpu')).toContainText('% CPU');
  await expect(page.locator('.class-server-ram')).toContainText('RAM');
  // E2E comes from the tools' invitation file: said, not left out silently
  await expect(page.locator('.class-group-files')).toContainText('in Dateien');

  await page.reload();
  await expect(page.getByRole('tab', { name: /Lernende/ })).toHaveAttribute('aria-selected', 'true');
  await page.getByRole('tab', { name: /Lernende/ }).press('ArrowRight');
  await expect(page.getByRole('tab', { name: 'Startseite' })).toHaveAttribute('aria-selected', 'true');
  await expect(page.locator('.class-pins')).toBeVisible();
  expect(errors).toEqual([]);
});

// The class page opens where the teacher left it: the last group, and in
// each group the last activity.
test('the class page remembers the group and each group\'s activity', async ({ page }, testInfo) => {
  await loginAsE2eUser(page, 'e2e-teacher@example.com', testInfo);
  const testGroup = 'Testgruppe (E2E Teacher)';
  await page.goto('/klasse?group=E2E&activity=bif');
  // the test group, asked for by its address, keeps its own activity, but
  // is not offered as the group to come back to (docs/teacher-access.md)
  await page.goto('/klasse?group=' + encodeURIComponent(testGroup) + '&activity=tcpip');
  await page.goto('/klasse?group=' + encodeURIComponent(testGroup));
  await expect(page.locator(".class-board-select select[name='group']")).toHaveValue(testGroup);
  await expect(page.locator('.class-activity-select select')).toHaveValue('tcpip');
  await page.goto('/klasse');
  await expect(page.locator(".class-board-select select[name='group']")).toHaveValue('E2E');
  // the group is a search field over the hidden select
  await page.locator('.class-board-select input[role=combobox]').fill('E2E');
  await page.keyboard.press('Enter');
  await expect(page.locator('.class-activity-select select')).toHaveValue('bif');
  await page.goto('/klasse');
  await expect(page.locator(".class-board-select select[name='group']")).toHaveValue('E2E');
});

test('toolbar buttons sit on one line', async ({ page }, testInfo) => {
  await loginAsE2eUser(page, 'e2e-teacher@example.com', testInfo);
  await page.goto('/klasse?group=E2E&tab=fortschritt&activity=sandbox-datenstrukturen');
  // two buttons of the same row (»Vorlage aktuell?« wraps to the next one
  // since the bar has the meeting point and the feedback)
  const live = await page.getByRole('button', { name: 'Jetzt nachsehen' }).boundingBox();
  const feedback = await page.getByRole('button', { name: 'Rückmeldung geben' }).boundingBox();
  expect(live && feedback).toBeTruthy();
  expect(Math.abs((live!.y + live!.height / 2) - (feedback!.y + feedback!.height / 2))).toBeLessThan(1);
});

// Every teacher has exactly one test account in a test group of its own,
// and sees no other teacher's test group; it can reset its test account.
test('each teacher has its own test group and resets its test account', async ({ page }, testInfo) => {
  test.setTimeout(120_000);
  // A teacher with * only: the class page shows just its test group
  await loginAsE2eUser(page, 'e2e-materials-teacher@example.com', testInfo);
  await page.goto('/klasse?tab=lernende');
  const groups = page.locator(".class-board-select select[name='group'] option");
  await expect(groups).toHaveCount(1);
  await expect(groups.first()).toHaveText(/^Testgruppe \(E2E Materials Teacher\)/);
  await expect(page.locator('.class-people-table')).toContainText('Testkonto (E2E Materials Teacher)');

  // A test result, then the reset: the result is gone
  const student = await (await page.context().browser()!.newContext()).newPage();
  await loginAsE2eUser(student, 'e2e-materials-teacher+test@example.com', testInfo);
  const saved = await (await student.request.post('/api/task/check', { data: { task: 'tcpip/traceroute-erklaeren', answer: 'Jeder Router auf dem Weg zieht von der TTL des Pakets eins ab, und bei null verwirft er es und schickt eine Meldung zurück; so findet traceroute einen Router nach dem anderen.' } })).json();
  expect(saved.status).toBe('sent');
  await page.getByRole('button', { name: 'Testkonto zurücksetzen' }).click();
  // the page asks in its own dialog (confirm_dialog), not the browser's
  await page.locator('#__template_modal').getByRole('button', { name: 'Zurücksetzen', exact: true }).click();
  await expect(page.locator('.class-test-reset-note')).toContainText('Zurückgesetzt', { timeout: 60_000 });
  const states = await (await student.request.post('/api/task/states', { data: { activity: 'tcpip' } })).json();
  expect(states.states['traceroute-erklaeren']).toBeUndefined();

  // A group administrator: its group, no test group to choose; its test
  // account has a row of its own under »Lernende« of the class
  const teacher = await (await page.context().browser()!.newContext()).newPage();
  await loginAsE2eUser(teacher, 'e2e-teacher@example.com', testInfo);
  await teacher.goto('/klasse?group=E2E&tab=lernende');
  const names = await teacher.locator(".class-board-select select[name='group'] option").allTextContents();
  expect(names.filter((n) => n.startsWith('Testgruppe'))).toEqual([]);
  const own = teacher.locator('.class-test-account');
  await expect(own).toContainText('Dein Testkonto');
  await expect(own).toContainText('Testkonto (E2E Teacher)');
  await expect(own.getByRole('button', { name: 'Testkonto zurücksetzen' })).toBeVisible();
  // the class's count does not include it
  await expect(teacher.locator('#class-panel-lernende tbody:not(.class-test-account) tr[data-email="e2e-teacher+test@example.com"]')).toHaveCount(0);
});

// The first address in ADMIN_USERS (src/ruby/credentials.rb), or
// E2E_ADMIN_EMAIL: no E2E account is an administrator.
function adminEmail(): string {
  if (process.env.E2E_ADMIN_EMAIL)
    return process.env.E2E_ADMIN_EMAIL;
  const credentials = fs.readFileSync(
    path.resolve(process.cwd(), '..', 'src', 'ruby', 'credentials.rb'), 'utf8');
  const email = credentials.match(/^ADMIN_USERS\s*=\s*\[\s*['"]([^'"]+)['"]/m)?.[1];
  if (!email)
    throw new Error('No ADMIN_USERS in credentials.rb; set E2E_ADMIN_EMAIL');
  return email;
}

async function postOk(request: APIRequestContext, url: string, data: object = {}): Promise<Record<string, unknown>> {
  const response = await request.post(url, { data });
  expect(response.status(), `${url} ${await response.text()}`).toBe(200);
  return await response.json() as Record<string, unknown>;
}

// A group managed on the page (not from the invitation files) shows its
// card under »Lernende«, which takes the place of the server's table; the
// teacher's own test account stays below it, with its CPU and RAM. The
// administrator creates the group and so teaches it (the E2E teachers come
// from the invitation files, which a group made here cannot name).
test('the test account stays below the card of a managed group', async ({ browser }, testInfo) => {
  test.setTimeout(90_000);
  const run = Date.now().toString(36);
  const student = `e2e-testrow-${run}@example.com`;
  const admin = await browser.newContext({ baseURL: testInfo.project.use.baseURL as string });
  const requested = await postOk(admin.request, '/api/request_login', { email: adminEmail() });
  await postOk(admin.request, '/api/complete_login', { tag: requested.tag, code: E2E_LOGIN_CODE });
  const school = (await postOk(admin.request, '/api/people/save_school', { name: `E2E Testkonto ${run}` })).key as string;
  const group = (await postOk(admin.request, '/api/groups/create', { name: `E2E Testkonto ${run}`, school })).created as string;
  try {
    await postOk(admin.request, '/api/groups/add_members', { name: group, lines: student });
    const page = await admin.newPage();
    await page.goto('/klasse?group=' + encodeURIComponent(group) + '&tab=lernende');
    // the card is there, with the student, and the server's table is gone
    await expect(page.locator(`.class-group-manage .group-card[data-group="${group}"]`)).toContainText(student);
    await expect(page.locator('.class-people-table tbody:not(.class-test-account)')).toHaveCount(0);
    const own = page.locator('.class-test-account');
    await expect(own).toContainText('Dein Testkonto');
    await expect(own.getByRole('button', { name: 'Testkonto zurücksetzen' })).toBeVisible();
    await expect(own.getByRole('button', { name: 'Nachahmen' })).toBeVisible();
    await expect(own.locator('td.class-ws-cpu')).toHaveCount(1);
  } finally {
    await admin.request.post('/api/groups/delete', { data: { name: group, confirmation: group } });
    await admin.request.post('/api/admin/delete_account', { data: { email: student, confirmation: student } });
    await admin.request.post('/api/people/delete_school', { data: { key: school } });
    await admin.close();
  }
});

// The waiting login codes of a group kept as a card: names, never addresses,
// on the class page (which may be on the projector too) and on the projector,
// also for someone added after the page was loaded.
test('the login codes of a managed group show names, not addresses', async ({ browser }, testInfo) => {
  test.setTimeout(90_000);
  const run = Date.now().toString(36);
  const fischer = `e2e-codes-a-${run}@example.com`;
  const brandt = `e2e-codes-b-${run}@example.com`;
  const later = `e2e-codes-c-${run}@example.com`;
  const admin = await browser.newContext({ baseURL: testInfo.project.use.baseURL as string });
  const students = await browser.newContext({ baseURL: testInfo.project.use.baseURL as string });
  const requested = await postOk(admin.request, '/api/request_login', { email: adminEmail() });
  await postOk(admin.request, '/api/complete_login', { tag: requested.tag, code: E2E_LOGIN_CODE });
  const school = (await postOk(admin.request, '/api/people/save_school', { name: `E2E Codes ${run}` })).key as string;
  const group = (await postOk(admin.request, '/api/groups/create', { name: `E2E Codes ${run}`, school })).created as string;
  try {
    await postOk(admin.request, '/api/groups/add_members', { name: group, lines: `Lea Fischer <${fischer}>\nLea Brandt <${brandt}>` });
    const page = await admin.newPage();
    await page.goto('/klasse?group=' + encodeURIComponent(group) + '&tab=lernende');
    await expect(page.locator(`.class-group-manage .group-card[data-group="${group}"]`)).toContainText(fischer);
    await postOk(admin.request, '/api/groups/add_members', { name: group, lines: later });
    await postOk(students.request, '/api/request_login', { email: fischer });
    await postOk(students.request, '/api/request_login', { email: later });

    const box = page.locator('.class-login-codes');
    await expect(box.locator('tbody tr')).toHaveCount(2);
    await expect(box).toContainText('Lea Fischer');
    await expect(box).toContainText('E2e Codes C');
    await expect(box).not.toContainText('@');

    await page.getByRole('button', { name: 'Anmelde-Codes zeigen' }).click();
    const projector = page.getByRole('dialog', { name: /Anmelde-Codes/ });
    // the short name: »Lea« is in the group twice, so the initial comes with it
    await expect(projector.locator('.class-codes-row').filter({ hasText: 'Lea F.' })).toHaveCount(1);
    await expect(projector.locator('.class-codes-row')).toHaveCount(2);
    await expect(projector).not.toContainText('@');
  } finally {
    await admin.request.post('/api/groups/delete', { data: { name: group, confirmation: group } });
    for (const email of [fischer, brandt, later])
      await admin.request.post('/api/admin/delete_account', { data: { email, confirmation: email } });
    await admin.request.post('/api/people/delete_school', { data: { key: school } });
    await students.close();
    await admin.close();
  }
});

// Activities are found by typing: the board's activity and the one to pin
// are search fields (searchable_select), and a choice in either works.
test('the class page finds activities by typing', async ({ page }, testInfo) => {
  await loginAsE2eUser(page, 'e2e-teacher@example.com', testInfo);
  await page.goto('/klasse?group=E2E&activity=bif&tab=fortschritt');
  const board = page.locator('.class-activity-select input[role=combobox]');
  await board.click();
  await board.fill('routen');
  await page.locator('.class-activity-select .suggest-menu .dropdown-item').first().click();
  await expect(page).toHaveURL(/activity=routenplaner/);
  await expect(page.locator('.class-activity-select input[role=combobox]')).toHaveValue(/Routenplaner/);
  // the list has the catalog's sections as headings
  const boardAgain = page.locator('.class-activity-select input[role=combobox]');
  await boardAgain.click();
  await expect(page.locator('.class-activity-select .suggest-menu .dropdown-header').first()).toBeVisible();
  await page.keyboard.press('Escape');
  // the group too is a search field, with the keyboard
  const group = page.locator('.class-board-select input[role=combobox]');
  await group.click();
  await group.fill('E2E');
  await page.keyboard.press('Enter');
  await expect(page).toHaveURL(/group=E2E/);

  await page.getByRole('tab', { name: 'Startseite' }).click();
  const pin = page.locator('.class-pins input[role=combobox]');
  await pin.click();
  // by its address, which every option can be found by
  await pin.fill('sql-joins');
  await page.locator('.class-pins .suggest-menu .dropdown-item').first().click();
  const pinned = page.locator(".class-pin:has(a[href='/sql-joins'])");
  await expect(pinned).toBeVisible();
  await pinned.locator('.class-unpin').click();
  await expect(pinned).toHaveCount(0);

  // a Handbuch page can be pinned too, under its own heading
  const pinAgain = page.locator('.class-pins input[role=combobox]');
  await pinAgain.click();
  await pinAgain.fill('reference/ffmpeg');
  await page.locator('.class-pins .suggest-menu .dropdown-item').first().click();
  const handbook = page.locator(".class-pin:has(a[href='/reference/ffmpeg'])");
  await expect(handbook).toBeVisible();
  await expect(handbook.locator('.class-pin-kind')).toHaveText('Handbuch');
  // and on the Handbuch page itself the teacher finds »Anpinnen«
  await page.goto('/reference/ffmpeg');
  await expect(page.locator('.page-pin-toggle')).toBeVisible();
  await page.goto('/klasse?group=E2E');
  await page.getByRole('tab', { name: 'Startseite' }).click();
  await page.locator(".class-pin:has(a[href='/reference/ffmpeg']) .class-unpin").click();
  await expect(page.locator(".class-pin:has(a[href='/reference/ffmpeg'])")).toHaveCount(0);
});

// The test account imitated from a class sees the start page as that class
// does: its pins, though it belongs to no class (my_groups, test_class).
test('the test account imitated from a class sees what the class sees', async ({ browser }, testInfo) => {
  const context = await browser.newContext();
  const teacher = await context.newPage();
  await loginAsE2eUser(teacher, 'e2e-teacher@example.com', testInfo);
  await teacher.request.post('/api/class/pin', { data: { group: 'E2E', slug: 'tcpip' } });
  try {
    await teacher.goto('/klasse?group=E2E&tab=lernende');
    await teacher.locator('.class-test-account .bu-class-impersonate').click();
    await teacher.waitForURL((u) => u.pathname === '/');
    await expect(teacher.locator('.look-in-bar')).toContainText('Testkonto (E2E Teacher)');
    await expect(teacher.locator('#student-home-title')).toContainText('Von deiner Lehrkraft');
    await expect(teacher.locator('.student-home-cards')).toContainText('TCP/IP');
    await teacher.locator('.bu-stop-impersonation').click();
    await teacher.waitForURL(/\/klasse/);
  } finally {
    await teacher.request.post('/api/class/unpin', { data: { group: 'E2E', slug: 'tcpip' } });
    await context.close();
  }
});
