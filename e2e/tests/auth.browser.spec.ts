import type { Browser, BrowserContext, Page, TestInfo } from '@playwright/test';
import { expect, test } from './fixtures';
import { E2E_LOGIN_CODE, loginAsE2eUser } from './workspace';

const WRONG_LOGIN_CODE = '654321';

function baseUrl(testInfo: TestInfo): string {
  const value = testInfo.project.use.baseURL;
  if (typeof value !== 'string')
    throw new Error('E2E project must define baseURL');
  return value;
}

async function requestLoginCode(page: Page, email: string): Promise<string> {
  await page.goto('/login');
  const emailInput = page.locator('#ti_email');
  await emailInput.fill(email);
  await emailInput.press('Tab');
  await expect(page.locator('#bu_submit_email')).toBeEnabled();
  await page.locator('#bu_submit_email').click();
  await expect(page.locator('#ti_code')).toBeVisible();

  const tag = await page.evaluate(() =>
    (window as typeof window & {tag: string}).tag,
  );
  expect(tag).toMatch(/^[0-9a-z]{12}$/);
  return tag;
}

async function completeLogin(
  page: Page,
  tag: string,
  code: string,
): Promise<{status: number; body: Record<string, unknown>}> {
  return await page.evaluate(async ({loginTag, loginCode}) => {
    const response = await fetch('/api/complete_login', {
      method: 'POST',
      credentials: 'include',
      headers: {'content-type': 'application/json'},
      body: JSON.stringify({tag: loginTag, code: loginCode}),
    });

    return {
      status: response.status,
      body: await response.json() as Record<string, unknown>,
    };
  }, {loginTag: tag, loginCode: code});
}

async function requestLoginDirect(page: Page, email: string) {
  return await page.evaluate(async loginEmail => {
    const response = await fetch('/api/request_login', {
      method: 'POST',
      credentials: 'include',
      headers: {'content-type': 'application/json'},
      body: JSON.stringify({email: loginEmail}),
    });

    return {
      status: response.status,
      body: await response.json() as Record<string, unknown>,
    };
  }, email);
}

function authTeacherEmail(e2eEmail: string): string {
  const match = e2eEmail.match(/^e2e-(\d+)@example\.com$/);
  if (!match)
    throw new Error(`Unexpected E2E email: ${e2eEmail}`);
  return `e2e-auth-teacher-${match[1]}@example.com`;
}

function authStudentEmail(e2eEmail: string): string {
  const match = e2eEmail.match(/^e2e-(\d+)@example\.com$/);
  if (!match)
    throw new Error(`Unexpected E2E email: ${e2eEmail}`);
  return `e2e-auth-student-${match[1]}@example.com`;
}

// Group teachers see their group's login codes on the class page.
async function teacherClassContext(
  browser: Browser,
  teacherEmail: string,
  testInfo: TestInfo,
): Promise<{context: BrowserContext; page: Page}> {
  const context = await browser.newContext({baseURL: baseUrl(testInfo)});
  const page = await context.newPage();
  await loginAsE2eUser(page, teacherEmail, testInfo);
  await page.goto('/klasse?group=E2E');
  await expect(page.getByRole('heading', {name: 'Klassen', exact: true})).toBeVisible();
  return {context, page};
}

test('login codes are bounded, one-time and visible to the teacher', async ({
  browser,
  page,
  e2eEmail,
}, testInfo) => {
  const authEmail = authStudentEmail(e2eEmail);
  const firstTag = await requestLoginCode(page, authEmail);
  const {context: teacherContext, page: teacherPage} = await teacherClassContext(
    browser,
    authTeacherEmail(e2eEmail),
    testInfo,
  );

  const codeSection = teacherPage.locator('.class-login-codes');
  const studentCodeRow = () =>
    codeSection.locator(`tbody tr[data-email="${authEmail}"]`);

  try {
    await expect(codeSection).toBeVisible();
    await expect(studentCodeRow()).toContainText(E2E_LOGIN_CODE);
    // a name, not the address: the class page may be on the projector too
    await expect(codeSection).not.toContainText('@');

    // For the projector: names and codes, big, without e-mail addresses.
    await teacherPage.getByRole('button', {name: 'Anmelde-Codes zeigen'}).click();
    const projector = teacherPage.getByRole('dialog', {name: /Anmelde-Codes/});
    await expect(projector.locator('.class-codes-row')).toContainText(E2E_LOGIN_CODE);
    await expect(projector).not.toContainText('@');
    await teacherPage.keyboard.press('Escape');
    await expect(projector).toHaveCount(0);

    // The browser's Back button closes the codes and stays on the class page.
    await teacherPage.getByRole('button', {name: 'Anmelde-Codes zeigen'}).click();
    await expect(projector).toBeVisible();
    await teacherPage.goBack();
    await expect(projector).toHaveCount(0);
    expect(new URL(teacherPage.url()).pathname).toBe('/klasse');

    const codeInput = page.locator('#ti_code');
    await codeInput.fill(E2E_LOGIN_CODE);
    await codeInput.press('Tab');
    const completeResponse = page.waitForResponse(response =>
      response.url().endsWith('/api/complete_login')
      && response.request().method() === 'POST',
    );
    await page.locator('#bu_submit_code').click();
    expect((await completeResponse).status()).toBe(200);
    await page.waitForURL(url => url.pathname === '/');
    await expect(page.locator('#bu_launch')).toBeVisible();
    await expect(studentCodeRow()).toHaveCount(0);

    const replayContext = await browser.newContext({baseURL: baseUrl(testInfo)});
    try {
      const replay = await replayContext.request.post('/api/complete_login', {
        data: {tag: firstTag, code: E2E_LOGIN_CODE},
        headers: {origin: new URL(baseUrl(testInfo)).origin},
      });
      expect(replay.status()).toBe(401);

      const forgedOrigin = new URL(baseUrl(testInfo));
      forgedOrigin.hostname = `student.${forgedOrigin.hostname}`;
      const forgedPost = await replayContext.request.post('/api/request_login', {
        data: {email: authEmail},
        headers: {origin: forgedOrigin.origin},
      });
      expect(forgedPost.status()).toBe(403);

      const forgedWebSocket = await replayContext.request.get('/ws', {
        headers: {origin: forgedOrigin.origin},
      });
      expect(forgedWebSocket.status()).toBe(403);
    } finally {
      await replayContext.close();
    }

    const allCookies = await page.context().cookies();
    const mainCookies = await page.context().cookies(baseUrl(testInfo));
    const sessionCookies = allCookies.filter(cookie => cookie.name === 'hs_sid');
    expect(sessionCookies).toHaveLength(1);
    const sessionCookie = sessionCookies[0];
    const serverCookie = mainCookies.find(cookie => cookie.name === 'hs_server_sid');
    const mainHostname = new URL(baseUrl(testInfo)).hostname;
    expect(sessionCookie).toBeDefined();
    expect(sessionCookie?.httpOnly).toBe(true);
    expect(sessionCookie?.sameSite).toBe('Lax');
    expect(sessionCookie?.domain).toBe(mainHostname);
    expect(serverCookie).toBeDefined();
    expect(serverCookie?.httpOnly).toBe(true);
    expect(serverCookie?.sameSite).toBe('Lax');
    expect(serverCookie?.domain).toBe(`.${mainHostname}`);

    // Playwright's BrowserContext.cookies(url) filter treats a cookie domain
    // without a leading dot as a suffix match as well, so it cannot be used to
    // distinguish a host-only cookie from a domain cookie here. The raw cookie
    // domains above preserve that distinction: hs_sid is host-only, while
    // hs_server_sid is deliberately shared with workspace subdomains.

    await page.goto('/logout');
    await page.waitForURL(url => url.pathname === '/');
    await expect(page.locator('a.btn[href="/login"]')).toBeVisible();
    const loggedOutCookies = await page.context().cookies(baseUrl(testInfo));
    expect(loggedOutCookies.some(cookie => cookie.name === 'hs_sid')).toBe(false);
    expect(
      loggedOutCookies.some(cookie => cookie.name === 'hs_server_sid'),
    ).toBe(false);

    // A successful login clears the creation throttle, so a fresh browser can
    // request another code immediately. Five wrong guesses then lock that code
    // and the request throttle prevents instantly obtaining another five tries.
    const lockoutContext = await browser.newContext({baseURL: baseUrl(testInfo)});
    const lockoutPage = await lockoutContext.newPage();
    try {
      const lockoutTag = await requestLoginCode(lockoutPage, authEmail);
      await expect(codeSection).toBeVisible();
      await expect(studentCodeRow()).toContainText(E2E_LOGIN_CODE);

      for (let attempt = 1; attempt <= 5; attempt++) {
        const result = await completeLogin(
          lockoutPage,
          lockoutTag,
          WRONG_LOGIN_CODE,
        );
        expect(result.status).toBe(401);
        expect(result.body.error).toBe('invalid_login_code');
      }

      await expect(studentCodeRow()).toHaveCount(0);

      const lockedOut = await completeLogin(
        lockoutPage,
        lockoutTag,
        E2E_LOGIN_CODE,
      );
      expect(lockedOut.status).toBe(401);

      const throttled = await requestLoginDirect(lockoutPage, authEmail);
      expect(throttled.status).toBe(429);
      expect(throttled.body.error).toBe('login_request_rate_limited');
    } finally {
      await lockoutContext.close();
    }
  } finally {
    await teacherContext.close();
  }
});

// Fills in the login form on the current /login page and waits until the
// page has left it.
async function loginHere(page: Page, email: string) {
  const emailInput = page.locator('#ti_email');
  await emailInput.fill(email);
  await emailInput.press('Tab');
  await page.locator('#bu_submit_email').click();
  await expect(page.locator('#ti_code')).toBeVisible();
  await expect(page.locator('#part1')).not.toHaveAttribute('style', /overflow:\s*hidden/);
  const codeInput = page.locator('#ti_code');
  await codeInput.fill(E2E_LOGIN_CODE);
  await codeInput.press('Tab');
  await page.locator('#bu_submit_code').click();
  await page.waitForURL(url => url.pathname !== '/login');
}

test('the login comes back to the page that asked for it, and only on this site', async ({
  browser,
  e2eEmail,
}, testInfo) => {
  const fresh = async () => {
    const context = await browser.newContext({baseURL: baseUrl(testInfo)});
    return {context, page: await context.newPage()};
  };

  // »Melde dich an« on a task card: back on the page, at the card.
  {
    const {context, page} = await fresh();
    try {
      await page.goto('/rle');
      await page.locator('#aufgabe-von-hand .task-login-note a').click();
      await page.waitForURL(url => url.pathname === '/login');
      expect(new URL(page.url()).searchParams.get('next')).toBe('/rle#aufgabe-von-hand');
      await loginHere(page, e2eEmail);
      expect(new URL(page.url()).pathname).toBe('/rle');
      expect(new URL(page.url()).hash).toBe('#aufgabe-von-hand');
    } finally {
      await context.close();
    }
  }

  // A page for logged-in users: the server sends to the login with the page.
  {
    const {context, page} = await fresh();
    try {
      await page.goto('/profil');
      await page.waitForURL(url => url.pathname === '/login');
      expect(new URL(page.url()).searchParams.get('next')).toBe('/profil');
      await loginHere(page, e2eEmail);
      expect(new URL(page.url()).pathname).toBe('/profil');
    } finally {
      await context.close();
    }
  }

  // Anything but a path on this site gives the start page.
  {
    const {context, page} = await fresh();
    try {
      for (const next of ['//evil.example', '/\\evil.example', 'https://evil.example',
        '/\t/evil.example', 'javascript:alert(1)', '/logout', '/login']) {
        await page.goto(`/login?next=${encodeURIComponent(next)}`);
        expect(await page.evaluate(() =>
          (window as typeof window & {login_next: string}).login_next,
        ), next).toBe('/');
      }
      await page.goto(`/login?next=${encodeURIComponent('//evil.example')}`);
      await loginHere(page, e2eEmail);
      expect(page.url()).toBe(new URL('/', baseUrl(testInfo)).href);
    } finally {
      await context.close();
    }
  }
});

test('after the code is sent, the address can be changed and the code sent again', async ({
  page,
  e2eEmail,
}) => {
  await page.clock.install();
  await page.goto('/login');
  await page.locator('#ti_email').fill(e2eEmail);
  await page.locator('#ti_email').press('Tab');
  await page.locator('#bu_submit_email').click();
  await expect(page.locator('#ti_code')).toBeVisible();

  const resend = page.getByRole('button', {name: /Code erneut senden/});
  await expect(resend).toBeDisabled();
  await page.clock.runFor(61_000);
  await expect(resend).toBeEnabled();
  const request = page.waitForResponse(response =>
    response.url().endsWith('/api/request_login'));
  await resend.click();
  expect((await request).status()).toBe(200);
  await expect(page.locator('.api_messages')).toContainText('noch einmal unterwegs');
  await expect(resend).toBeDisabled();

  await page.getByRole('button', {name: 'Andere Adresse'}).click();
  await expect(page.locator('#ti_email')).toBeEditable();
  await expect(page.locator('#ti_code')).toBeHidden();
  await expect(page.locator('#bu_submit_email')).toBeEnabled();
});

test('»Abmelden« is beside the name on the profile page only', async ({page, e2eEmail}) => {
  await page.goto('/login?next=%2Freference');
  await loginHere(page, e2eEmail);
  expect(new URL(page.url()).pathname).toBe('/reference');
  await expect(page.locator('.menu').getByRole('link', {name: 'Abmelden'})).toBeHidden();
  await page.locator('.menu .btn-menu-profile').click();
  await page.waitForURL(url => url.pathname === '/profil');
  const logout = page.locator('.menu').getByRole('link', {name: 'Abmelden'});
  await expect(logout).toBeVisible();
  await logout.click();
  await page.waitForURL(url => url.pathname === '/');
  await expect(page.locator('.menu a.btn[href="/login"]')).toBeVisible();
  await expect(page.locator('.menu').getByRole('link', {name: 'Abmelden'})).toBeHidden();
});
