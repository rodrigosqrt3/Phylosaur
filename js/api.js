// ═══════════════════════════════════════════════
// WIKIPEDIA & WIKIMEDIA API
// ═══════════════════════════════════════════════
const wikipediaInfoCache = new Map();
const wikimediaImageCache = new Map();
window.phylosaurPerformance = window.phylosaurPerformance || [];
const GAME_API_TIMEOUT_MS = 15000;

function getLocalizedGameApiError(status, serverMessage = '') {
  if (currentLocale === 'en' && serverMessage) return serverMessage;
  if (status === 401) return t('api.signInRequired');
  if (status === 403) return t('api.notAllowed');
  if (status === 404) return t('api.notFound');
  if (status === 409) return t('api.conflict');
  if (status === 410) return t('api.expired');
  if (status >= 400 && status < 500) return t('api.invalidRequest');
  return t('api.unavailable');
}

function recordGameApiPerformance(action, durationMs, ok) {
  const entry = {
    action,
    durationMs: Math.round(durationMs),
    ok,
    recordedAt: new Date().toISOString()
  };
  window.phylosaurPerformance.push(entry);
  if (window.phylosaurPerformance.length > 100) window.phylosaurPerformance.shift();
  console.debug(`[Phylosaur performance] ${action}: ${entry.durationMs} ms${ok ? '' : ' (failed)'}`);
}

window.getPhylosaurPerformanceSummary = function() {
  const groups = new Map();
  window.phylosaurPerformance.forEach(entry => {
    if (!groups.has(entry.action)) groups.set(entry.action, []);
    groups.get(entry.action).push(entry.durationMs);
  });
  return Array.from(groups, ([action, durations]) => ({
    action,
    requests: durations.length,
    averageMs: Math.round(durations.reduce((sum, value) => sum + value, 0) / durations.length),
    fastestMs: Math.min(...durations),
    slowestMs: Math.max(...durations)
  }));
};

// Kept in memory too: with storage blocked (some in-app browsers, strict privacy
// modes) every request would otherwise fail before reaching the server.
let memoryVisitorId = null;

function getAnalyticsVisitorId() {
  const storageKey = PHYLOSAUR_STORAGE_KEYS.visitorId;
  let visitorId = memoryVisitorId;
  try { visitorId = localStorage.getItem(storageKey) || memoryVisitorId; } catch (_error) {}
  if (visitorId && /^[0-9a-f]{8}-[0-9a-f]{4}-4[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12}$/i.test(visitorId)) {
    memoryVisitorId = visitorId;
    return visitorId;
  }

  if (crypto.randomUUID) {
    visitorId = crypto.randomUUID();
  } else {
    visitorId = 'xxxxxxxx-xxxx-4xxx-yxxx-xxxxxxxxxxxx'.replace(/[xy]/g, character => {
      const random = Math.floor(Math.random() * 16);
      const value = character === 'x' ? random : (random & 0x3) | 0x8;
      return value.toString(16);
    });
  }
  memoryVisitorId = visitorId;
  try { localStorage.setItem(storageKey, visitorId); } catch (_error) {}
  return visitorId;
}

const gameSessionCredentials = new Map();

function getGameSessionToken(sessionId) {
  if (typeof sessionId !== "string" || !sessionId) return null;
  if (gameSessionCredentials.has(sessionId)) return gameSessionCredentials.get(sessionId);
  try {
    const token = localStorage.getItem(`${PHYLOSAUR_STORAGE_KEYS.sessionCredentialPrefix}${sessionId}`);
    if (token && /^v1\.[A-Za-z0-9_-]{43}$/.test(token)) {
      gameSessionCredentials.set(sessionId, token);
      return token;
    }
  } catch { /* In-memory credentials still work when storage is unavailable. */ }
  return null;
}

function rememberGameSessionToken(data) {
  if (typeof data?.sessionId !== "string" || typeof data?.sessionToken !== "string"
      || !/^v1\.[A-Za-z0-9_-]{43}$/.test(data.sessionToken)) return;
  gameSessionCredentials.set(data.sessionId, data.sessionToken);
  try {
    localStorage.setItem(`${PHYLOSAUR_STORAGE_KEYS.sessionCredentialPrefix}${data.sessionId}`, data.sessionToken);
  } catch { /* Keep playing with the credential held in memory. */ }
}

function withGameSessionCredentials(payload) {
  const authenticated = { ...payload };
  const token = getGameSessionToken(payload.sessionId);
  if (token && authenticated.sessionToken === undefined) authenticated.sessionToken = token;
  if (Array.isArray(payload.proofSessionIds)) {
    authenticated.sessionCredentials = Object.fromEntries(payload.proofSessionIds
      .map(id => [id, getGameSessionToken(id)]).filter(([, value]) => value));
  }
  return authenticated;
}

async function callGameApi(action, payload = {}) {
  const requestStartedAt = performance.now();
  const controller = new AbortController();
  let timedOut = false;
  let timeout;
  // One deadline covers auth lookup, headers and the complete response body.
  // Race explicitly so even a stalled adapter that ignores abort cannot hold UI locks.
  const deadline = new Promise((_, reject) => {
    timeout = setTimeout(() => {
      timedOut = true;
      reject(new Error(t("api.timeout")));
      controller.abort();
    }, GAME_API_TIMEOUT_MS);
  });
  let response;
  let data;

  try {
    const request = (async () => {
      const { data: { session } } = await sb.auth.getSession();
      if (controller.signal.aborted) throw new Error(t("api.timeout"));
      const accessToken = session?.access_token || SUPABASE_ANON_KEY;
      const response = await fetch(GAME_API_URL, {
        method: 'POST',
        headers: {
          'Content-Type': 'application/json',
          'apikey': SUPABASE_ANON_KEY,
          'Authorization': `Bearer ${accessToken}`
        },
        // The browser's language and the interface language chosen: only a short code each,
        // used to see which languages visitors need (see the analytics screen).
        body: JSON.stringify({
          action,
          visitorId: getAnalyticsVisitorId(),
          browserLanguage: String(navigator.language || '').slice(0, 12),
          uiLocale: typeof currentLocale === 'string' ? currentLocale : undefined,
          ...withGameSessionCredentials(payload)
        }),
        signal: controller.signal
      });
      if (controller.signal.aborted) throw new Error(t("api.timeout"));
      let data;
      try {
        data = await response.json();
      } catch (error) {
        if (controller.signal.aborted || error?.name === 'AbortError') throw error;
        data = { ok: false, error: t('api.invalidResponse') };
      }
      return { response, data };
    })();
    ({ response, data } = await Promise.race([request, deadline]));
  } catch (error) {
    recordGameApiPerformance(action, performance.now() - requestStartedAt, false);
    if (timedOut || error?.name === 'AbortError') {
      throw new Error(t('api.timeout'));
    }
    if (navigator.onLine === false) {
      throw new Error(t('api.offline'));
    }
    throw new Error(t('api.unreachable'));
  } finally {
    clearTimeout(timeout);
  }

  recordGameApiPerformance(action, performance.now() - requestStartedAt, response.ok && data?.ok);

  if (!response.ok || !data?.ok) {
    const serverMessage = data?.error || '';
    const apiError = new Error(getLocalizedGameApiError(response.status, serverMessage));
    apiError.status = response.status;
    apiError.data = data;
    apiError.serverMessage = serverMessage;
    throw apiError;
  }

  rememberGameSessionToken(data);
  return data;
}

let analyticsAccessRequest = null;
let analyticsAccessOwnerId = null;

async function initializeAnalyticsAccess() {
  const ownerId = currentUserId;
  if (!ownerId) {
    analyticsAccessRequest = null;
    analyticsAccessOwnerId = null;
    analyticsAccessChecked = true;
    isAnalyticsAdmin = false;
    return false;
  }
  if (analyticsAccessChecked && analyticsAccessOwnerId === ownerId) return isAnalyticsAdmin;
  if (analyticsAccessRequest?.ownerId === ownerId) return analyticsAccessRequest.promise;

  analyticsAccessChecked = false;
  isAnalyticsAdmin = false;
  const request = { ownerId, promise: null };
  analyticsAccessRequest = request;
  const isCurrentRequest = () => analyticsAccessRequest === request && currentUserId === ownerId;
  request.promise = (async () => {
    try {
      const data = await callGameApi('analytics_access');
      if (!isCurrentRequest()) return false;
      isAnalyticsAdmin = data.allowed === true;
      analyticsAccessOwnerId = ownerId;
      analyticsAccessChecked = true;
      return isAnalyticsAdmin;
    } catch (error) {
      if (isCurrentRequest()) {
        isAnalyticsAdmin = false;
        analyticsAccessChecked = false;
      }
      return false;
    } finally {
      if (analyticsAccessRequest === request) analyticsAccessRequest = null;
    }
  })();
  return request.promise;
}

// localStorage.key() order is unspecified, so sessions are ranked explicitly:
// undated ones (current practice, friend races) first, then Daily by date.
function getStoredGameSessionEntries() {
  const entries = [];
  try {
    for (let index = 0; index < localStorage.length; index++) {
      const key = localStorage.key(index);
      if (!key?.startsWith('phylosaur-session:')) continue;
      const sessionId = localStorage.getItem(key);
      if (!sessionId) continue;
      const date = /^phylosaur-session:daily:[^:]+:(\d{4}-\d{2}-\d{2})$/.exec(key)?.[1] || null;
      entries.push({ key, sessionId, date });
    }
  } catch (_error) { /* Blocked storage: no saved sessions to offer. */ }
  return entries.sort((a, b) => String(b.date || '9999').localeCompare(String(a.date || '9999')));
}

function getStoredGameSessionIds(limit = 10) {
  const sessionIds = [...new Set(getStoredGameSessionEntries().map(entry => entry.sessionId))];
  return sessionIds.slice(0, Math.max(1, Number(limit) || 10));
}

// After a successful claim, past Daily sessions that were sent are either
// linked to the account or not claimable; forgetting them keeps the list short.
function forgetClaimedDailySessions(sessionIds) {
  const sent = new Set(sessionIds);
  const today = new Date().toISOString().slice(0, 10);
  for (const entry of getStoredGameSessionEntries()) {
    if (entry.date && entry.date < today && sent.has(entry.sessionId)) {
      try { localStorage.removeItem(entry.key); } catch (_error) {}
    }
  }
}

function getGameSessionStorageKey(mode, difficulty) {
  const date = new Date().toISOString().slice(0, 10);
  return `phylosaur-session:${mode}:${difficulty}:${mode === 'daily' ? date : 'current'}`;
}

function getChallengeSessionStorageKey(code) {
  const normalizedCode = String(code || '').toUpperCase().replace(/[^A-Z0-9]/g, '');
  return `phylosaur-session:challenge:${normalizedCode}`;
}

async function fetchWikipediaInfo(cladeName) {
  const normalizedName = String(cladeName || '').trim();
  if (!normalizedName) return null;
  const wikiLanguage = ({ 'pt-BR': 'pt', es: 'es', ja: 'ja', fr: 'fr', de: 'de' })[currentLocale] || 'en';
  const cacheKey = `${wikiLanguage}:${normalizedName.toLowerCase()}`;
  if (wikipediaInfoCache.has(cacheKey)) return wikipediaInfoCache.get(cacheKey);

  const request = (async () => {
    // Titles select candidates; only a matching scientific name confirms identity.
    // Never use the first full-text search result as an encyclopedia summary.
    const taxonName = normalizedName.normalize('NFC').toLowerCase();
    const readJson = async url => {
      const controller = new AbortController();
      let timeout;
      try {
        return await Promise.race([
          (async () => {
            const response = await fetch(url, { signal: controller.signal });
            if (!response.ok) return null;
            return await response.json();
          })(),
          new Promise(resolve => {
            timeout = setTimeout(() => { controller.abort(); resolve(null); }, 6000);
          })
        ]);
      } catch (error) {
        console.warn('Encyclopedia request unavailable:', error);
        return null;
      } finally {
        clearTimeout(timeout);
      }
    };
    const loadPages = async (language, titles) => {
      const parameters = new URLSearchParams({
        action: 'query', titles: titles.join('|'), redirects: '1',
        // HTML (not plain text) intro: it keeps the editors' italics for scientific
        // names, and cleanEncyclopediaExtract strips everything else.
        prop: 'pageimages|extracts|pageprops|langlinks',
        pithumbsize: '300', exintro: '1',
        lllang: wikiLanguage, lllimit: '1', format: 'json', origin: '*'
      });
      const data = await readJson(`https://${language}.wikipedia.org/w/api.php?${parameters}`);
      return Object.values(data?.query?.pages || {}).filter(page =>
        page.missing === undefined && page.invalid === undefined && page.ns === 0
        && !Object.hasOwn(page.pageprops || {}, 'disambiguation')
        && /^Q\d+$/.test(page.pageprops?.wikibase_item || ''));
    };
    const confirmTaxon = async pages => {
      const ids = [...new Set(pages.map(page => page.pageprops.wikibase_item))];
      if (!ids.length) return null;
      const parameters = new URLSearchParams({
        action: 'wbgetentities', ids: ids.join('|'), props: 'claims',
        format: 'json', origin: '*'
      });
      const data = await readJson(`https://www.wikidata.org/w/api.php?${parameters}`);
      const scientificNames = page =>
        (data?.entities?.[page.pageprops.wikibase_item]?.claims?.P225 || [])
          .filter(claim => claim.rank !== 'deprecated' && claim.mainsnak?.snaktype === 'value')
          .map(claim => String(claim.mainsnak.datavalue?.value || '').trim().normalize('NFC').toLowerCase());
      // Monotypic genera often share one item (and article) with their type
      // species, so "Genus species" of this same genus also confirms it, but
      // only when no candidate carries the exact name.
      const isOwnBinomial = name => {
        const words = name.split(/\s+/);
        return words.length === 2 && words[0] === taxonName;
      };
      return pages.find(page => scientificNames(page).includes(taxonName))
        || pages.find(page => scientificNames(page).some(isOwnBinomial)) || null;
    };
    const toSummary = (page, language) => {
      const cleaned = cleanEncyclopediaExtract(page?.extract);
      return cleaned.text ? {
        title: page.title,
        url: `https://${language}.wikipedia.org/wiki/${encodeURIComponent(page.title.replace(/ /g, '_'))}`,
        image: page.thumbnail?.source || null,
        description: cleaned.text,
        italicTerms: cleaned.italicTerms,
        language,
        wikidataId: page.pageprops.wikibase_item,
        isLanguageFallback: language !== wikiLanguage
      } : null;
    };

    // A controlled disambiguation title covers genera such as Balaur, without
    // admitting unrelated search results. Unconfirmed synonyms fail closed.
    const englishPages = await loadPages('en', [normalizedName, `${normalizedName} (dinosaur)`]);
    const canonical = await confirmTaxon(englishPages);
    if (wikiLanguage === 'en') return toSummary(canonical, 'en');

    if (canonical) {
      const linkedTitle = canonical.langlinks?.find(link => link.lang === wikiLanguage)?.['*'];
      if (linkedTitle) {
        const localPages = await loadPages(wikiLanguage, [linkedTitle]);
        const localPage = localPages.find(page =>
          page.pageprops.wikibase_item === canonical.pageprops.wikibase_item);
        const localized = toSummary(localPage, wikiLanguage);
        if (localized) return localized;
      }
      return toSummary(canonical, 'en');
    }

    // English may be unavailable. An exact local article is still acceptable
    // only after the same scientific-name check; no general search fallback.
    const localPages = await loadPages(wikiLanguage, [normalizedName]);
    return toSummary(await confirmTaxon(localPages), wikiLanguage);
  })();

  wikipediaInfoCache.set(cacheKey, request);
  // Do not retain unavailable summaries after a transient API failure.
  void request.then(result => {
    if (!result && wikipediaInfoCache.get(cacheKey) === request) wikipediaInfoCache.delete(cacheKey);
  }, () => {
    if (wikipediaInfoCache.get(cacheKey) === request) wikipediaInfoCache.delete(cacheKey);
  });
  return request;
}

// Wikipedia intro HTML -> clean plain text, plus the phrases its editors set in
// italics (genus and species names, Latin words). String-only, so it runs
// without a DOM, and plain-text input passes through unchanged.
const ENCYCLOPEDIA_ITALIC_OPEN = '';
const ENCYCLOPEDIA_ITALIC_CLOSE = '';

function decodeEncyclopediaEntities(text) {
  const named = { amp: '&', lt: '<', gt: '>', quot: '"', apos: "'", nbsp: ' ', ndash: '–', mdash: '—' };
  return text.replace(/&(#x[0-9a-f]+|#\d+|[a-z]+);/gi, (match, code) => {
    if (code[0] !== '#') return named[code.toLowerCase()] ?? match;
    const point = code[1].toLowerCase() === 'x' ? parseInt(code.slice(2), 16) : parseInt(code.slice(1), 10);
    return Number.isInteger(point) && point > 0 && point <= 0x10FFFF ? String.fromCodePoint(point) : match;
  });
}

// Some articles carry a doubled bracket left by a removed pronunciation template,
// e.g. "Carnotaurus ((do latim …)": while the brackets do not balance, merge doubles.
function collapseUnbalancedBrackets(value) {
  let text = String(value || '');
  const count = pattern => (text.match(pattern) || []).length;
  for (let guard = 0; guard < 5; guard++) {
    const opens = count(/[(（]/g);
    const closes = count(/[)）]/g);
    if (opens > closes && /[(（]\s*[(（]/.test(text)) text = text.replace(/([(（])\s*[(（]/, '$1');
    else if (closes > opens && /[)）]\s*[)）]/.test(text)) text = text.replace(/([)）])\s*[)）]/, '$1');
    else break;
  }
  return text;
}

function cleanEncyclopediaExtract(raw) {
  const open = ENCYCLOPEDIA_ITALIC_OPEN;
  const close = ENCYCLOPEDIA_ITALIC_CLOSE;
  let depth = 0;
  let marked = String(raw || '')
    .replace(/[]/g, '')
    .replace(/<!--[\s\S]*?-->/g, '')
    .replace(/<(style|script)\b[\s\S]*?<\/\1\s*>/gi, '')
    .replace(/<(\/?)([a-z][a-z0-9]*)\b[^>]*>/gi, (_tag, closing, name) => {
      const tag = name.toLowerCase();
      if (tag === 'i' || tag === 'em') {
        if (closing) return depth > 0 && --depth === 0 ? close : '';
        return depth++ === 0 ? open : '';
      }
      return tag === 'p' || tag === 'br' || tag === 'li' ? '\n' : '';
    });
  if (depth > 0) marked += close;
  marked = decodeEncyclopediaEntities(marked)
    .replace(/([^\s<])<(?=[(（])/g, '$1 ')
    .replace(/[​‌‍⁠﻿]/g, '')
    .replace(/[ \t  -   ]+/g, ' ')
    // English respelled pronunciations, e.g. "try-SERR-ə-tops".
    .replace(new RegExp(`${open}[a-zəæɪʊʌɒɔɛ]*(?:-[a-zəæɪʊʌɒɔɛ]*)*-?[A-Z]{2,}[A-Za-zəæɪʊʌɒɔɛ]*(?:-[A-Za-zəæɪʊʌɒɔɛ]*)*${close}`, 'g'),
      term => (term.includes('-') ? '' : term))
    .replace(new RegExp(`${open}\\s*${close}`, 'g'), '')
    .replace(new RegExp(` +${close}`, 'g'), `${close} `)
    .replace(new RegExp(`${open} +`, 'g'), ` ${open}`)
    // An IPA transcription that survived as plain text, e.g. "/ˌjuːdrəʊˈmiːə/". Only
    // slashes around phonetic symbols go: "and/or" or "km/h" are left alone.
    .replace(/\/[^\/\n]{1,80}\//g, span => (/[ˈˌːəɪʊʌɒɔɛæθðŋʃʒɑɜ]/.test(span) ? '' : span))
    // The pronunciation (IPA and audio) is dropped from extracts, leaving "()",
    // "( ; lit. ...)" or "(；…)": remove empty brackets and dangling separators.
    .replace(/[(（][\s;；,，:、]*[)）]/g, '')
    .replace(/([(（])[ ;；,，:、]+/g, '$1')
    .replace(/[ ;；,，:、]+([)）])/g, '$1')
    .replace(/ +([,.;:!?)\]）、。，；：])/g, '$1')
    .replace(/(\S) +(["”’])(?=[\s,.;:)!?]|$)/g, '$1$2')
    // Typographic quotes: the text face (IM Fell) draws the ASCII " and ' as
    // old-style marks that read as reversed quotes, e.g. "bird mimic".
    .replace(new RegExp(`(^|[\\s(\\[{\\u2013\\u2014/${open}])"`, 'g'), '$1“')
    .replace(/"/g, '”')
    .replace(new RegExp(`(^|[\\s(\\[{\\u2013\\u2014/${open}])'`, 'g'), '$1‘')
    .replace(/'/g, '’')
    .replace(/ *\n[\s]*/g, '\n')
    .replace(/ {2,}/g, ' ')
    .trim();
  marked = collapseUnbalancedBrackets(marked);
  const text = marked.replace(/[]/g, '').trim();
  const italicTerms = [...new Set([...marked.matchAll(/([^]+)/g)]
    .map(match => match[1].replace(/\s+/g, ' ').trim())
    .filter(term => term.length > 1 && term.length <= 80))];
  return { text, italicTerms };
}

// Escaped HTML for an encyclopedia text, with the given terms in italics
// (whole words only, longest first). Safe for innerHTML.
function renderEncyclopediaHtml(text, italicTerms = []) {
  const escape = value => String(value).replace(/[&<>"']/g, character =>
    ({ '&': '&amp;', '<': '&lt;', '>': '&gt;', '"': '&quot;', "'": '&#39;' })[character]);
  const source = String(text || '');
  const terms = [...new Set(Array.isArray(italicTerms) ? italicTerms : [])]
    .filter(term => typeof term === 'string' && term.trim())
    .sort((a, b) => b.length - a.length);
  if (!terms.length) return escape(source);
  const pattern = new RegExp(terms.map(term => term.replace(/[.*+?^${}()|[\]\\]/g, '\\$&')).join('|'), 'g');
  const isWordCharacter = character => /[A-Za-z0-9À-ÖØ-öø-ÿ]/.test(character || '');
  let html = '';
  let last = 0;
  for (const match of source.matchAll(pattern)) {
    const end = match.index + match[0].length;
    if (isWordCharacter(source[match.index - 1]) || isWordCharacter(source[end])) continue;
    html += `${escape(source.slice(last, match.index))}<i>${escape(match[0])}</i>`;
    last = end;
  }
  return html + escape(source.slice(last));
}

async function fetchWikimediaImage(taxonName) {
  const cacheKey = String(taxonName || '').trim().toLowerCase();
  if (!cacheKey) return null;
  if (wikimediaImageCache.has(cacheKey)) return wikimediaImageCache.get(cacheKey);

  const request = (async () => {
    try {
    const fileName = `${taxonName} TD.png`;
    const url = `https://commons.wikimedia.org/w/api.php?action=query&titles=File:${encodeURIComponent(fileName)}&prop=imageinfo&iiprop=url&iiurlwidth=960&format=json&origin=*`;
    const res = await fetch(url);
    const data = await res.json();
    const pages = data.query.pages;
    const page = pages[Object.keys(pages)[0]];
    if (page['-1']) return null;
    const info = page?.imageinfo?.[0];
    // The originals are several megabytes; the tracking query would also defeat later resizing.
    return String(info?.thumburl || info?.url || '').split('?')[0] || null;
    } catch (e) {
      console.error('Wikimedia image error:', e);
      wikimediaImageCache.delete(cacheKey);
      return null;
    }
  })();

  wikimediaImageCache.set(cacheKey, request);
  return request;
}
