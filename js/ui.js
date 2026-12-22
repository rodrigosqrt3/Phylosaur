// ═══════════════════════════════════════════════
// UI AND MODALS
// ═══════════════════════════════════════════════
function setHeaderControls(screen) {
    if (screen !== 'challenge' && typeof stopChallengeStatusPolling === 'function') {
      stopChallengeStatusPolling();
    }
    if (screen !== 'museum' && typeof releaseMuseumViewResources === 'function') {
      releaseMuseumViewResources();
    } else if (screen !== 'museum' && typeof stopMuseumCardMediaLoading === 'function') {
      stopMuseumCardMediaLoading();
    }
    const controls = document.getElementById('header-controls');
    if (!controls) return;
    controls.dataset.screen = screen;

    const glyphs = {
      // Pediment, four columns and a base. Roof and base span the same width (the old one had an
      // extra frieze line and a base narrower than the roof), and the strokes are a little
      // heavier so it weighs about as much as the statistics bars next to it.
      museum: '<path d="M3.5 9 12 4l8.5 5z" stroke-width="1.8"/><path d="M6.5 12.2v5M10.2 12.2v5M13.8 12.2v5M17.5 12.2v5" stroke-width="2"/><path d="M3.5 20h17" stroke-width="2"/>',
      stats: '<path d="M6.5 18v-2M12 18v-7M17.5 18V6" stroke-width="3.2"/>',
      analytics: '<path d="M4 17.5l5-6 4 3 7-8"/><path d="M15 6.5h5v5"/>',
      account: '<circle cx="12" cy="8.5" r="3.5"/><path d="M5 20c.8-3.6 3.6-5.5 7-5.5s6.2 1.9 7 5.5"/>',
      back: '<path d="M14.5 5.5 8 12l6.5 6.5"/>',
      about: '<circle cx="12" cy="12" r="8.5"/><path d="M12 11v5.2"/><path d="M12 7.6v.2" stroke-width="2.4"/>',
      home: '<path d="M4 11.5 12 5l8 6.5"/><path d="M6.5 10v9.5h11V10"/>',
    };
    const glyph = name => `<svg class="header-glyph" viewBox="0 0 24 24" aria-hidden="true" focusable="false">${glyphs[name]}</svg>`;
    // Every shortcut also carries a visible name. On phones only the button for the screen being
    // viewed (and Museum on the home screen) is drawn expanded with it; the rest stay icons (CSS).
    const iconBtn = (name, label, action = '', extra = '') =>
      `<button class="btn-hint btn-header btn-header-icon btn-header-${name}" type="button"${action ? ` onclick="${action}"` : ''} title="${escapeHtml(label)}"${extra}>${glyph(name)}<span class="visually-hidden">${escapeHtml(label)}</span>${name !== 'back' ? `<span class="header-btn-label" aria-hidden="true">${escapeHtml(label)}</span>` : ''}</button>`;
    const backBtn = (action, label) => iconBtn('back', label, action);

    const current = name => screen === name ? ' aria-current="page"' : '';
    const statsBtn = currentUser ? iconBtn('stats', t('nav.stats'), 'showStatsDashboard()', current('stats')) : '';
    const analyticsBtn = isAnalyticsAdmin ? iconBtn('analytics', t('nav.analytics'), 'showAnalyticsDashboard()', current('analytics')) : '';

    const safeCurrentUser = escapeHtml(currentUser);
    const accountLabel = t('nav.accountOf', { name: safeCurrentUser });
    const accountInitial = escapeHtml(Array.from(String(currentUser || '').trim())[0]?.toLocaleUpperCase() || '?');
    const accountBtn = currentUser
      ? `<button class="btn-hint btn-header btn-header-icon btn-account btn-header-avatar" type="button" onclick="showAccountPanel()" title="${accountLabel}"${current('account')}><span class="header-avatar" aria-hidden="true">${accountInitial}</span><span class="visually-hidden">${accountLabel}</span><span class="header-btn-label" aria-hidden="true">${escapeHtml(t('nav.account'))}</span></button>`
      : '';
    const signInBtn = `<button class="btn-hint btn-header btn-with-icon" onclick="showLoginModal()">${glyph('account')}<span>${t('nav.signIn')}</span></button>`;

    const aboutBtn = iconBtn('about', t('nav.about'), 'showAbout()', current('about'));
    const navigation = iconBtn('museum', t('nav.museum'), 'showMuseum()', current('museum'))
      + analyticsBtn + (currentUser ? statsBtn + accountBtn : signInBtn) + aboutBtn;

    const map = {
      'login':        '',
      'difficulty':   navigation,
      'game':         backBtn("navigateToAppRoute('/')", t('nav.levels')) + navigation,
      'stats':        backBtn("navigateBackOrHome('/')", t('nav.back')) + navigation,
      'museum':       backBtn("navigateBackOrHome('/')", t('nav.back')) + navigation,
      'cladogram':    backBtn("navigateBackOrHome('/')", t('nav.back')) + navigation,
      'about':        backBtn("navigateBackOrHome('/')", t('nav.back')) + navigation,
      'practice-menu':backBtn("navigateToAppRoute('/')", t('nav.levels')) + navigation,
      'practice':     backBtn("navigateToAppRoute('/')", t('nav.levels')) + navigation,
      'friends':      backBtn("navigateBackOrHome('/')", t('nav.back')) + navigation,
      'challenge':    backBtn("navigateBackOrHome('/friends')", t('nav.friends')) + navigation,
      'analytics':    backBtn("navigateBackOrHome('/')", t('nav.back')) + navigation,
      'account':      backBtn("navigateBackOrHome('/')", t('nav.back')) + navigation,
    };

    // Every screen reserves the same complete menu, even when it only shows
    // Back or has no actions. Account/permission updates cannot resize the shell.
    controls.classList.toggle('stable-header-controls', true);
    const reserved = ' tabindex="-1" disabled';
    const sizingMenu = `
        <div class="header-controls-reserve" aria-hidden="true" inert>
          ${iconBtn('museum', t('nav.museum'), '', reserved)}
          ${iconBtn('analytics', t('nav.analytics'), '', reserved)}
          ${iconBtn('stats', t('nav.stats'), '', reserved)}
          <button class="btn-hint btn-header btn-header-icon header-account-reserve" type="button" tabindex="-1" disabled>${glyph('account')}<span class="visually-hidden">${t('common.player')}</span></button>
          ${iconBtn('about', t('nav.about'), '', reserved)}
        </div>`;
    const markup = sizingMenu + `<div class="header-controls-visible">${map[screen] || ''}</div>`;
    // Moving between screens keeps the same buttons and only changes which one is current, so the
    // existing buttons are kept and the highlight glides from one to the next.
    if (!patchHeaderControls(controls, markup)) {
        if (typeof cancelAnimationFrame === 'function') cancelAnimationFrame(headerGlideFrame);
        controls.removeAttribute?.('data-gliding');
        controls.innerHTML = markup;
    }
    // The dock carries the same buttons, plus a way home for phones (where it is the navigation).
    const dockHome = iconBtn('home', t('nav.levels'), "navigateToAppRoute('/')", current('difficulty'));
    renderAppDock(dockHome + (map[screen] || ''), Boolean(map[screen]));
    if (typeof updateStreakMarker === 'function') void updateStreakMarker();
}

// ── Floating dock ──────────────────────────────────────────────────────────────
// The header's destinations in a pill that floats over the content. On phones it is the
// navigation (the header keeps only Back) and scrolling down shrinks it to icons; on wider
// screens it appears once the header has scrolled away. Home shows on phones and Back on
// wider screens only (CSS). The highlight is never rebuilt, so it glides between destinations.
let appDockReady = false;

function renderAppDock(markup, visible) {
    const dock = typeof document.getElementById === 'function' ? document.getElementById('app-dock') : null;
    const buttons = dock?.querySelector?.('.app-dock-buttons');
    if (!buttons) return;
    dock.hidden = !visible;
    document.body?.classList?.toggle('has-app-dock', visible);
    buttons.innerHTML = visible ? markup : '';
    initAppDock(dock);
    if (typeof requestAnimationFrame === 'function') requestAnimationFrame(() => placeAppDockIndicator(dock));
}

function placeAppDockIndicator(dock) {
    const indicator = dock?.querySelector?.('.app-dock-indicator');
    if (!indicator) return;
    const current = [...dock.querySelectorAll('.app-dock-buttons > .btn-header[aria-current="page"]')]
        .find(button => button.offsetParent !== null);
    if (!current) {
        indicator.style.opacity = '0';
        return;
    }
    indicator.style.opacity = '1';
    indicator.style.transform = `translateX(${current.offsetLeft}px)`;
    indicator.style.width = `${current.offsetWidth}px`;
}

function initAppDock(dock) {
    if (appDockReady || typeof window === 'undefined' || typeof window.addEventListener !== 'function') return;
    appDockReady = true;
    const header = document.querySelector?.('.site-header');
    if (header && typeof IntersectionObserver === 'function') {
        new IntersectionObserver(([entry]) => dock.classList.toggle('is-shown', !entry.isIntersecting)).observe(header);
    }
    let lastY = window.scrollY;
    window.addEventListener('scroll', () => {
        const y = window.scrollY;
        if (y > lastY + 6 && y > 60) dock.classList.add('is-compact');
        else if (y < lastY - 6 || y < 20) dock.classList.remove('is-compact');
        lastY = y;
    }, { passive: true });
    // An on-screen keyboard would lift the dock over the field being typed in: step it aside while
    // one is open. Focus alone is not enough (the game focuses its field with no keyboard shown,
    // and a computer has none), so the keyboard is recognised by the visible area shrinking.
    const viewport = window.visualViewport;
    let fullHeight = window.innerHeight;
    const typingField = () => document.activeElement?.matches?.('input, textarea');
    const updateTyping = () => {
        if (!typingField()) fullHeight = Math.max(window.innerHeight, viewport?.height || 0);
        const visible = viewport ? viewport.height : window.innerHeight;
        dock.classList.toggle('is-typing', Boolean(typingField()) && fullHeight - visible > 150);
    };
    viewport?.addEventListener?.('resize', updateTyping);
    window.addEventListener('resize', updateTyping);
    document.addEventListener('focusin', updateTyping);
    document.addEventListener('focusout', () => setTimeout(updateTyping, 0));
    dock.addEventListener('transitionend', () => placeAppDockIndicator(dock));
    window.addEventListener('resize', () => placeAppDockIndicator(dock));
}

// Describes the shortcut buttons (not Back) so two renders can be compared.
function headerShortcutSignature(container) {
    return [...container.querySelectorAll(':scope > .btn-header:not(.btn-header-back)')]
        .map(button => `${button.className}|${button.getAttribute('onclick') || ''}|${button.title}`).join(';');
}

// Updates the visible header in place when only the current shortcut and Back differ.
// Returns false when the header has to be rebuilt (first render, login or logout, new language).
function patchHeaderControls(controls, markup) {
    if (typeof controls.querySelector !== 'function' || typeof document.createElement !== 'function') return false;
    const visible = controls.querySelector('.header-controls-visible');
    const reserve = controls.querySelector('.header-controls-reserve');
    if (!visible || !reserve) return false;
    const next = document.createElement('div');
    next.innerHTML = markup;
    const nextVisible = next.querySelector('.header-controls-visible');
    const nextReserve = next.querySelector('.header-controls-reserve');
    if (!nextVisible || !nextReserve || nextReserve.innerHTML !== reserve.innerHTML
        || headerShortcutSignature(nextVisible) !== headerShortcutSignature(visible)) return false;

    const oldBox = headerCurrentBox(visible);
    const shortcuts = [...visible.querySelectorAll(':scope > .btn-header:not(.btn-header-back)')];
    const wanted = [...nextVisible.querySelectorAll(':scope > .btn-header:not(.btn-header-back)')];
    shortcuts.forEach((button, index) => {
        if (wanted[index].getAttribute('aria-current')) button.setAttribute('aria-current', 'page');
        else button.removeAttribute('aria-current');
    });
    visible.querySelector(':scope > .btn-header-back')?.remove();
    const back = nextVisible.querySelector(':scope > .btn-header-back');
    if (back) visible.prepend(back);
    glideHeaderHighlight(controls, visible, oldBox);
    return true;
}

// Position of the current shortcut inside the header row, or null when none is highlighted.
function headerCurrentBox(visible) {
    const button = visible.querySelector(':scope > .btn-header[aria-current="page"]');
    return button ? headerBoxOf(visible, button) : null;
}

// Coordinates of a button in the space the highlight is drawn in: the padding box of the
// header, which is the nearest positioned ancestor of the row.
function headerBoxOf(visible, button) {
    const frame = visible.closest('.site-header') || visible;
    const origin = frame.getBoundingClientRect();
    const offsetLeft = origin.left + (frame.clientLeft || 0);
    const offsetTop = origin.top + (frame.clientTop || 0);
    const box = button.getBoundingClientRect();
    return { left: box.left - offsetLeft, right: box.right - offsetLeft, top: box.top - offsetTop, height: box.height };
}

let headerGlideFrame = 0;

// The highlight is a translucent pill drawn over the row. It travels from the previous current
// shortcut to the new one with its leading edge ahead of its trailing edge, so it stretches and
// then settles, instead of the gold outline just swapping buttons. On phones the buttons also
// change width, so the destination is read again on every frame.
function glideHeaderHighlight(controls, visible, fromBox) {
    cancelAnimationFrame(headerGlideFrame);
    visible.querySelector(':scope > .header-glide')?.remove();
    controls.removeAttribute('data-gliding');
    const target = visible.querySelector(':scope > .btn-header[aria-current="page"]');
    const reduced = globalThis.matchMedia?.('(prefers-reduced-motion: reduce)').matches;
    if (reduced || (!target && !fromBox) || typeof requestAnimationFrame !== 'function') return;

    const glide = document.createElement('span');
    glide.className = 'header-glide';
    glide.setAttribute('aria-hidden', 'true');
    visible.prepend(glide);
    controls.setAttribute('data-gliding', '');

    const targetBox = () => headerBoxOf(visible, target);
    const mix = (a, b, amount) => a + (b - a) * amount;
    const lead = p => 1 - Math.pow(1 - p, 3);
    const trail = p => p * p * (3 - 2 * p);
    const duration = 560;
    const started = performance.now();
    let last = fromBox;

    const frame = now => {
        if (!glide.isConnected) return;
        const p = Math.min(1, (now - started) / duration);
        const end = target ? targetBox() : last;
        const start = fromBox || end;
        const rightward = end.left >= start.left;
        const left = mix(start.left, end.left, rightward ? trail(p) : lead(p));
        const right = mix(start.right, end.right, rightward ? lead(p) : trail(p));
        last = { left, right, top: mix(start.top, end.top, p), height: mix(start.height, end.height, p) };
        glide.style.cssText = `left:${left}px;top:${last.top}px;width:${Math.max(0, right - left)}px;height:${last.height}px;`
            + `opacity:${!fromBox ? p : (!target ? 1 - p : 1)};`;
        if (p < 1) {
            headerGlideFrame = requestAnimationFrame(frame);
        } else {
            glide.remove();
            controls.removeAttribute('data-gliding');
        }
    };
    headerGlideFrame = requestAnimationFrame(frame);
}

// Rebuilds the header of the screen already shown, after account or admin
// access changes, without the screen-change side effects of a new name.
function refreshHeaderControls() {
    const screen = document.getElementById('header-controls')?.dataset.screen;
    if (screen) setHeaderControls(screen);
}

function escapeAppStateText(value) {
    return escapeHtml(value);
}

function renderAppState(message, { type = 'loading', detail = '', compact = false } = {}) {
    const safeType = ['loading', 'error', 'empty'].includes(type) ? type : 'loading';
    const role = safeType === 'error' ? 'alert' : 'status';
    return `<div class="app-state app-state-${safeType}${compact ? ' app-state-compact' : ''}"
                 role="${role}" aria-live="${safeType === 'error' ? 'assertive' : 'polite'}">
        <span class="app-state-icon" aria-hidden="true"></span>
        <div class="app-state-message">${escapeAppStateText(message)}</div>
        ${detail ? `<div class="app-state-detail">${escapeAppStateText(detail)}</div>` : ''}
    </div>`;
}

function focusAppScreenHeading(selector = '.screen-title', { documentTitle = '' } = {}) {
    queueMicrotask(() => {
        if (document.querySelector('.modal-overlay, .tutorial-overlay, [aria-modal="true"]')) return;
        const appContent = document.getElementById('app-content');
        const heading = appContent?.querySelector(selector);
        if (!heading || !heading.isConnected) return;

        heading.setAttribute('tabindex', '-1');
        try {
            heading.focus({ preventScroll: true });
        } catch (_error) {
            heading.focus();
        }

        const label = heading.textContent?.replace(/\s+/g, ' ').trim();
        // false keeps the title the HTML came with.
        if (documentTitle) document.title = documentTitle;
        else if (documentTitle !== false && label) document.title = `${label} - Phylosaur`;
    });
}

function isTopAppOverlay(overlay) {
    const overlays = document.querySelectorAll('[aria-modal="true"]');
    return overlay.isConnected && overlays[overlays.length - 1] === overlay;
}

function showModal(options) {
    return new Promise((resolve) => {
    const overlay = document.createElement('div');
    overlay.className = 'modal-overlay';
    overlay.dataset.appModal = 'true';
    overlay.setAttribute('role', 'dialog');
    overlay.setAttribute('aria-modal', 'true');
    // Titles may carry markup (an italic genus); the accessible name is its plain text.
    overlay.setAttribute('aria-label', String(options.title || 'Dialog').replace(/<[^>]*>/g, ''));
    
    const box = document.createElement('div');
    box.className = 'modal-box';
    box.tabIndex = -1;

    const previouslyFocused = document.activeElement;
    const previousBodyOverflow = document.body.style.overflow;
    
    let html = '<div class="modal-scroll-region">';
    
    if (options.title) {
        html += `<div class="modal-title">${options.title}</div>`;
    }
    
    if (options.message) {
        const messageId = `modal-message-${Date.now().toString(36)}${Math.random().toString(36).slice(2, 6)}`;
        overlay.setAttribute('aria-describedby', messageId);
        html += `<div class="modal-message" id="${messageId}">${options.message}</div>`;
    }
    
    if (options.info) {
        html += '<div class="modal-info">';
        options.info.forEach(item => {
        html += `
            <div class="modal-info-item">
            <span class="modal-info-label">${item.label}:</span>
            <span>${item.value}</span>
            </div>
        `;
        });
        html += '</div>';
    }

    html += '</div>';
    
    html += '<div class="modal-buttons">';
    
    if (options.buttons) {
        options.buttons.forEach((btn, index) => {
        const btnClass = btn.primary ? 'modal-btn-primary' : 'modal-btn-secondary';
        const autofocus = btn.autofocus ? ' data-autofocus="true"' : '';
        html += `<button class="modal-btn ${btnClass}" data-result="${btn.value}"${autofocus}>${btn.text}</button>`;
        });
    } else {
        html += `<button class="modal-btn modal-btn-primary" data-result="ok">${t('common.ok')}</button>`;
    }
    
    html += '</div>';
    
    box.innerHTML = html;
    overlay.appendChild(box);
    document.body.appendChild(overlay);
    document.body.style.overflow = 'hidden';

    let closed = false;
    let keyHandlerAttached = false;

    const closeModal = (result, { restoreFocus = true } = {}) => {
        if (closed) return;
        closed = true;
        clearTimeout(keyHandlerTimer);
        if (keyHandlerAttached) {
            document.removeEventListener('keydown', modalKeyHandler, true);
        }
        overlay.remove();
        document.body.style.overflow = previousBodyOverflow;
        if (restoreFocus && previouslyFocused instanceof HTMLElement && previouslyFocused.isConnected) {
            previouslyFocused.focus();
        }
        resolve(result);
    };

    const modalKeyHandler = event => {
        if (!isTopAppOverlay(overlay)) return;
        const buttons = box.querySelectorAll('.modal-btn');

        if (event.key === 'Tab') {
            const focusable = Array.from(box.querySelectorAll(
                'button:not([disabled]), a[href], input:not([disabled]), select:not([disabled]), textarea:not([disabled]), [tabindex]:not([tabindex="-1"])'
            ));

            if (!focusable.length) {
                event.preventDefault();
                box.focus();
                return;
            }

            const first = focusable[0];
            const last = focusable[focusable.length - 1];
            if (!box.contains(document.activeElement) || document.activeElement === box) {
                // Focus is on the dialog itself (e.g. after clicking plain text) or outside it.
                event.preventDefault();
                (event.shiftKey ? last : first).focus();
            } else if (event.shiftKey && document.activeElement === first) {
                event.preventDefault();
                last.focus();
            } else if (!event.shiftKey && document.activeElement === last) {
                event.preventDefault();
                first.focus();
            }
        } else if (event.key === 'Enter' && buttons.length === 1) {
            event.preventDefault();
            event.stopImmediatePropagation();
            closeModal(buttons[0].getAttribute('data-result'));
        } else if (event.key === 'Escape' && options.closeOnOverlay !== false) {
            event.preventDefault();
            event.stopImmediatePropagation();
            closeModal(null);
        }
    };

    // Attach after the event that opened the modal has finished propagating.
    const keyHandlerTimer = setTimeout(() => {
        if (closed) return;
        document.addEventListener('keydown', modalKeyHandler, true);
        keyHandlerAttached = true;
        if (!isTopAppOverlay(overlay)) return;
        const firstButton = box.querySelector('.modal-btn[data-autofocus]') || box.querySelector('.modal-btn');
        if (firstButton) firstButton.focus();
        else box.focus();
    }, 0);
    overlay.dismissAppOverlay = ({ restoreFocus = true } = {}) => closeModal(null, { restoreFocus });
    
    box.querySelectorAll('.modal-btn').forEach(btn => {
        btn.addEventListener('click', () => {
        closeModal(btn.getAttribute('data-result'));
        });
    });
    
    overlay.addEventListener('click', (e) => {
        if (e.target === overlay && options.closeOnOverlay !== false) {
        closeModal(null);
        }
    });
    });
}

function customAlert(title, message) {
    return showModal({
    title: title,
    message: message,
    buttons: [{ text: t('common.ok'), value: 'ok', primary: true }]
    });
}

function customConfirm(title, message, yesText = 'Yes', noText = 'No', { focusCancel = false } = {}) {
    return showModal({
    title: title,
    message: message,
    buttons: [
        { text: yesText, value: true, primary: true },
        { text: noText, value: false, primary: false, autofocus: focusCancel }
    ]
    });
}

function openImageLightbox(url, name, sourcePage = '', creditHtml = '') {
    const previousViewer = document.getElementById('image-lightbox');
    // Do not replace a covered viewer underneath a newer account/confirmation dialog.
    if (previousViewer && !isTopAppOverlay(previousViewer)) return;
    const previouslyFocused = previousViewer?.lightboxPreviouslyFocused || document.activeElement;
    previousViewer?.dismissAppOverlay({ restoreFocus: false });
    const previousBodyOverflow = document.body.style.overflow;
    const overlay = document.createElement('div');
    overlay.id = 'image-lightbox';
    overlay.className = 'image-lightbox';
    overlay.lightboxPreviouslyFocused = previouslyFocused;
    overlay.setAttribute('role', 'dialog');
    overlay.setAttribute('aria-modal', 'true');
    overlay.setAttribute('aria-label', t('media.imageViewer', { name }));
    overlay.tabIndex = -1;
    overlay.style.cssText = `
    position:fixed; top:0; left:0; right:0; bottom:0;
    background:rgba(0,0,0,0.92); z-index:10000;
    display:flex; flex-direction:column;
    align-items:center; justify-content:center;
    cursor:zoom-out; animation:fadeIn 0.2s ease;
    padding:20px;
    `;
    
    const fallbackCredit = `
        ${t('media.imageSource')} ${sourcePage ? `<a href="${escapeHtml(sourcePage)}" target="_blank" rel="noopener noreferrer"
            style="color:var(--color-muted); text-decoration:none;">Wikimedia Commons</a>` : 'Wikimedia Commons'}
    `;

    overlay.innerHTML = `
    <button class="image-lightbox-close museum-image-viewer-close" type="button"
        aria-label="${escapeHtml(t('museum.closeImage'))}">×</button>
    <img src="${escapeHtml(url)}" alt="${escapeHtml(name)}"
        style="max-width:90vw; max-height:min(80vh, calc(100dvh - 150px)); border-radius:8px;
                border:2px solid var(--border-subtle); box-shadow:0 8px 40px rgba(0,0,0,0.8);" />
    <div style="margin-top:16px; font-family:var(--font-text); font-style:italic;
                color:var(--color-accent); font-size:1.1em; letter-spacing:1px;">${escapeHtml(name)}</div>
    <div style="margin-top:8px; font-size:0.82em; color:var(--border-subtle); letter-spacing:1px;">
        ${creditHtml || fallbackCredit}
    </div>
    <div style="margin-top:16px; color:var(--border-subtle); font-size:0.8em; letter-spacing:2px;">
        ${t('media.closeAnywhere')}
    </div>
    `;
    
    overlay.querySelectorAll('a').forEach(link => {
        link.addEventListener('click', event => event.stopPropagation());
    });

    let closed = false;
    const closeLightbox = ({ restoreFocus = true } = {}) => {
        if (closed) return;
        closed = true;
        const wasTop = isTopAppOverlay(overlay);
        const hadFocus = overlay.contains(document.activeElement);
        document.removeEventListener('keydown', lightboxKeyHandler, true);
        overlay.remove();
        document.body.style.overflow = previousBodyOverflow;
        if (restoreFocus && wasTop && hadFocus
            && previouslyFocused instanceof HTMLElement && previouslyFocused.isConnected) {
            previouslyFocused.focus({ preventScroll: true });
        }
    };

    const lightboxKeyHandler = event => {
        if (!isTopAppOverlay(overlay)) return;
        if (event.key === 'Escape') {
            event.preventDefault();
            event.stopImmediatePropagation();
            closeLightbox();
        } else if (event.key === 'Tab') {
            const controls = Array.from(overlay.querySelectorAll(
                'button:not([disabled]):not([hidden]), a[href]:not([hidden]), [tabindex="0"]:not([hidden])'
            ));
            const first = controls[0];
            const last = controls.at(-1);
            if (!first) {
                event.preventDefault();
                overlay.focus({ preventScroll: true });
            } else if (!controls.includes(document.activeElement)
                || (event.shiftKey && document.activeElement === first)
                || (!event.shiftKey && document.activeElement === last)) {
                event.preventDefault();
                (event.shiftKey ? last : first).focus({ preventScroll: true });
            }
        }
    };

    overlay.dismissAppOverlay = closeLightbox;
    overlay.addEventListener('click', () => {
        if (isTopAppOverlay(overlay)) closeLightbox();
    });
    document.body.appendChild(overlay);
    document.body.style.overflow = 'hidden';
    document.addEventListener('keydown', lightboxKeyHandler, true);
    overlay.querySelector('.image-lightbox-close').focus({ preventScroll: true });
}

let cladeInfoRequestId = 0;
// The last encyclopedia entry actually shown in the clade panel of the current game.
let lastCladeInfoShown = null;

function formatTaxonName(name) {
    const safeName = escapeChallengeHtml(name);
    const isGenus = [...(database || []), ...(fullDatabase || [])].some(dino => dino?.nome === name);
    return isGenus ? `<em>${safeName}</em>` : safeName;
}

// During a game the client only holds genus names (no lineages) and the Museum catalog is
// not loaded, so the ancestors of a clade are read from the server catalog, once and only
// when a clade has no entry of its own. (phylosaur_db.json is not published, so it cannot
// be used here.) Its lineages are the same ones the Museum uses; a clade's ancestors never
// depend on what the player has discovered.
let cladeLineageCatalogPromise = null;

function loadCladeLineageCatalog() {
    if (typeof callGameApi !== 'function') return Promise.resolve([]);
    if (!cladeLineageCatalogPromise) {
        cladeLineageCatalogPromise = callGameApi('catalog')
            .then(catalog => (Array.isArray(catalog?.dinosaurs) ? catalog.dinosaurs : []))
            .catch(() => { cladeLineageCatalogPromise = null; return []; });
    }
    return cladeLineageCatalogPromise;
}

// Ancestors of a clade or genus, nearest first, read from the catalog's lineages.
function getCladeAncestors(name, extraCatalog = []) {
    const catalog = [...(database || []), ...(fullDatabase || []), ...extraCatalog];
    const genus = catalog.find(dino => dino?.nome === name && Array.isArray(dino.linhagem));
    if (genus) return [...genus.linhagem].reverse();
    for (const dino of catalog) {
        const lineage = Array.isArray(dino?.linhagem) ? dino.linhagem : null;
        const index = lineage ? lineage.indexOf(name) : -1;
        if (index > 0) return lineage.slice(0, index).reverse();
    }
    return [];
}

// When a clade has no encyclopedia entry, the player still gets context from the
// closest ancestor that has one; the caller labels it so it never looks like an error.
async function fetchCladeInfoWithFallback(cladeName) {
    const own = await fetchWikipediaInfo(cladeName);
    if (own) return { info: own, usedClade: cladeName };
    // Ask for every ancestor at once instead of one after another (up to 8 round
    // trips for an obscure clade), then keep the nearest one that has an entry.
    let ancestors = getCladeAncestors(cladeName);
    if (ancestors.length === 0) ancestors = getCladeAncestors(cladeName, await loadCladeLineageCatalog());
    ancestors = ancestors.slice(0, 8);
    const results = await Promise.all(ancestors.map(ancestor =>
        Promise.resolve().then(() => fetchWikipediaInfo(ancestor)).catch(() => null)));
    const nearest = results.findIndex(Boolean);
    if (nearest >= 0) return { info: results[nearest], usedClade: ancestors[nearest] };
    return { info: null, usedClade: cladeName };
}

async function showCladeInfo(cladeName, options = {}) {
    const infoDiv = document.getElementById('clade-info');
    if (!infoDiv || !cladeName) return;

    const requestId = ++cladeInfoRequestId;
    const heading = options.heading || t('tree.clade');
    infoDiv.innerHTML = `
    <div class="clade-info">
        <div class="loading">${t('tree.loadingInfo', { clade: escapeChallengeHtml(cladeName) })}</div>
    </div>
    `;
    if (options.reveal && globalThis.matchMedia?.('(max-width: 768px)').matches) {
        infoDiv.scrollIntoView?.({ block: 'nearest', behavior: 'smooth' });
    }

    let { info: wikiInfo, usedClade } = await fetchCladeInfoWithFallback(cladeName);
    if (requestId !== cladeInfoRequestId || !infoDiv.isConnected) return;

    // Neither this clade nor any ancestor could be read (a missing page, or the encyclopedia
    // being slow): keep what the player was already reading instead of replacing it with an
    // empty notice, and say which clade it belongs to.
    if (!wikiInfo && lastCladeInfoShown && lastCladeInfoShown.clade !== cladeName) {
        wikiInfo = lastCladeInfoShown.info;
        usedClade = lastCladeInfoShown.clade;
    }
    if (wikiInfo) lastCladeInfoShown = { clade: usedClade, info: wikiInfo };

    if (!wikiInfo) {
    infoDiv.innerHTML = `
        <div class="clade-info">
        <h3>${escapeChallengeHtml(heading)}: ${formatTaxonName(cladeName)}</h3>
        <p class="clade-empty-copy">${t('tree.noEncyclopedia')}</p>
        </div>
    `;
    return;
    }

    const fallbackNote = usedClade !== cladeName
        ? `<p class="clade-fallback-note">${t('tree.fallbackClade', {
            ancestor: `<span class="clade-fallback-name">${escapeChallengeHtml(usedClade)}</span>`
        })}</p>`
        : '';
    let html = `<div class="clade-info"><h3>${escapeChallengeHtml(heading)}: ${formatTaxonName(cladeName)}</h3>${fallbackNote}<div class="clade-content">`;
    
    if (wikiInfo.image) {
    html += `<img src="${escapeChallengeHtml(wikiInfo.image)}" alt="${escapeChallengeHtml(wikiInfo.title)}" class="clade-image" />`;
    }
    
    html += `
    <div class="clade-text">
        ${wikiInfo.description 
        ? `<p>${renderEncyclopediaHtml(wikiInfo.description, wikiInfo.italicTerms)}</p>`
        : `<p class="clade-empty-copy">${t('tree.descriptionUnavailable')}</p>`
        }
        ${wikiInfo.isLanguageFallback
          ? `<p class="encyclopedia-language-note">${t('encyclopedia.englishFallback')}</p>` : ''}
        <a href="${escapeChallengeHtml(wikiInfo.url)}" target="_blank" rel="noopener" class="clade-link">${t('tree.encyclopedia')}</a>
    </div>
    `;
    
    html += '</div></div>';
    infoDiv.innerHTML = html;
}

async function updateCladeInfo() {
    const infoDiv = document.getElementById('clade-info');
    if (!infoDiv) return;

    const bestGuess = guesses.reduce((best, candidate) =>
        Number(candidate?.proximity?.matches || 0) > Number(best?.proximity?.matches || 0)
            ? candidate
            : best,
    null);
    const bestGuessDepth = Number(bestGuess?.proximity?.matches || 0);
    const bestGuessClade = bestGuess?.proximity?.lastCommonClade || null;

    const deepestHint = hintHistory.reduce((best, hint) => {
        if (!hint?.cladeName) return best;
        return Number(hint.depth || 0) > Number(best?.depth || 0) ? hint : best;
    }, null);
    const deepestHintDepth = Number(deepestHint?.depth || 0);

    const useHintClade = Boolean(deepestHint?.cladeName)
        && deepestHintDepth >= bestGuessDepth;
    const selectedClade = useHintClade ? deepestHint.cladeName : bestGuessClade;

    if (!selectedClade) {
        lastCladeInfoShown = null;
        cladeInfoRequestId++;
        infoDiv.innerHTML = '';
        return;
    }

    await showCladeInfo(selectedClade, {
        heading: useHintClade ? t('tree.deepestRevealed') : t('tree.recentAncestor')
    });
}

function updateGuessHistory() {
    const historyDiv = document.getElementById('guess-history');

    if (!historyDiv) return;

    if (guesses.length === 0 && hintHistory.length === 0) {
        historyDiv.innerHTML = '';
        return;
    }

    const wasExpanded = Boolean(historyDiv.querySelector('details.guess-history-details')?.open);
    const latestGuessIndex = guesses.length - 1;
    const latestGuess = latestGuessIndex >= 0 ? guesses[latestGuessIndex] : null;
    const entryCount = guesses.length + hintHistory.length;
    let latestMarkup = '';

    if (latestGuess) {
        const latestClade = latestGuess.proximity.lastCommonClade
            ? `<div class="latest-guess-clade">${t('history.lastCommon', {
                clade: escapeHtml(latestGuess.proximity.lastCommonClade)
            })}</div>`
            : '';
        const explanationButton = currentGameMode === 'practice'
            && latestGuess.dino.nome !== targetDino?.nome
            ? `<button type="button" class="guess-explain-button latest-guess-explain" onclick="explainPracticeGuess(${latestGuessIndex})">${t('history.explain')}</button>`
            : '';

        latestMarkup = `
        <article class="latest-guess" aria-live="polite" aria-atomic="true">
            <div class="latest-guess-kicker">${t('history.latestGuess')}</div>
            <div class="latest-guess-main">
                <span class="latest-guess-name">${escapeHtml(latestGuess.dino.nome)}</span>
                <span class="latest-guess-match">${t('history.nodes', {
                    matches: latestGuess.proximity.matches,
                    depth: currentTargetDepth,
                    percent: latestGuess.proximity.percentage
                })}</span>
            </div>
            ${latestClade}
            ${explanationButton}
        </article>`;
    }

    let historyItems = '';

    if (hintHistory.length > 0) {
        hintHistory.slice().reverse().forEach(hint => {
            const isCladeHint = Boolean(hint.cladeName);
            const hintName = isCladeHint
                ? t('history.cladeHint', { clade: escapeHtml(hint.cladeName) })
                : t('history.nameHint');
            const hintDetail = isCladeHint
                ? t('history.revealedDepth', { depth: hint.depth })
                : escapeHtml(hint.message || t('game.nameHintFallback'));
            historyItems += `
            <div class="guess-item guess-item-hint">
                <span class="guess-name">${hintName}</span>
                <span class="guess-match">${hintDetail}</span>
            </div>
            `;
        });
    }

    guesses.slice().reverse().forEach((guess, reverseIndex) => {
        const guessIndex = guesses.length - reverseIndex - 1;
        const divInfo = guess.proximity.lastCommonClade
            ? ` → ${t('history.lastCommon', { clade: escapeHtml(guess.proximity.lastCommonClade) })}`
            : '';
        const explanationButton = currentGameMode === 'practice' && guess.dino.nome !== targetDino?.nome
            ? `<button type="button" class="guess-explain-button" onclick="explainPracticeGuess(${guessIndex})">${t('history.explain')}</button>`
            : '';

        historyItems += `
            <div class="guess-item">
                <span class="guess-name">${escapeHtml(guess.dino.nome)}${divInfo}</span>
                <span class="guess-match">${t('history.nodes', {
                    matches: guess.proximity.matches,
                    depth: currentTargetDepth,
                    percent: guess.proximity.percentage
                })}</span>
                ${explanationButton}
            </div>
        `;
    });

    historyDiv.innerHTML = `${latestMarkup}
        <details class="guess-history-details"${wasExpanded ? ' open' : ''}>
            <summary>
                <span class="guess-history-title">${t('history.title')}</span>
                <span class="guess-history-count">${t(entryCount === 1 ? 'history.entryCountOne' : 'history.entryCount', { count: entryCount })}</span>
            </summary>
            <div class="guess-history-list">${historyItems}</div>
        </details>`;
}