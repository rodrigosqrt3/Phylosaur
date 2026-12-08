// ═══════════════════════════════════════════════════════════════════════
// GLOBAL COLLAPSED STATE (Accessible globally)
// ═══════════════════════════════════════════════════════════════════════
if (typeof window.collapsedClades === 'undefined') {
    window.collapsedClades = new Set();
}

if (typeof window.currentTreeSnapshot === 'undefined') {
    window.currentTreeSnapshot = null;
}

if (typeof window.treeAnimationState === 'undefined') {
    window.treeAnimationState = {
        nodeKeys: new Set(),
        edgeKeys: new Set(),
        hasRendered: false,
        mode: 'restore',
        focusKey: null
    };
}

if (typeof window.treeViewState === 'undefined') {
    window.treeViewState = {
        bestFocusKey: null,
        latestFocusKey: null,
        bestCladeName: 'Dinosauria',
        latestLabel: ''
    };
}

const TREE_ZOOM_LEVELS = Object.freeze([0.5, 0.67, 0.8, 1, 1.25, 1.5, 2]);
// The +/- buttons step through the levels above; "see everything" and pinching can land
// anywhere in between, down to a smaller overview scale.
const TREE_ZOOM_MIN = 0.25;
const TREE_ZOOM_MAX = 2;
const TREE_ZOOM_STORAGE_KEY = 'phylosaur-tree-zoom';

if (typeof window.treeZoom === 'undefined') {
    window.treeZoom = 1;
    try {
        const stored = Number(localStorage.getItem(TREE_ZOOM_STORAGE_KEY));
        if (TREE_ZOOM_LEVELS.includes(stored)) window.treeZoom = stored;
    } catch (_err) {}
}

function resetTreeAnimationState() {
    window.treeAnimationState = {
        nodeKeys: new Set(),
        edgeKeys: new Set(),
        hasRendered: false,
        mode: 'restore',
        focusKey: null
    };
    window.treeViewState = {
        bestFocusKey: null,
        latestFocusKey: null,
        bestCladeName: 'Dinosauria',
        latestLabel: ''
    };
}

function setTreeAnimationMode(mode, focusKey = null) {
    window.treeAnimationState.mode = mode || 'default';
    window.treeAnimationState.focusKey = focusKey;
}

function getTreeAnimationMode() {
    return window.treeAnimationState?.mode || 'default';
}

function makeTreeElementInteractive(element, label, activate) {
    element.setAttribute('role', 'button');
    element.setAttribute('tabindex', '0');
    element.setAttribute('aria-label', label);

    element.addEventListener('click', event => activate(event));
    element.addEventListener('keydown', event => {
        if (event.target !== element || (event.key !== 'Enter' && event.key !== ' ')) return;
        event.preventDefault();
        activate(event);
    });
}

function getTreeElementByKey(key) {
    if (!key) return null;
    const svg = document.getElementById('tree-svg');
    if (!svg) return null;

    return Array.from(svg.querySelectorAll('[data-tree-key]')).find(element => {
        return element.dataset.treeKey === key || `display:${element.dataset.treeDisplay}` === key;
    }) || null;
}

function centerTreeElement(element, behavior = 'smooth') {
    const container = document.getElementById('tree-container');
    if (!container || !element) return false;

    const containerRect = container.getBoundingClientRect();
    const targetRect = element.getBoundingClientRect();
    const left = targetRect.left + targetRect.width / 2 - (containerRect.left + containerRect.width / 2);
    const top = targetRect.top + targetRect.height / 2 - (containerRect.top + containerRect.height / 2);
    const reduceMotion = window.matchMedia?.('(prefers-reduced-motion: reduce)').matches;

    container.scrollBy({
        left,
        top,
        behavior: reduceMotion ? 'auto' : behavior
    });
    return true;
}

function centerTreeRootOnMobile(container) {
    if (!container || container.dataset.mobileRootPositioned === 'true') return false;
    if (!window.matchMedia?.('(max-width: 768px)').matches) return false;

    const root = getTreeElementByKey('node:Dinosauria');
    if (!root) return false;

    const containerRect = container.getBoundingClientRect();
    const rootRect = root.getBoundingClientRect();
    const rootCenter = rootRect.left + rootRect.width / 2;
    const viewportCenter = containerRect.left + containerRect.width / 2;

    container.scrollLeft += rootCenter - viewportCenter;
    container.dataset.mobileRootPositioned = 'true';
    return true;
}

function focusTreeKey(key, options = {}) {
    if (!key) return;

    const focusVisibleElement = () => {
        const element = getTreeElementByKey(key);
        if (element) centerTreeElement(element, options.behavior || 'smooth');
    };

    if (getTreeElementByKey(key)) {
        focusVisibleElement();
        return;
    }

    if (options.expand !== false && window.collapsedClades.size && window.currentTreeSnapshot) {
        expandTreeAncestorsOf(key);
        renderTreeSnapshot(window.currentTreeSnapshot);
        requestAnimationFrame(() => requestAnimationFrame(focusVisibleElement));
    }
}

function expandTreeAncestorsOf(key) {
    const snapshot = window.currentTreeSnapshot;
    const parentOf = new Map();
    (snapshot?.nodes || []).forEach(node => (node.children || []).forEach(child => parentOf.set(child, node.name)));
    let start = null;
    if (key.startsWith('node:')) {
        start = parentOf.get(key.slice('node:'.length)) || null;
    } else {
        const leaf = (snapshot?.leaves || []).find(item => `leaf:${item.name}` === key
            || `display:${item.displayName}` === key);
        start = leaf?.parentNode || null;
    }
    if (!start) {
        window.collapsedClades.clear();
        return;
    }
    for (let clade = start; clade; clade = parentOf.get(clade)) window.collapsedClades.delete(clade);
}

// The key of the node a node or leaf hangs from, read from the current snapshot.
function getTreeParentKey(key) {
    const snapshot = window.currentTreeSnapshot;
    if (!key || !snapshot) return null;
    if (key.startsWith('node:')) {
        const name = key.slice('node:'.length);
        const parent = (snapshot.nodes || []).find(node => (node.children || []).includes(name));
        return parent ? `node:${parent.name}` : null;
    }
    const leaf = (snapshot.leaves || []).find(item => `leaf:${item.name}` === key
        || `display:${item.displayName}` === key);
    return leaf?.parentNode ? `node:${leaf.parentNode}` : null;
}

// After a guess the camera frames the new branch together with the node it hangs from,
// so the player sees where it joined the tree. When both do not fit in the panel it
// falls back to centering the new branch alone.
function frameTreeFocus(focusTarget, { zoomed = false } = {}) {
    const container = document.getElementById('tree-container');
    if (!container || !focusTarget) return false;
    const parent = getTreeElementByKey(getTreeParentKey(focusTarget.dataset?.treeKey || ''));
    if (!parent) return centerTreeElement(focusTarget);

    const a = focusTarget.getBoundingClientRect();
    const b = parent.getBoundingClientRect();
    const left = Math.min(a.left, b.left);
    const right = Math.max(a.right, b.right);
    const top = Math.min(a.top, b.top);
    const bottom = Math.max(a.bottom, b.bottom);
    const spanW = right - left;
    const spanH = bottom - top;
    if (spanW > container.clientWidth - 24 || spanH > container.clientHeight - 24) {
        // Too far apart: zoom out just enough to bring both in (labels stay at least ~10px),
        // then frame them. Only once per guess, and never zooms in.
        const factor = Math.min((container.clientWidth - 24) / spanW, (container.clientHeight - 24) / spanH);
        const target = Math.max(0.67, window.treeZoom * factor);
        if (!zoomed && target < window.treeZoom - 0.02) {
            window.treeFitZoom = null;
            setTreeZoom(target);
            requestAnimationFrame(() => frameTreeFocus(focusTarget, { zoomed: true }));
            return true;
        }
        return centerTreeElement(focusTarget);
    }
    const containerRect = container.getBoundingClientRect();
    const reduceMotion = window.matchMedia?.('(prefers-reduced-motion: reduce)').matches;
    container.scrollBy({
        left: (left + right) / 2 - (containerRect.left + containerRect.width / 2),
        top: (top + bottom) / 2 - (containerRect.top + containerRect.height / 2),
        behavior: reduceMotion ? 'auto' : 'smooth'
    });
    return true;
}

function focusTreeBestTrail() {
    focusTreeKey(window.treeViewState?.bestFocusKey, { expand: true });
}

function focusTreeLatest() {
    focusTreeKey(window.treeViewState?.latestFocusKey, { expand: true });
}

function focusTreeRoot() {
    focusTreeKey('node:Dinosauria', { expand: false });
}

function expandAllTreeClades() {
    if (!window.collapsedClades.size || !window.currentTreeSnapshot) return;
    window.collapsedClades.clear();
    renderTreeSnapshot(window.currentTreeSnapshot);
}

function ensureTreeToolbar(container) {
    const toolbarHost = document.getElementById('tree-toolbar-host');
    let toolbar = toolbarHost?.querySelector('.tree-toolbar') || null;
    if (!toolbar && !toolbarHost) {
        const previousToolbar = container.previousElementSibling;
        if (previousToolbar?.classList.contains('tree-toolbar')) toolbar = previousToolbar;
    }
    if (!toolbar) {
        toolbar = document.createElement('div');
        toolbar.className = 'tree-toolbar';
        toolbar.innerHTML = `
            <div class="tree-toolbar-copy" aria-live="polite">
                <span class="tree-toolbar-kicker">${t('tree.bestTrail')}</span>
                <strong class="tree-toolbar-clade">Dinosauria</strong>
            </div>
            <div class="tree-toolbar-actions">
                <button type="button" class="tree-toolbar-btn" data-tree-action="best">${t('tree.bestAction')}</button>
                <button type="button" class="tree-toolbar-btn" data-tree-action="latest">${t('tree.latestMove')}</button>
                <button type="button" class="tree-toolbar-btn" data-tree-action="root">${t('tree.root')}</button>
                <button type="button" class="tree-toolbar-btn" data-tree-action="expand">${t('tree.expandAll')}</button>
            </div>
        `;
        toolbar.addEventListener('click', event => {
            const action = event.target.closest('[data-tree-action]')?.dataset.treeAction;
            if (action === 'best') focusTreeBestTrail();
            if (action === 'latest') focusTreeLatest();
            if (action === 'root') focusTreeRoot();
            if (action === 'expand') expandAllTreeClades();
        });
        if (!toolbarHost) container.parentNode.insertBefore(toolbar, container);
    }
    if (toolbarHost && toolbar.parentNode !== toolbarHost) toolbarHost.appendChild(toolbar);

    const clade = toolbar.querySelector('.tree-toolbar-clade');
    const latestButton = toolbar.querySelector('[data-tree-action="latest"]');
    const expandButton = toolbar.querySelector('[data-tree-action="expand"]');
    if (clade) clade.textContent = window.treeViewState.bestCladeName || 'Dinosauria';
    if (latestButton) {
        latestButton.disabled = !window.treeViewState.latestFocusKey;
        latestButton.title = window.treeViewState.latestLabel
            ? t('tree.center', { label: window.treeViewState.latestLabel })
            : t('tree.nothingToCenter');
    }
    if (expandButton) expandButton.disabled = window.collapsedClades.size === 0;
}

function ensureTreeZoomDock(container) {
    let dock = container.parentElement?.querySelector(':scope > .tree-zoom-dock')
        || container.querySelector(':scope > .tree-zoom-dock');
    if (!dock) {
        dock = document.createElement('div');
        dock.className = 'tree-zoom-dock';
        dock.innerHTML = `
            <div class="tree-zoom" role="group" aria-label="${t('tree.zoom')}">
                <button type="button" class="tree-zoom-btn" data-tree-zoom="in" aria-label="${t('tree.zoomIn')}" title="${t('tree.zoomIn')}">+</button>
                <button type="button" class="tree-zoom-btn tree-zoom-value" data-tree-zoom="reset" aria-label="${t('tree.zoomReset')}" title="${t('tree.zoomReset')}">100%</button>
                <button type="button" class="tree-zoom-btn" data-tree-zoom="out" aria-label="${t('tree.zoomOut')}" title="${t('tree.zoomOut')}">&minus;</button>
                <button type="button" class="tree-zoom-btn tree-zoom-fit" data-tree-zoom="fit" aria-label="${t('game.treeFit')}" title="${t('game.treeFit')}">
                    <svg viewBox="0 0 16 16" width="14" height="14" aria-hidden="true" focusable="false"><path d="M2 6V2h4M10 2h4v4M14 10v4h-4M6 14H2v-4" fill="none" stroke="currentColor" stroke-width="1.6" stroke-linecap="round" stroke-linejoin="round"/></svg>
                </button>
            </div>
        `;
        dock.addEventListener('click', event => {
            const action = event.target.closest('[data-tree-zoom]')?.dataset.treeZoom;
            if (action === 'out') { window.treeFitZoom = null; stepTreeZoom(-1); }
            if (action === 'in') { window.treeFitZoom = null; stepTreeZoom(1); }
            if (action === 'reset') { window.treeFitZoom = null; setTreeZoom(1); }
            if (action === 'fit') fitTreeToView();
        });
    }
    const frame = container.parentElement?.classList.contains('tree-frame') ? container.parentElement : null;
    if (frame) {
        if (dock.parentNode !== frame) frame.appendChild(dock);
    } else {
        const wrapper = document.getElementById('tree-scroll-wrapper');
        if (wrapper?.parentNode === container && dock.nextElementSibling !== wrapper) {
            container.insertBefore(dock, wrapper);
        }
    }
    updateTreeZoomControls();
}

function updateTreeZoomControls() {
    const dock = document.querySelector('.tree-zoom-dock');
    if (!dock) return;
    const zoom = window.treeZoom;
    const value = dock.querySelector('[data-tree-zoom="reset"]');
    const zoomOut = dock.querySelector('[data-tree-zoom="out"]');
    const zoomIn = dock.querySelector('[data-tree-zoom="in"]');
    if (value) value.textContent = `${Math.round(zoom * 100)}%`;
    if (zoomOut) zoomOut.disabled = zoom <= TREE_ZOOM_LEVELS[0];
    if (zoomIn) zoomIn.disabled = zoom >= TREE_ZOOM_LEVELS[TREE_ZOOM_LEVELS.length - 1];
}

function stepTreeZoom(direction) {
    // From an in-between zoom (after "see everything" or a pinch) the next level in the
    // chosen direction, not a jump relative to a list position that does not exist.
    const current = window.treeZoom;
    const next = direction > 0
        ? (TREE_ZOOM_LEVELS.find(level => level > current + 0.001) ?? TREE_ZOOM_LEVELS[TREE_ZOOM_LEVELS.length - 1])
        : ([...TREE_ZOOM_LEVELS].reverse().find(level => level < current - 0.001) ?? TREE_ZOOM_LEVELS[0]);
    setTreeZoom(next);
}

function setTreeZoom(zoom) {
    if (!Number.isFinite(zoom) || zoom < TREE_ZOOM_MIN || zoom > TREE_ZOOM_MAX) return;
    zoom = Math.round(zoom * 100) / 100;
    if (zoom === window.treeZoom) return;

    const container = document.getElementById('tree-container');
    const centerX = container && container.scrollWidth
        ? (container.scrollLeft + container.clientWidth / 2) / container.scrollWidth : 0.5;
    const centerY = container && container.scrollHeight
        ? (container.scrollTop + container.clientHeight / 2) / container.scrollHeight : 0;

    window.treeZoom = zoom;
    // Only the named levels are remembered between visits; an overview or pinch is momentary.
    if (TREE_ZOOM_LEVELS.includes(zoom)) {
        try { localStorage.setItem(TREE_ZOOM_STORAGE_KEY, String(zoom)); } catch (_err) {}
    }
    updateTreeZoomControls();

    if (layoutTreeSvg() && container) {
        container.scrollLeft = centerX * container.scrollWidth - container.clientWidth / 2;
        container.scrollTop = centerY * container.scrollHeight - container.clientHeight / 2;
    }
}

// The base scale before the player's zoom. Labels are drawn at 11-15px; the floor keeps
// them at that size on large screens instead of shrinking a tall, narrow first-guess
// tree to fit its height. The container scrolls and the zoom dock can still zoom out.
function getTreeAutoScale(container, naturalW, naturalH) {
  const isCompact = window.matchMedia?.('(max-width: 768px)').matches;
  const availW = container.clientWidth - (isCompact ? 24 : 44);
  const availH = Math.max(300, Math.min(window.innerHeight * (isCompact ? 0.58 : 0.62), 680)) - 40;
  const fit = Math.min(availW / naturalW, availH / naturalH);
  return Math.max(1, Math.min(isCompact ? 1.15 : 1.35, fit));
}

// "See everything": the zoom at which the whole tree fits the panel (never larger than
// 100%). Pressing it again goes back to where the player was.
function fitTreeToView() {
  const container = document.getElementById('tree-container');
  const wrapper = document.getElementById('tree-scroll-wrapper');
  const naturalW = Number(wrapper?.dataset.naturalWidth);
  const naturalH = Number(wrapper?.dataset.naturalHeight);
  if (!container || !naturalW || !naturalH) return;

  if (window.treeFitZoom && Math.abs(window.treeZoom - window.treeFitZoom) < 0.011) {
    const back = window.treeZoomBeforeFit || 1;
    window.treeFitZoom = null;
    setTreeZoom(back);
    focusTreeLatest();
    return;
  }
  const auto = getTreeAutoScale(container, naturalW, naturalH);
  const needed = Math.min((container.clientWidth - 24) / naturalW, (container.clientHeight - 24) / naturalH) / auto;
  const target = Math.max(TREE_ZOOM_MIN, Math.min(1, Math.floor(needed * 100) / 100));
  window.treeZoomBeforeFit = window.treeZoom;
  window.treeFitZoom = Math.round(target * 100) / 100;
  setTreeZoom(window.treeFitZoom);
  const reduceMotion = window.matchMedia?.('(prefers-reduced-motion: reduce)').matches;
  container.scrollTo({
    left: Math.max(0, (container.scrollWidth - container.clientWidth) / 2),
    top: 0,
    behavior: reduceMotion ? 'auto' : 'smooth'
  });
}

function layoutTreeSvg() {
  const container = document.getElementById('tree-container');
  const wrapper = document.getElementById('tree-scroll-wrapper');
  const svg = document.getElementById('tree-svg');
  const naturalW = Number(wrapper?.dataset.naturalWidth);
  const naturalH = Number(wrapper?.dataset.naturalHeight);
  if (!container || !svg || !naturalW || !naturalH) return false;

  const isCompact = window.matchMedia?.('(max-width: 768px)').matches;
  const availW = container.clientWidth - (isCompact ? 24 : 44);
  const autoScale = getTreeAutoScale(container, naturalW, naturalH);
  const scale = autoScale * window.treeZoom;
  const width = naturalW * scale;
  const height = naturalH * scale;

  wrapper.style.transform = 'none';
  wrapper.style.width = '';
  wrapper.style.height = '';
  svg.setAttribute('width', naturalW);
  svg.setAttribute('height', naturalH);
  svg.style.width = `${width}px`;
  svg.style.height = `${height}px`;
  svg.style.margin = '0 auto';
  container.style.overflowX = width > availW + 1 ? 'auto' : 'hidden';
  return true;
}

function toggleCladeCollapse(clade) {
    const hadFocus = document.activeElement?.dataset?.treeToggle === clade;
    if (window.collapsedClades.has(clade)) {
        window.collapsedClades.delete(clade);
    } else {
        window.collapsedClades.add(clade);
    }
    if (window.currentTreeSnapshot) {
        renderTreeSnapshot(window.currentTreeSnapshot);
    }
    if (hadFocus) {
        const toggle = [...document.querySelectorAll('[data-tree-toggle]')]
            .find(element => element.dataset.treeToggle === clade);
        toggle?.focus({ preventScroll: true });
    }
}

function initTreePanning() {
  const container = document.getElementById('tree-container');
  if (!container || container.dataset.panInitialized === 'true') return;

  container.dataset.panInitialized = 'true';

  let isDown = false;
  let startX, startY, scrollLeft, scrollTop;

  container.addEventListener('mousedown', e => {
    if (container.classList.contains('tree-result-active') &&
        !container.classList.contains('tree-review-active')) return;
    if (e.target.closest('button, a, input, .tree-node-group, g')) return;
    isDown = true;
    startX = e.pageX - container.offsetLeft;
    startY = e.pageY - container.offsetTop;
    scrollLeft = container.scrollLeft;
    scrollTop  = container.scrollTop;
  });

  container.addEventListener('mouseleave', () => isDown = false);
  container.addEventListener('mouseup',    () => isDown = false);

  container.addEventListener('mousemove', e => {
    if (!isDown) return;
    e.preventDefault();
    const x = e.pageX - container.offsetLeft;
    const y = e.pageY - container.offsetTop;
    container.scrollLeft = scrollLeft - (x - startX);
    container.scrollTop  = scrollTop  - (y - startY);
  });

  // Two-finger pinch zooms continuously; one finger keeps scrolling natively.
  let pinch = null;
  const touchDistance = touches => Math.hypot(
    touches[0].clientX - touches[1].clientX, touches[0].clientY - touches[1].clientY);
  container.addEventListener('touchstart', event => {
    if (event.touches.length === 2) pinch = { distance: touchDistance(event.touches) || 1, zoom: window.treeZoom };
  }, { passive: true });
  container.addEventListener('touchmove', event => {
    if (!pinch || event.touches.length !== 2) return;
    window.treeFitZoom = null;
    setTreeZoom(Math.max(TREE_ZOOM_MIN, Math.min(TREE_ZOOM_MAX, pinch.zoom * (touchDistance(event.touches) / pinch.distance))));
  }, { passive: true });
  const endPinch = event => { if (event.touches.length < 2) pinch = null; };
  container.addEventListener('touchend', endPinch, { passive: true });
  container.addEventListener('touchcancel', endPinch, { passive: true });

  let wheelDelta = 0;
  let wheelResetTimer = null;
  container.addEventListener('wheel', e => {
    if (!(e.ctrlKey || e.metaKey) || !document.getElementById('tree-svg')) return;
    e.preventDefault();
    wheelDelta += e.deltaY;
    // Small trackpad pinches from separate gestures must not add up to a zoom step.
    clearTimeout(wheelResetTimer);
    wheelResetTimer = setTimeout(() => { wheelDelta = 0; }, 150);
    if (Math.abs(wheelDelta) < 60) return;
    stepTreeZoom(wheelDelta < 0 ? 1 : -1);
    wheelDelta = 0;
  }, { passive: false });

  // Touch devices use the container's native momentum scrolling.
}

function renderCurrentGameTree() {
  if (window.currentTreeSnapshot) {
    renderTreeSnapshot(window.currentTreeSnapshot);
  }
}

function renderTreeSnapshot(treeSnapshot) {
  if (!treeSnapshot || !Array.isArray(treeSnapshot.nodes) || !Array.isArray(treeSnapshot.leaves)) {
    const wrapper = document.getElementById('tree-scroll-wrapper');
    if (wrapper) wrapper.innerHTML = `<div class="empty-state">${t('tree.noData')}</div>`;
    return;
  }

  window.currentTreeSnapshot = treeSnapshot;

  const nodes = new Map();
  treeSnapshot.nodes.forEach(node => {
    if (!node || typeof node.name !== 'string') return;
    nodes.set(node.name, {
      depth: Number(node.depth) || 0,
      children: Array.isArray(node.children) ? [...node.children] : [],
      type: node.type === 'root' ? 'root' : 'internal',
      lineageIndex: Number.isFinite(Number(node.lineageIndex))
        ? Number(node.lineageIndex)
        : 0,
      isHinted: node.isHinted === true
    });
  });

  const leaves = treeSnapshot.leaves
    .filter(leaf => leaf && typeof leaf.name === 'string')
    .map(leaf => ({ ...leaf }));

  const animationState = window.treeAnimationState;
  const currentNodeKeys = new Set();
  const currentEdgeKeys = new Set();
  // A branch belongs to its child: when a guess inserts a clade between two old ones,
  // the old child's branch is re-attached (and glides), it is not a new branch to draw.
  const edgeChildKeys = new Map();

  nodes.forEach((data, clade) => {
    currentNodeKeys.add(`node:${clade}`);
    data.children.forEach(child => {
      const edgeKey = `edge:${clade}->${child}`;
      currentEdgeKeys.add(edgeKey);
      edgeChildKeys.set(edgeKey, `node:${child}`);
    });
  });
  leaves.forEach(leaf => {
    const edgeKey = `edge:${leaf.parentNode}->${leaf.name}`;
    currentNodeKeys.add(`leaf:${leaf.name}`);
    currentEdgeKeys.add(edgeKey);
    edgeChildKeys.set(edgeKey, `leaf:${leaf.name}`);
  });

  const animationMode = animationState.mode || 'default';
  const shouldAnimateArrivals = ['guess', 'hint', 'victory', 'reveal'].includes(animationMode);
  const isNewKey = key => !animationState.nodeKeys.has(key);
  const animation = {
    mode: animationMode,
    focusKey: animationState.focusKey || null,
    newNodeKeys: shouldAnimateArrivals
      ? new Set([...currentNodeKeys].filter(isNewKey))
      : new Set(),
    newEdgeKeys: shouldAnimateArrivals
      ? new Set([...currentEdgeKeys].filter(key => isNewKey(edgeChildKeys.get(key))))
      : new Set()
  };

  renderTreeModel(nodes, leaves, animation);

  animationState.nodeKeys = currentNodeKeys;
  animationState.edgeKeys = currentEdgeKeys;
  animationState.hasRendered = true;
  animationState.mode = 'default';
  animationState.focusKey = null;
}

function fitTreeSvgLabel(label, maxWidth) {
  const naturalWidth = typeof label.getComputedTextLength === 'function'
    ? label.getComputedTextLength()
    : NaN;
  if (!Number.isFinite(naturalWidth) || naturalWidth <= maxWidth) return;

  label.setAttribute('textLength', String(maxWidth));
  label.setAttribute('lengthAdjust', 'spacingAndGlyphs');
}

function appendTreeSheen(group, x, y, width, height) {
  const sheen = document.createElementNS('http://www.w3.org/2000/svg', 'rect');
  sheen.setAttribute('class', 'tree-sheen');
  sheen.setAttribute('x', x);
  sheen.setAttribute('y', y);
  sheen.setAttribute('width', width);
  sheen.setAttribute('height', height);
  sheen.setAttribute('rx', '8');
  sheen.setAttribute('fill', 'url(#tree-sheen-gradient)');
  group.appendChild(sheen);
}

// ── Continuous tree motion ───────────────────────────────────────────────
// The SVG is rebuilt on every change, so without help every box would jump to its new
// place. Before rebuilding, the on-screen centre and width of every box is recorded;
// afterwards each box starts where it was on screen and glides to its new place, and
// the branches follow their ends. Only what is genuinely new is drawn in.
const TREE_MOTION_MS = 520;

function captureTreeGeometry() {
  const geometry = new Map();
  const svg = document.getElementById('tree-svg');
  if (!svg) return geometry;
  svg.querySelectorAll('[data-tree-key] > .tree-node-rect, [data-tree-key] > .tree-leaf-rect').forEach(rect => {
    const box = rect.getBoundingClientRect();
    if (!box.width || !box.height) return;
    geometry.set(rect.parentNode.dataset.treeKey, {
      x: box.left + box.width / 2,
      y: box.top + box.height / 2,
      width: box.width
    });
  });
  return geometry;
}

function treeEdgePath(from, to, halfHeight) {
  const top = from.y + halfHeight * from.scale;
  const bottom = to.y - halfHeight * to.scale;
  const midY = (top + bottom) / 2;
  return `M ${from.x} ${top} C ${from.x} ${midY}, ${to.x} ${midY}, ${to.x} ${bottom}`;
}

function stopTreeMotion() {
  if (window.treeMotionFrame) cancelAnimationFrame(window.treeMotionFrame);
  window.treeMotionFrame = 0;
}

function startTreeMotion(svg, { centers, parents, previous, nodeWidth, halfHeight, arrivalMode }) {
  stopTreeMotion();
  const reduceMotion = window.matchMedia?.('(prefers-reduced-motion: reduce)').matches;
  const ctm = svg.getScreenCTM?.();
  if (reduceMotion || !ctm || !previous.size) return false;

  const inverse = ctm.inverse();
  const toSvg = (x, y) => new DOMPoint(x, y).matrixTransform(inverse);
  const finalWidth = nodeWidth * ctm.a;
  const starts = new Map();
  const startOf = key => {
    if (starts.has(key)) return starts.get(key);
    const end = centers.get(key);
    const old = previous.get(key);
    let start;
    if (old) {
      const point = toSvg(old.x, old.y);
      start = { x: point.x, y: point.y, scale: finalWidth ? old.width / finalWidth : 1, moved: true };
    } else {
      // Something new comes out of the place its parent is coming from.
      const parentKey = parents.get(key);
      const parent = parentKey && centers.has(parentKey) ? startOf(parentKey) : null;
      start = parent ? { x: parent.x, y: parent.y, scale: arrivalMode ? 1 : 0.6, moved: !arrivalMode }
        : { x: end.x, y: end.y, scale: 1, moved: false };
    }
    starts.set(key, start);
    return start;
  };
  centers.forEach((_end, key) => startOf(key));

  const travel = [...centers].some(([key, end]) => {
    const start = starts.get(key);
    return Math.abs(start.x - end.x) > 0.5 || Math.abs(start.y - end.y) > 0.5
      || Math.abs(start.scale - 1) > 0.01;
  });
  if (!travel) return false;

  const movers = [];
  svg.querySelectorAll('[data-tree-key], [data-tree-follow]').forEach(element => {
    const key = element.dataset.treeFollow || element.dataset.treeKey;
    const start = starts.get(key);
    // New boxes in a guess or hint have their own entrance; they are not slid in.
    if (start?.moved) movers.push({ element, key });
  });
  const edges = Array.from(svg.querySelectorAll('path[data-edge-to]'));
  const ease = p => (p < 0.5 ? 4 * p * p * p : 1 - Math.pow(-2 * p + 2, 3) / 2);
  const pointAt = (key, e) => {
    const start = starts.get(key);
    const end = centers.get(key);
    return {
      x: start.x + (end.x - start.x) * e,
      y: start.y + (end.y - start.y) * e,
      scale: start.scale + (1 - start.scale) * e
    };
  };
  const paint = e => {
    movers.forEach(({ element, key }) => {
      const end = centers.get(key);
      const point = pointAt(key, e);
      element.setAttribute('transform',
        `translate(${point.x} ${point.y}) scale(${point.scale}) translate(${-end.x} ${-end.y})`);
    });
    edges.forEach(path => {
      path.setAttribute('d', treeEdgePath(pointAt(path.dataset.edgeFrom, e), pointAt(path.dataset.edgeTo, e), halfHeight));
    });
  };

  const began = performance.now();
  const frame = now => {
    if (!svg.isConnected) return stopTreeMotion();
    const p = Math.min(1, (now - began) / TREE_MOTION_MS);
    if (p < 1) {
      paint(ease(p));
      window.treeMotionFrame = requestAnimationFrame(frame);
      return;
    }
    movers.forEach(({ element }) => element.removeAttribute('transform'));
    paint(1);
    movers.forEach(({ element }) => element.removeAttribute('transform'));
    window.treeMotionFrame = 0;
  };
  paint(0);
  window.treeMotionFrame = requestAnimationFrame(frame);
  return true;
}

function renderTreeModel(nodes, leaves, animation = {}) {
  const container = document.getElementById('tree-container');
  const wrapper = document.getElementById('tree-scroll-wrapper');
  if (!container || !wrapper || !nodes.has('Dinosauria')) return;

  // Where every box is on screen right now (mid-glide included), before the rebuild.
  const previousGeometry = captureTreeGeometry();
  stopTreeMotion();
  const savedScrollLeft = container.scrollLeft;
  const savedScrollTop = container.scrollTop;
  const animationMode = animation.mode || 'default';
  const focusKey = animation.focusKey || null;
  const newNodeKeys = animation.newNodeKeys || new Set();
  const newEdgeKeys = animation.newEdgeKeys || new Set();

  // On a phone the same tree is drawn about 20% narrower (labels stay between 11 and 15px),
  // so more of it fits in the panel. Desktop keeps the original geometry.
  const compactTree = Boolean(window.matchMedia?.('(max-width: 768px)').matches);
  const nodeWidth = compactTree ? 160 : 200;
  const nodeHeight = 45;

  // ─────────────────────────────────────────────────────────────────────
  // ── COLLAPSE FILTERING LOGIC
  // ─────────────────────────────────────────────────────────────────────
  const parentMap = new Map();
  nodes.forEach((data, clade) => {
    data.children.forEach(child => parentMap.set(child, clade));
  });
  const hiddenNodeCache = new Map();

  function isNodeHidden(nodeName) {
    if (hiddenNodeCache.has(nodeName)) return hiddenNodeCache.get(nodeName);
    let current = nodeName;
    while (current && current !== 'Dinosauria') {
      let parent = parentMap.get(current);
      if (parent && window.collapsedClades.has(parent)) {
        hiddenNodeCache.set(nodeName, true);
        return true;
      }
      current = parent;
    }
    hiddenNodeCache.set(nodeName, false);
    return false;
  }

  nodes.forEach((data, clade) => {
    if (clade !== 'Dinosauria' && isNodeHidden(clade)) {
      nodes.delete(clade);
    }
  });

  nodes.forEach((data, clade) => {
    if (window.collapsedClades.has(clade)) {
      data.children = [];
    } else {
      data.children = data.children.filter(child => !isNodeHidden(child));
    }
  });

  const visibleLeaves = leaves.filter(leaf => {
    return !isNodeHidden(leaf.parentNode) && !window.collapsedClades.has(leaf.parentNode);
  });
  const visibleLeavesByParent = new Map();
  visibleLeaves.forEach(leaf => {
    if (!visibleLeavesByParent.has(leaf.parentNode)) {
      visibleLeavesByParent.set(leaf.parentNode, []);
    }
    visibleLeavesByParent.get(leaf.parentNode).push(leaf);
  });

  const bestPathNodeKeys = new Set();
  const bestPathEdgeKeys = new Set();
  const victoryNodeKeys = new Set();
  const victoryEdgeKeys = new Set();
  const targetLeaf = leaves.find(leaf => leaf.isTarget);
  const visibleTargetLeaf = visibleLeaves.find(leaf => leaf.isTarget);

  if (targetLeaf) {
    bestPathNodeKeys.add(`leaf:${targetLeaf.name}`);
    bestPathEdgeKeys.add(`edge:${targetLeaf.parentNode}->${targetLeaf.name}`);

    let current = targetLeaf.parentNode;
    while (current) {
      bestPathNodeKeys.add(`node:${current}`);
      const parent = parentMap.get(current);
      if (parent) bestPathEdgeKeys.add(`edge:${parent}->${current}`);
      current = parent;
    }
  }

  const fallbackLatestLeaf = [...leaves].reverse().find(leaf => !leaf.isTarget);
  if (focusKey) {
    window.treeViewState.latestFocusKey = focusKey;
  } else if (!window.treeViewState.latestFocusKey && fallbackLatestLeaf) {
    window.treeViewState.latestFocusKey = `leaf:${fallbackLatestLeaf.name}`;
  }
  const latestKey = window.treeViewState.latestFocusKey;
  const latestLeaf = latestKey?.startsWith('leaf:')
    ? leaves.find(leaf => `leaf:${leaf.name}` === latestKey)
    : null;
  window.treeViewState.latestLabel = latestKey?.startsWith('display:')
    ? latestKey.slice('display:'.length)
    : (latestKey?.startsWith('node:')
      ? latestKey.slice('node:'.length)
      : (latestLeaf?.displayName || fallbackLatestLeaf?.displayName || ''));
  window.treeViewState.bestFocusKey = targetLeaf ? `leaf:${targetLeaf.name}` : 'node:Dinosauria';
  window.treeViewState.bestCladeName = targetLeaf?.parentNode || 'Dinosauria';
  ensureTreeToolbar(container);
  ensureTreeZoomDock(container);

  if (animationMode === 'victory' && visibleTargetLeaf && !visibleTargetLeaf.isGiveUp) {
    victoryNodeKeys.add(`leaf:${visibleTargetLeaf.name}`);
    victoryEdgeKeys.add(`edge:${visibleTargetLeaf.parentNode}->${visibleTargetLeaf.name}`);

    let current = visibleTargetLeaf.parentNode;
    while (current) {
      victoryNodeKeys.add(`node:${current}`);
      const parent = parentMap.get(current);
      if (parent) victoryEdgeKeys.add(`edge:${parent}->${current}`);
      current = parent;
    }
  }
  
  const nodePositions = new Map();
  const leafPositions = new Map();
  const startY = 60;
  
  const slotCountCache = new Map();
  function countSlots(clade) {
    if (slotCountCache.has(clade)) return slotCountCache.get(clade);
    const nd = nodes.get(clade);
    if (!nd) return 1;
    
    const dl = (visibleLeavesByParent.get(clade) || []).length;
    let cs = 0;
    nd.children.forEach(ch => { cs += countSlots(ch); });
    const total = Math.max(1, dl + cs);
    slotCountCache.set(clade, total);
    return total;
  }
  
  const totalSlots = countSlots('Dinosauria');
  const dynH = compactTree
    ? Math.max(nodeWidth + 20, 205 - Math.max(0, (totalSlots - 3) * 7))
    : Math.max(nodeWidth + 25, 250 - Math.max(0, (totalSlots - 3) * 8));
  const dynV = Math.max(80, Math.floor(120 * Math.max(0.7, 1 - (totalSlots - 15) * 0.02)));
  
  function positionNode(clade, left, right, depth) {
    const nd = nodes.get(clade);
    if (!nd) return;
    
    const y = startY + depth * dynV;
    const intChildren = nd.children.slice().sort((a, b) => 
      nodes.get(a).lineageIndex - nodes.get(b).lineageIndex
    );
    const dirLeaves = visibleLeavesByParent.get(clade) || [];
    
    const slots =[];
    intChildren.forEach(ch => slots.push({ 
      type: 'node', 
      name: ch, 
      slotCount: countSlots(ch) 
    }));
    dirLeaves.forEach(lf => slots.push({ 
      type: 'leaf', 
      name: lf.name, 
      slotCount: 1, 
      leaf: lf 
    }));
    
    const tot = slots.reduce((s, sl) => s + sl.slotCount, 0);
    const w = right - left;
    
    nodePositions.set(clade, { x: left + w / 2, y });
    
    let cur = left;
    slots.forEach(sl => {
      const sw = (sl.slotCount / tot) * w;
      if (sl.type === 'node') {
        positionNode(sl.name, cur, cur + sw, depth + 1);
      } else {
        leafPositions.set(sl.name, { 
          x: cur + sw / 2, 
          y: startY + (depth + 1) * dynV, 
          ...sl.leaf 
        });
      }
      cur += sw;
    });
  }
  
  positionNode('Dinosauria', 0, totalSlots * dynH, 0);
  const allX =[
    ...Array.from(leafPositions.values()).map(p => p.x), 
    ...Array.from(nodePositions.values()).map(p => p.x)
  ];
  const allY =[
    ...Array.from(leafPositions.values()).map(p => p.y), 
    ...Array.from(nodePositions.values()).map(p => p.y)
  ];
  
  if (!allX.length || !allY.length) {
    wrapper.innerHTML = `<div class="empty-state">${t('tree.noData')}</div>`;
    return;
  }
  
  const minX = Math.min(...allX);
  const maxX = Math.max(...allX);
  const maxY = Math.max(...allY);
  const pad = 115;
  const svgW = maxX - minX + pad * 2;
  const svgH = maxY + pad;
  
  let svg = wrapper.querySelector('#tree-svg');
  if (!svg) {
    wrapper.innerHTML = '<svg id="tree-svg"></svg>';
    svg = wrapper.querySelector('#tree-svg');
  }
  
  svg.setAttribute('viewBox', `${minX - pad} 0 ${svgW} ${svgH}`);
  svg.setAttribute('preserveAspectRatio', 'xMidYMin meet');
  // When the existing tree has to make room, the new branch waits for the glide.
  svg.style.setProperty('--tree-grow-delay', previousGeometry.size ? '0.36s' : '0s');

  const motionCenters = new Map();
  const motionParents = new Map();
  nodePositions.forEach((pos, clade) => {
    motionCenters.set(`node:${clade}`, { x: pos.x, y: pos.y });
    if (parentMap.has(clade)) motionParents.set(`node:${clade}`, `node:${parentMap.get(clade)}`);
  });
  leafPositions.forEach((leaf, name) => {
    motionCenters.set(`leaf:${name}`, { x: leaf.x, y: leaf.y });
    motionParents.set(`leaf:${name}`, `node:${leaf.parentNode}`);
  });
  const restingPoint = key => ({ ...motionCenters.get(key), scale: 1 });
  svg.innerHTML = '<defs><linearGradient id="tree-sheen-gradient" x1="0" y1="0" x2="0" y2="1">'
    + '<stop offset="0" class="tree-sheen-start"/><stop offset="0.6" class="tree-sheen-end"/>'
    + '</linearGradient></defs>';
  
  nodes.forEach((data, clade) => {
    const pos = nodePositions.get(clade);
    data.children.forEach(child => {
      const cp = nodePositions.get(child);
      if (!cp) return;
      
      const path = document.createElementNS('http://www.w3.org/2000/svg', 'path');
      const edgeKey = `edge:${clade}->${child}`;
      path.dataset.edgeFrom = `node:${clade}`;
      path.dataset.edgeTo = `node:${child}`;
      path.setAttribute('d', treeEdgePath(restingPoint(path.dataset.edgeFrom), restingPoint(path.dataset.edgeTo), nodeHeight / 2));
      path.setAttribute('pathLength', '1');
      path.setAttribute('class', [
        'tree-line',
        'tree-line-revealed',
        bestPathEdgeKeys.has(edgeKey) ? 'tree-line-best' : '',
        newEdgeKeys.has(edgeKey) ? 'new-line' : '',
        victoryEdgeKeys.has(edgeKey) ? 'tree-victory-path' : ''
      ].filter(Boolean).join(' '));
      path.setAttribute('stroke', 'var(--color-accent)'); 
      path.setAttribute('stroke-width', '3');
      path.setAttribute('fill', 'none');
      svg.appendChild(path);
    });
  });
  
nodes.forEach((data, clade) => {
    const pos = nodePositions.get(clade);
    const g = document.createElementNS('http://www.w3.org/2000/svg', 'g');
    const nodeKey = `node:${clade}`;
    const isNewNode = newNodeKeys.has(nodeKey);
    const isFocusedNode = focusKey === nodeKey;
    const isHintArrival = animationMode === 'hint' && data.isHinted === true && isFocusedNode;
    g.dataset.treeKey = nodeKey;
    g.dataset.treeDisplay = clade;
    g.setAttribute('class', [
      'tree-node-group',
      bestPathNodeKeys.has(nodeKey) ? 'tree-node-best' : '',
      isNewNode ? 'new-node' : '',
      isNewNode || isFocusedNode ? 'tree-new-focus' : '',
      isFocusedNode ? 'tree-primary-focus' : '',
      isHintArrival ? 'tree-hint-arrival' : '',
      victoryNodeKeys.has(nodeKey) ? 'tree-victory-node' : ''
    ].filter(Boolean).join(' '));
    g.style.cursor = 'pointer';
    makeTreeElementInteractive(
      g,
      t('tree.cladeInfo', { clade }),
      () => showCladeInfo(clade, { reveal: true })
    );
    
    const rect = document.createElementNS('http://www.w3.org/2000/svg', 'rect');
    rect.setAttribute('x', pos.x - nodeWidth / 2);
    rect.setAttribute('y', pos.y - nodeHeight / 2);
    rect.setAttribute('width', nodeWidth);
    rect.setAttribute('height', nodeHeight);
    rect.setAttribute('rx', '8');
    const isHinted = data.isHinted === true
      || (typeof hintHistory !== 'undefined'
        && Array.isArray(hintHistory)
        && hintHistory.some(h => h.cladeName === clade));
    
    rect.setAttribute('fill', isHinted ? 'var(--tree-hint-bg)' : 'var(--tree-ancestor-bg)');
    rect.setAttribute('stroke', isHinted ? 'var(--tree-hint-border)' : 'var(--tree-ancestor-border)');
    rect.setAttribute('stroke-width', '1.5');
    rect.setAttribute('class', isHinted ? 'tree-node-rect tree-node-rect-hint' : 'tree-node-rect');
    g.appendChild(rect);
    appendTreeSheen(g, pos.x - nodeWidth / 2, pos.y - nodeHeight / 2, nodeWidth, nodeHeight);

    const label = document.createElementNS('http://www.w3.org/2000/svg', 'text');
    label.setAttribute('x', clade === 'Dinosauria' ? pos.x : pos.x - 12);
    label.setAttribute('y', pos.y);
    label.setAttribute('class', 'tree-node-label tree-node-label-ancestor');
    label.setAttribute('text-anchor', 'middle');
    label.setAttribute('dominant-baseline', 'middle');
    label.setAttribute('font-weight', '600');
    label.textContent = clade;

    const maxTextWidth = compactTree
      ? (clade === 'Dinosauria' ? 145 : 125)
      : (clade === 'Dinosauria' ? 185 : 165);
    const fontSize = Math.max(11, Math.min(15, Math.floor(maxTextWidth / (clade.length * 0.52))));
    
    if (fontSize < 15) {
      label.setAttribute('style', `font-size: ${fontSize}px !important;`);
    } else {
      label.setAttribute('font-size', '15px');
    }
    g.appendChild(label);

    let collapseToggle = null;
    if (clade !== 'Dinosauria') {
      const toggleG = document.createElementNS('http://www.w3.org/2000/svg', 'g');
      const isCollapsed = window.collapsedClades.has(clade);
      toggleG.setAttribute('class', 'tree-collapse-toggle');
      toggleG.dataset.treeToggle = clade;
      toggleG.dataset.treeFollow = nodeKey;
      toggleG.setAttribute('aria-expanded', String(!isCollapsed));
      toggleG.style.cursor = 'pointer';
      makeTreeElementInteractive(
        toggleG,
        t(isCollapsed ? 'tree.expandDesc' : 'tree.collapseDesc', { clade }),
        e => {
        e.stopPropagation();
        toggleCladeCollapse(clade);
        }
      );
      
      const hitArea = document.createElementNS('http://www.w3.org/2000/svg', 'rect');
      hitArea.setAttribute('x', pos.x + nodeWidth / 2 - 25);
      hitArea.setAttribute('y', pos.y - nodeHeight / 2);
      hitArea.setAttribute('width', 25);
      hitArea.setAttribute('height', nodeHeight);
      hitArea.setAttribute('fill', 'transparent');
      hitArea.setAttribute('pointer-events', 'all');
      toggleG.appendChild(hitArea);

      const line = document.createElementNS('http://www.w3.org/2000/svg', 'line');
      line.setAttribute('x1', pos.x + nodeWidth / 2 - 25);
      line.setAttribute('y1', pos.y - nodeHeight / 2);
      line.setAttribute('x2', pos.x + nodeWidth / 2 - 25);
      line.setAttribute('y2', pos.y + nodeHeight / 2);
      line.setAttribute('stroke', isHinted ? 'var(--tree-hint-border)' : 'var(--tree-ancestor-border)');
      line.setAttribute('stroke-width', '1');
      toggleG.appendChild(line);

      const sym = document.createElementNS('http://www.w3.org/2000/svg', 'text');
      sym.setAttribute('x', pos.x + nodeWidth / 2 - 12);
      sym.setAttribute('y', pos.y);
      sym.setAttribute('text-anchor', 'middle');
      sym.setAttribute('dominant-baseline', 'middle');
      sym.setAttribute('font-size', '14px');
      sym.setAttribute('font-weight', 'bold');
      sym.setAttribute('fill', 'var(--tree-label-ancestor)');
      sym.textContent = isCollapsed ? '+' : '−';
      toggleG.appendChild(sym);
      collapseToggle = toggleG;
    }

    svg.appendChild(g);
    fitTreeSvgLabel(label, maxTextWidth);
    if (collapseToggle) svg.appendChild(collapseToggle);
  });
  
  leafPositions.forEach((leaf, name) => {
    const pp = nodePositions.get(leaf.parentNode);
    if (!pp) return;
    
    const path = document.createElementNS('http://www.w3.org/2000/svg', 'path');
    const edgeKey = `edge:${leaf.parentNode}->${name}`;
    const lineType = leaf.isTarget
      ? 'tree-line-revealed'
      : (leaf.isHint ? 'tree-line-hint' : 'tree-line-guess');
    path.dataset.edgeFrom = `node:${leaf.parentNode}`;
    path.dataset.edgeTo = `leaf:${name}`;
    path.setAttribute('d', treeEdgePath(restingPoint(path.dataset.edgeFrom), restingPoint(path.dataset.edgeTo), nodeHeight / 2));
    path.setAttribute('pathLength', '1');
    path.setAttribute('class', [
      'tree-line',
      lineType,
      bestPathEdgeKeys.has(edgeKey) ? 'tree-line-best' : '',
      newEdgeKeys.has(edgeKey) ? 'new-line' : '',
      victoryEdgeKeys.has(edgeKey) ? 'tree-victory-path' : ''
    ].filter(Boolean).join(' '));
    path.setAttribute('stroke-width', leaf.isTarget ? '3' : '2');
    path.setAttribute('fill', 'none');
    svg.appendChild(path);
  });
  
leafPositions.forEach((leaf, name) => {
    const g = document.createElementNS('http://www.w3.org/2000/svg', 'g');
    const nodeKey = `leaf:${name}`;
    const isNewNode = newNodeKeys.has(nodeKey);
    const isFocusedNode = focusKey === nodeKey || focusKey === `display:${leaf.displayName}`;
    g.dataset.treeKey = nodeKey;
    g.dataset.treeDisplay = leaf.displayName;
    g.setAttribute('class', [
      'tree-leaf-group',
      leaf.isTarget ? 'tree-leaf-target' : (leaf.isHint ? 'tree-leaf-hint' : 'tree-leaf-guess'),
      bestPathNodeKeys.has(nodeKey) ? 'tree-best-destination' : '',
      isNewNode ? 'new-node' : '',
      (animationMode === 'guess' || animationMode === 'victory') && isNewNode && !leaf.isHint && (!leaf.isTarget || animationMode === 'victory')
        ? 'tree-guess-arrival' : '',
      isNewNode || isFocusedNode ? 'tree-new-focus' : '',
      isFocusedNode ? 'tree-primary-focus' : '',
      animationMode === 'hint' && leaf.isHint && isFocusedNode ? 'tree-hint-arrival' : '',
      victoryNodeKeys.has(nodeKey) ? 'tree-victory-node' : '',
      animationMode === 'reveal' && leaf.isTarget ? 'tree-reveal-target' : ''
    ].filter(Boolean).join(' '));
    if (leaf.displayName !== '?') {
      g.style.cursor = 'pointer';
      makeTreeElementInteractive(
        g,
        t('tree.genusInfo', { name: leaf.displayName }),
        () => showCladeInfo(leaf.displayName, { reveal: true })
      );
    }
    
    const rect = document.createElementNS('http://www.w3.org/2000/svg', 'rect');
    rect.setAttribute('x', leaf.x - nodeWidth / 2);
    rect.setAttribute('y', leaf.y - nodeHeight / 2);
    rect.setAttribute('width', nodeWidth);
    rect.setAttribute('height', nodeHeight);
    rect.setAttribute('rx', '8');
    rect.setAttribute('class', 'tree-leaf-rect');

    if (leaf.isTarget && !leaf.isGiveUp) {
        rect.setAttribute('fill', 'var(--tree-target-bg)');
        rect.setAttribute('stroke', 'var(--tree-target-border)');
        rect.setAttribute('stroke-width', '2');
    } else if (leaf.isTarget && leaf.isGiveUp) {
        rect.setAttribute('fill', 'var(--tree-gaveup-bg)');
        rect.setAttribute('stroke', 'var(--tree-gaveup-border)');
        rect.setAttribute('stroke-width', '2');
    } else if (leaf.isHint) {
        rect.setAttribute('fill', 'var(--tree-leaf-hint-bg)');
        rect.setAttribute('stroke', 'var(--tree-leaf-hint-border)');
        rect.setAttribute('stroke-width', '1.5');
        rect.setAttribute('stroke-dasharray', '4,3');
    } else {
        rect.setAttribute('fill', 'var(--tree-leaf-bg)');
        rect.setAttribute('stroke', 'var(--tree-leaf-border)');
        rect.setAttribute('stroke-width', '1.5');
    }

    g.appendChild(rect);
    appendTreeSheen(g, leaf.x - nodeWidth / 2, leaf.y - nodeHeight / 2, nodeWidth, nodeHeight);
    
    const label = document.createElementNS('http://www.w3.org/2000/svg', 'text');
    label.setAttribute('x', leaf.x);
    label.setAttribute('y', leaf.y);
    label.setAttribute('class', leaf.isTarget 
      ? 'tree-node-label tree-node-label-revealed' 
      : (leaf.isHint ? 'tree-node-label tree-node-label-hint' : 'tree-node-label tree-node-label-guess')
    );
    label.setAttribute('text-anchor', 'middle');
    label.setAttribute('dominant-baseline', 'middle');
    label.setAttribute('font-weight', leaf.isTarget || (!leaf.isHint && !leaf.isTarget) ? '600' : '500');
    label.setAttribute('font-style', 'italic'); 
    label.textContent = leaf.displayName;

    const maxLeafWidth = compactTree ? 120 : 150;
    const defaultSize = leaf.isTarget ? 20 : 15;
    const leafFontSize = Math.max(11, Math.min(defaultSize, Math.floor(maxLeafWidth / (leaf.displayName.length * 0.52))));

    if (leafFontSize < defaultSize) {
      label.setAttribute('style', `font-size: ${leafFontSize}px !important;`);
    } else {
      label.setAttribute('font-size', defaultSize + 'px');
    }

    g.appendChild(label);
    svg.appendChild(g);
    fitTreeSvgLabel(label, maxLeafWidth);
  });
  
  requestAnimationFrame(() => {
    const svgB = svg.getBBox();
    const padding = 80;
    const naturalW = svgB.width + padding * 2;
    const naturalH = svgB.height + padding;

    wrapper.dataset.naturalWidth = naturalW;
    wrapper.dataset.naturalHeight = naturalH;
    layoutTreeSvg();

    container.scrollLeft = savedScrollLeft;
    container.scrollTop = savedScrollTop;

    const mobileRootCentered = centerTreeRootOnMobile(container);

    if (!mobileRootCentered && (animationMode === 'guess' || animationMode === 'hint')) {
      const focusTargets = svg.querySelectorAll('.tree-new-focus');
      const focusTarget = svg.querySelector('.tree-primary-focus')
        || focusTargets[focusTargets.length - 1];

      if (focusTarget) frameTreeFocus(focusTarget);
    }

    // Framing above measured the final layout; now the boxes start from where they were.
    startTreeMotion(svg, {
      centers: motionCenters,
      parents: motionParents,
      previous: previousGeometry,
      nodeWidth,
      halfHeight: nodeHeight / 2,
      arrivalMode: ['guess', 'hint', 'victory', 'reveal'].includes(animationMode)
    });
  });

  initTreePanning();
}
