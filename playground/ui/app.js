import { PRESETS, generateSyntheticBenchmark } from '../presets.js';

const $ = id => document.getElementById(id);

const els = {
  presetSelect: $('presetSelect'),
  benchSizeWrap: $('benchSizeWrap'),
  benchSizeSelect: $('benchSizeSelect'),
  rerunBtn: $('rerunBtn'),
  targetSelect: $('targetSelect'),
  optDeclaration: $('optDeclaration'),
  optUncheckedIndex: $('optUncheckedIndex'),
  optNoCheck: $('optNoCheck'),
  optNoEmitOnError: $('optNoEmitOnError'),
  statusBadge: $('statusBadge'),
  engineDot: $('engineDot'),
  timeParse: $('timeParse'),
  timeCheck: $('timeCheck'),
  timeEmit: $('timeEmit'),
  timeTotal: $('timeTotal'),
  barParse: $('barParse'),
  barCheck: $('barCheck'),
  barEmit: $('barEmit'),
  fileTabs: $('fileTabs'),
  addFileBtn: $('addFileBtn'),
  resetBtn: $('resetBtn'),
  editorGutter: $('editorGutter'),
  codeHighlight: $('codeHighlight'),
  codeInput: $('codeInput'),
  presetDesc: $('presetDesc'),
  cursorPos: $('cursorPos'),
  diagTabCount: $('diagTabCount'),
  compactJsWrap: $('compactJsWrap'),
  optCompactJs: $('optCompactJs'),
  compactHint: $('compactHint'),
  copyOutputBtn: $('copyOutputBtn'),
  shareBtn: $('shareBtn'),
  viewJs: $('viewJs'),
  viewDts: $('viewDts'),
  viewDiagnostics: $('viewDiagnostics'),
  jsOutput: $('jsOutput'),
  dtsOutput: $('dtsOutput'),
  diagListFull: $('diagListFull'),
  diagDrawer: $('diagDrawer'),
  diagDrawerTitle: $('diagDrawerTitle'),
  diagListInline: $('diagListInline'),
};

const state = {
  presetId: PRESETS[0].id,
  files: { ...PRESETS[0].files },
  activeFile: PRESETS[0].entry,
  outputTab: 'js',
  compactJs: true,
  options: {
    target: 'esnext',
    declaration: true,
    noUncheckedIndexedAccess: false,
    noCheck: false,
    noEmitOnError: false,
  },
  lastResult: null,
  workerReady: false,
  nextRequestId: 1,
  latestRequestId: 0,
  debounceTimer: null,
};

const worker = new Worker(new URL('./worker.js', import.meta.url));

worker.onmessage = event => {
  const msg = event.data;
  if (!msg) return;

  if (msg.type === 'ready') {
    state.workerReady = true;
    els.engineDot.classList.remove('error');
    els.engineDot.classList.add('ready');
    scheduleCompile(0);
    return;
  }

  if (msg.id !== state.latestRequestId) {
    return; // Discard stale response from an earlier edit.
  }

  if (msg.type === 'error') {
    setStatus('err', 'Engine error');
    els.engineDot.classList.remove('ready');
    els.engineDot.classList.add('error');
    els.jsOutput.textContent = msg.error || 'Unknown compiler error.';
    return;
  }

  if (msg.type === 'result') {
    state.lastResult = msg;
    renderResult(msg);
  }
};

worker.onerror = err => {
  els.engineDot.classList.remove('ready');
  els.engineDot.classList.add('error');
  setStatus('err', 'Worker failed');
  els.jsOutput.textContent = err.message || 'Failed to load compiler worker.';
};

function setStatus(kind, label) {
  els.statusBadge.className = `status-badge status-${kind}`;
  els.statusBadge.textContent = label;
}

function scheduleCompile(delayMs = 120) {
  if (state.debounceTimer) clearTimeout(state.debounceTimer);
  state.debounceTimer = setTimeout(runCompile, delayMs);
}

function runCompile() {
  if (!state.workerReady) return;
  const id = state.nextRequestId++;
  state.latestRequestId = id;
  setStatus('loading', 'Compiling...');

  worker.postMessage({
    id,
    type: 'compile',
    payload: {
      files: { ...state.files },
      entry: state.activeFile,
      options: { ...state.options },
    },
  });
}

function escapeHtml(str) {
  return str
    .replaceAll('&', '&amp;')
    .replaceAll('<', '&lt;')
    .replaceAll('>', '&gt;');
}

const TOKEN_RE = /(\/\/[^\n]*|\/\*[\s\S]*?\*\/|"(?:\\.|[^"\\])*"|'(?:\\.|[^'\\])*'|`(?:\\.|[^`\\])*`|\b(?:export|import|from|type|interface|declare|function|const|let|var|return|if|else|switch|case|default|for|of|in|while|do|break|continue|try|catch|finally|new|throw|class|extends|implements|abstract|public|private|protected|override|static|get|set|enum|namespace|module|readonly|keyof|typeof|infer|is|as|satisfies|true|false|null|undefined|this|super|async|await|yield)\b|\b(?:string|number|boolean|void|never|unknown|any|bigint|symbol|object|Record|Array|ReadonlyArray|Promise|Partial|Required|Readonly|Pick|Omit|Extract|Exclude|NonNullable|ReturnType|Parameters|Capitalize|Uncapitalize|Uppercase|Lowercase|Map|Set|WeakMap|WeakSet|Error|Math|Object|String|Number|Boolean|JSON|RegExp|Date|Console)\b|\b[A-Z][A-Za-z0-9_]*\b|\b0[xXoObB][0-9a-fA-F_]+n?\b|\b\d+(?:\.\d+)?n?\b)/g;

const KEYWORDS = new Set([
  'export', 'import', 'from', 'type', 'interface', 'declare', 'function',
  'const', 'let', 'var', 'return', 'if', 'else', 'switch', 'case', 'default',
  'for', 'of', 'in', 'while', 'do', 'break', 'continue', 'try', 'catch', 'finally',
  'new', 'throw', 'class', 'extends', 'implements', 'abstract', 'public',
  'private', 'protected', 'override', 'static', 'get', 'set', 'enum',
  'namespace', 'module', 'readonly', 'keyof', 'typeof', 'infer', 'is', 'as',
  'satisfies', 'true', 'false', 'null', 'undefined', 'this', 'super', 'async',
  'await', 'yield',
]);

const BUILTIN_TYPES = new Set([
  'string', 'number', 'boolean', 'void', 'never', 'unknown', 'any',
  'bigint', 'symbol', 'object', 'Record', 'Array', 'ReadonlyArray', 'Promise',
  'Partial', 'Required', 'Readonly', 'Pick', 'Omit', 'Extract', 'Exclude',
  'NonNullable', 'ReturnType', 'Parameters', 'Capitalize', 'Uncapitalize',
  'Uppercase', 'Lowercase', 'Map', 'Set', 'WeakMap', 'WeakSet', 'Error',
  'Math', 'Object', 'String', 'Number', 'Boolean', 'JSON', 'RegExp', 'Date', 'Console',
]);

function highlightCode(text) {
  if (!text) return '';
  let out = '';
  let last = 0;
  TOKEN_RE.lastIndex = 0;
  let m;
  while ((m = TOKEN_RE.exec(text)) !== null) {
    if (m.index > last) out += escapeHtml(text.slice(last, m.index));
    const tok = m[0];
    let cls = '';
    if (tok.startsWith('//') || tok.startsWith('/*')) cls = 'tok-com';
    else if (tok[0] === '"' || tok[0] === '\'' || tok[0] === '`') cls = 'tok-str';
    else if (KEYWORDS.has(tok)) cls = 'tok-kw';
    else if (BUILTIN_TYPES.has(tok)) cls = 'tok-ty';
    else if (tok[0] >= 'A' && tok[0] <= 'Z') cls = 'tok-id-ty';
    else cls = 'tok-num';
    out += `<span class="${cls}">${escapeHtml(tok)}</span>`;
    last = m.index + tok.length;
  }
  if (last < text.length) out += escapeHtml(text.slice(last));
  return out;
}

function renderEditorHighlight() {
  const value = els.codeInput.value;
  // Ensure trailing newline occupies a line in <pre> matching <textarea>.
  const suffix = value.endsWith('\n') ? ' ' : '\n';
  els.codeHighlight.innerHTML = highlightCode(value) + suffix;
  syncEditorScroll();
}

function syncEditorScroll() {
  els.editorGutter.scrollTop = els.codeInput.scrollTop;
  els.codeHighlight.scrollTop = els.codeInput.scrollTop;
  els.codeHighlight.scrollLeft = els.codeInput.scrollLeft;
}

function formatDisplayedJs(rawJs) {
  if (!rawJs || !state.compactJs) {
    return { text: rawJs || '', collapsed: 0 };
  }
  const beforeLines = rawJs.split('\n').length;
  const compacted = rawJs.replace(/\n(?:[ \t]*\n){2,}/g, '\n\n').replace(/^(?:[ \t]*\n)+/, '');
  const afterLines = compacted.split('\n').length;
  return { text: compacted, collapsed: Math.max(0, beforeLines - afterLines) };
}

function renderResult(result) {
  const { timingMs, diagnostics, outputs } = result;
  const errCount = diagnostics.length;

  if (errCount === 0) {
    setStatus('ok', 'OK · 0 errors');
  } else {
    setStatus('err', `${errCount} ${errCount === 1 ? 'error' : 'errors'}`);
  }

  els.timeParse.textContent = timingMs.parse.toFixed(2);
  els.timeCheck.textContent = timingMs.check.toFixed(2);
  els.timeEmit.textContent = timingMs.emit.toFixed(2);
  els.timeTotal.textContent = timingMs.total.toFixed(2);

  const denom = Math.max(timingMs.total, 0.001);
  els.barParse.style.width = `${Math.min(100, (timingMs.parse / denom) * 100)}%`;
  els.barCheck.style.width = `${Math.min(100, (timingMs.check / denom) * 100)}%`;
  els.barEmit.style.width = `${Math.min(100, (timingMs.emit / denom) * 100)}%`;

  els.diagTabCount.textContent = String(errCount);
  els.diagTabCount.classList.toggle('has-errors', errCount > 0);

  const activeOut = outputs[state.activeFile] ?? { js: result.js || '', dts: result.dts || '', canEmit: true };
  const displayedJs = formatDisplayedJs(activeOut.js);

  if (displayedJs.collapsed > 0) {
    els.compactHint.textContent = `(-${displayedJs.collapsed})`;
    els.compactHint.classList.remove('hidden');
  } else {
    els.compactHint.textContent = '';
    els.compactHint.classList.add('hidden');
  }

  if (displayedJs.text) {
    els.jsOutput.innerHTML = highlightCode(displayedJs.text);
  } else if (state.activeFile.endsWith('.d.ts')) {
    els.jsOutput.innerHTML = '<span class="empty-note">// Declaration files (.d.ts) do not emit JavaScript.</span>';
  } else if (state.options.noEmitOnError && errCount > 0) {
    els.jsOutput.innerHTML = '<span class="empty-note">// JavaScript emit skipped because --noEmitOnError is enabled and diagnostics were reported.</span>';
  } else if (!activeOut.canEmit) {
    els.jsOutput.innerHTML = '<span class="empty-note">// JavaScript emit skipped due to syntax or blocking errors.</span>';
  } else {
    els.jsOutput.innerHTML = '<span class="empty-note">// Empty output.</span>';
  }

  if (!state.options.declaration) {
    els.dtsOutput.innerHTML = '<span class="empty-note">// Enable the .d.ts option in the toolbar to generate declaration files.</span>';
  } else if (activeOut.dts) {
    els.dtsOutput.innerHTML = highlightCode(activeOut.dts);
  } else if (state.options.noEmitOnError && errCount > 0) {
    els.dtsOutput.innerHTML = '<span class="empty-note">// Declaration emit skipped because --noEmitOnError is enabled.</span>';
  } else {
    els.dtsOutput.innerHTML = '<span class="empty-note">// No declaration output for this file.</span>';
  }

  renderDiagnostics(diagnostics);
  renderFileTabs();
  renderGutter();
}

function buildDiagElement(diag) {
  const li = document.createElement('li');
  li.className = 'diag-item';
  li.innerHTML = `
    <div class="diag-meta">
      <span class="diag-loc">${escapeHtml(diag.file || state.activeFile)}(${diag.line},${diag.column})</span>
      ${diag.code ? `<span class="diag-code">TS${diag.code}</span>` : ''}
    </div>
    <div class="diag-msg">${escapeHtml(diag.message)}</div>
  `;
  li.addEventListener('click', () => jumpToLocation(diag.file || state.activeFile, diag.line, diag.column));
  return li;
}

function renderDiagnostics(diagnostics) {
  els.diagListFull.innerHTML = '';
  els.diagListInline.innerHTML = '';

  if (diagnostics.length === 0) {
    const empty = document.createElement('li');
    empty.className = 'diag-empty';
    empty.textContent = 'No type or syntax errors.';
    els.diagListFull.appendChild(empty);
    els.diagDrawer.classList.add('hidden');
    return;
  }

  for (const diag of diagnostics) {
    els.diagListFull.appendChild(buildDiagElement(diag));
    els.diagListInline.appendChild(buildDiagElement(diag));
  }

  els.diagDrawerTitle.textContent = `${diagnostics.length} ${diagnostics.length === 1 ? 'Diagnostic' : 'Diagnostics'}`;
  const showInline = state.outputTab !== 'diagnostics';
  els.diagDrawer.classList.toggle('hidden', !showInline);
}

function jumpToLocation(file, line, column) {
  if (file && Object.prototype.hasOwnProperty.call(state.files, file) && file !== state.activeFile) {
    selectFile(file);
  }
  const text = els.codeInput.value;
  const lines = text.split('\n');
  const clampedLine = Math.max(1, Math.min(lines.length, line));
  let offset = 0;
  for (let i = 0; i < clampedLine - 1; i++) {
    offset += lines[i].length + 1;
  }
  const colOffset = Math.max(0, Math.min(lines[clampedLine - 1].length, column - 1));
  const pos = offset + colOffset;

  els.codeInput.focus();
  els.codeInput.setSelectionRange(pos, pos);

  const lineHeight = 20;
  const targetScroll = Math.max(0, (clampedLine - 4) * lineHeight);
  els.codeInput.scrollTop = targetScroll;
  syncEditorScroll();
  updateCursorPos();
}

function renderGutter() {
  const text = els.codeInput.value;
  const lineCount = text.split('\n').length;
  const errorLines = new Set();

  if (state.lastResult && Array.isArray(state.lastResult.diagnostics)) {
    for (const d of state.lastResult.diagnostics) {
      if ((d.file || state.activeFile) === state.activeFile) {
        errorLines.add(d.line);
      }
    }
  }

  let html = '';
  for (let i = 1; i <= lineCount; i++) {
    html += `<div class="gutter-line${errorLines.has(i) ? ' has-error' : ''}">${i}</div>`;
  }
  els.editorGutter.innerHTML = html;
  syncEditorScroll();
}

function renderFileTabs() {
  const names = Object.keys(state.files);
  const errorCounts = new Map();
  if (state.lastResult && Array.isArray(state.lastResult.diagnostics)) {
    for (const d of state.lastResult.diagnostics) {
      const f = d.file || state.activeFile;
      errorCounts.set(f, (errorCounts.get(f) ?? 0) + 1);
    }
  }

  els.fileTabs.innerHTML = '';
  for (const name of names) {
    const btn = document.createElement('button');
    btn.type = 'button';
    btn.className = `file-tab${name === state.activeFile ? ' active' : ''}`;
    btn.setAttribute('role', 'tab');
    btn.setAttribute('aria-selected', String(name === state.activeFile));

    const label = document.createElement('span');
    label.textContent = name;
    btn.appendChild(label);

    const count = errorCounts.get(name) ?? 0;
    if (count > 0) {
      const dot = document.createElement('span');
      dot.className = 'tab-err-dot';
      dot.textContent = String(count);
      btn.appendChild(dot);
    }

    if (names.length > 1) {
      const close = document.createElement('span');
      close.className = 'tab-close';
      close.textContent = '×';
      close.title = `Remove ${name}`;
      close.addEventListener('click', ev => {
        ev.stopPropagation();
        removeFile(name);
      });
      btn.appendChild(close);
    }

    btn.addEventListener('click', () => selectFile(name));
    els.fileTabs.appendChild(btn);
  }
}

function selectFile(name) {
  if (!Object.prototype.hasOwnProperty.call(state.files, name)) return;
  state.activeFile = name;
  els.codeInput.value = state.files[name];
  els.codeInput.scrollTop = 0;
  els.codeInput.scrollLeft = 0;
  renderFileTabs();
  renderEditorHighlight();
  renderGutter();
  updateCursorPos();
  if (state.lastResult) {
    renderResult(state.lastResult);
  }
}

function removeFile(name) {
  const names = Object.keys(state.files);
  if (names.length <= 1) return;
  delete state.files[name];
  if (state.activeFile === name) {
    state.activeFile = Object.keys(state.files)[0];
    els.codeInput.value = state.files[state.activeFile];
    renderEditorHighlight();
  }
  renderFileTabs();
  renderGutter();
  scheduleCompile(0);
}

function addVirtualFile() {
  const base = window.prompt('New virtual file name (for example: utils.ts or env.d.ts):', 'utils.ts');
  if (!base) return;
  let clean = base.trim().replace(/^\/+/, '');
  if (!clean) return;
  if (!/\.(?:[cm]?ts)$/i.test(clean)) clean += '.ts';
  if (!Object.prototype.hasOwnProperty.call(state.files, clean)) {
    state.files[clean] = `export const helper = (x: number): number => x * 2;\n`;
  }
  selectFile(clean);
  scheduleCompile(0);
}

function updateCursorPos() {
  const pos = els.codeInput.selectionStart ?? 0;
  const before = els.codeInput.value.slice(0, pos);
  const lines = before.split('\n');
  const line = lines.length;
  const col = lines[lines.length - 1].length + 1;
  els.cursorPos.textContent = `Ln ${line}, Col ${col}`;
}

function syncOptionsUi() {
  els.targetSelect.value = state.options.target;
  els.optDeclaration.checked = Boolean(state.options.declaration);
  els.optUncheckedIndex.checked = Boolean(state.options.noUncheckedIndexedAccess);
  els.optNoCheck.checked = Boolean(state.options.noCheck);
  els.optNoEmitOnError.checked = Boolean(state.options.noEmitOnError);
}

function loadPreset(presetId) {
  const preset = PRESETS.find(p => p.id === presetId) ?? PRESETS[0];
  state.presetId = preset.id;
  els.presetSelect.value = preset.id;
  els.presetDesc.textContent = preset.description;
  els.benchSizeWrap.classList.toggle('hidden', !preset.isBenchmark);

  if (preset.isBenchmark) {
    const size = Number(els.benchSizeSelect.value || preset.defaultBenchSize || 120);
    state.files = { [preset.entry]: generateSyntheticBenchmark(size) };
  } else {
    state.files = { ...preset.files };
  }
  state.activeFile = preset.entry;
  state.options = {
    target: 'esnext',
    declaration: Boolean(preset.options?.declaration),
    noUncheckedIndexedAccess: Boolean(preset.options?.noUncheckedIndexedAccess),
    noCheck: Boolean(preset.options?.noCheck),
    noEmitOnError: Boolean(preset.options?.noEmitOnError),
  };

  syncOptionsUi();
  els.codeInput.value = state.files[state.activeFile];
  els.codeInput.scrollTop = 0;
  els.codeInput.scrollLeft = 0;
  renderFileTabs();
  renderEditorHighlight();
  renderGutter();
  updateCursorPos();
  scheduleCompile(0);
}

function setOutputTab(tab) {
  state.outputTab = tab;
  document.querySelectorAll('.out-tab').forEach(btn => {
    const active = btn.dataset.tab === tab;
    btn.classList.toggle('active', active);
    btn.setAttribute('aria-selected', String(active));
  });
  els.viewJs.classList.toggle('hidden', tab !== 'js');
  els.viewDts.classList.toggle('hidden', tab !== 'dts');
  els.viewDiagnostics.classList.toggle('hidden', tab !== 'diagnostics');
  els.compactJsWrap.classList.toggle('hidden', tab !== 'js');

  if (state.lastResult) {
    const showInline = tab !== 'diagnostics' && state.lastResult.diagnostics.length > 0;
    els.diagDrawer.classList.toggle('hidden', !showInline);
  }
}

function encodeShareState() {
  const payload = JSON.stringify({
    entry: state.activeFile,
    files: state.files,
    options: state.options,
  });
  const bytes = new TextEncoder().encode(payload);
  let binary = '';
  for (let i = 0; i < bytes.length; i++) binary += String.fromCharCode(bytes[i]);
  return btoa(binary).replaceAll('+', '-').replaceAll('/', '_').replace(/=+$/, '');
}

function tryLoadFromHash() {
  const hash = window.location.hash || '';
  if (!hash.startsWith('#code=')) return false;
  try {
    const encoded = hash.slice(6).replaceAll('-', '+').replaceAll('_', '/');
    const binary = atob(encoded);
    const bytes = new Uint8Array(binary.length);
    for (let i = 0; i < binary.length; i++) bytes[i] = binary.charCodeAt(i);
    const decoded = JSON.parse(new TextDecoder().decode(bytes));
    if (!decoded || typeof decoded.files !== 'object' || Object.keys(decoded.files).length === 0) {
      return false;
    }
    state.files = decoded.files;
    state.activeFile = decoded.entry && decoded.files[decoded.entry] ? decoded.entry : Object.keys(decoded.files)[0];
    state.options = { ...state.options, ...(decoded.options || {}) };
    syncOptionsUi();
    els.presetDesc.textContent = 'Loaded from shared link.';
    els.codeInput.value = state.files[state.activeFile];
    renderFileTabs();
    renderEditorHighlight();
    renderGutter();
    updateCursorPos();
    return true;
  } catch {
    return false;
  }
}

// Populate presets dropdown
for (const preset of PRESETS) {
  const opt = document.createElement('option');
  opt.value = preset.id;
  opt.textContent = preset.label;
  els.presetSelect.appendChild(opt);
}

// Event listeners
els.presetSelect.addEventListener('change', () => {
  history.replaceState(null, '', window.location.pathname + window.location.search);
  loadPreset(els.presetSelect.value);
});

els.benchSizeSelect.addEventListener('change', () => {
  const size = Number(els.benchSizeSelect.value || 120);
  state.files[state.activeFile] = generateSyntheticBenchmark(size);
  els.codeInput.value = state.files[state.activeFile];
  renderEditorHighlight();
  renderGutter();
  scheduleCompile(0);
});

els.rerunBtn.addEventListener('click', () => runCompile());
els.addFileBtn.addEventListener('click', addVirtualFile);
els.resetBtn.addEventListener('click', () => loadPreset(state.presetId));

els.targetSelect.addEventListener('change', () => {
  state.options.target = els.targetSelect.value;
  scheduleCompile(0);
});

els.optDeclaration.addEventListener('change', () => {
  state.options.declaration = els.optDeclaration.checked;
  scheduleCompile(0);
});

els.optUncheckedIndex.addEventListener('change', () => {
  state.options.noUncheckedIndexedAccess = els.optUncheckedIndex.checked;
  scheduleCompile(0);
});

els.optNoCheck.addEventListener('change', () => {
  state.options.noCheck = els.optNoCheck.checked;
  scheduleCompile(0);
});

els.optNoEmitOnError.addEventListener('change', () => {
  state.options.noEmitOnError = els.optNoEmitOnError.checked;
  scheduleCompile(0);
});

els.optCompactJs.addEventListener('change', () => {
  state.compactJs = els.optCompactJs.checked;
  if (state.lastResult) renderResult(state.lastResult);
});

els.codeInput.addEventListener('input', () => {
  state.files[state.activeFile] = els.codeInput.value;
  renderEditorHighlight();
  renderGutter();
  updateCursorPos();
  scheduleCompile(120);
});

els.codeInput.addEventListener('scroll', syncEditorScroll);

els.codeInput.addEventListener('click', updateCursorPos);
els.codeInput.addEventListener('keyup', updateCursorPos);

els.codeInput.addEventListener('keydown', ev => {
  if ((ev.metaKey || ev.ctrlKey) && ev.key === 'Enter') {
    ev.preventDefault();
    runCompile();
    return;
  }
  if (ev.key === 'Tab') {
    ev.preventDefault();
    const start = els.codeInput.selectionStart;
    const end = els.codeInput.selectionEnd;
    const value = els.codeInput.value;
    els.codeInput.value = value.slice(0, start) + '  ' + value.slice(end);
    els.codeInput.selectionStart = els.codeInput.selectionEnd = start + 2;
    state.files[state.activeFile] = els.codeInput.value;
    renderEditorHighlight();
    renderGutter();
    updateCursorPos();
    scheduleCompile(120);
  }
});

document.querySelectorAll('.out-tab').forEach(btn => {
  btn.addEventListener('click', () => setOutputTab(btn.dataset.tab));
});

els.copyOutputBtn.addEventListener('click', async () => {
  if (!state.lastResult) return;
  const activeOut = state.lastResult.outputs[state.activeFile] ?? state.lastResult;
  let text = '';
  if (state.outputTab === 'js') text = formatDisplayedJs(activeOut.js || '').text;
  else if (state.outputTab === 'dts') text = activeOut.dts || '';
  else text = state.lastResult.diagnostics.map(d => d.raw).join('\n');
  try {
    await navigator.clipboard.writeText(text);
    const prev = els.copyOutputBtn.textContent;
    els.copyOutputBtn.textContent = 'Copied';
    setTimeout(() => { els.copyOutputBtn.textContent = prev; }, 1200);
  } catch {
    // Clipboard access can be denied outside secure contexts.
  }
});

els.shareBtn.addEventListener('click', async () => {
  const hash = '#code=' + encodeShareState();
  history.replaceState(null, '', hash);
  try {
    await navigator.clipboard.writeText(window.location.href);
    const prev = els.shareBtn.textContent;
    els.shareBtn.textContent = 'Link copied';
    setTimeout(() => { els.shareBtn.textContent = prev; }, 1400);
  } catch {
    // URL hash is still updated for manual copy.
  }
});

// Boot
if (!tryLoadFromHash()) {
  loadPreset(PRESETS[0].id);
}
