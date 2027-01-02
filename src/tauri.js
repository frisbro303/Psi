import { dropImage } from "./Typst/editor.js";

const LIVE_INK = "#6b2145";
const inkFor = (darkMode) =>
  document.documentElement.getAttribute("data-theme") === "live" ? LIVE_INK : darkMode ? "#e8e9ec" : "#1c1e21";

function isDarkMode() {
  const theme = document.documentElement.getAttribute("data-theme");
  if (theme === "light" || theme === "live") return false;
  if (theme === "dark") return true;
  return window.matchMedia("(prefers-color-scheme: dark)").matches;
}

const FALLBACK_CARD_WIDTH_PX = 340.157480315 / 0.75;
const PX_PER_PT = 0.75;

function cardWidthPt() {
  const area = document.querySelector(".review-card-area");
  const widthPx = area ? area.clientWidth : FALLBACK_CARD_WIDTH_PX;
  return widthPx * PX_PER_PT;
}

function cardTextSizePt() {
  return window.matchMedia("(pointer: coarse)").matches ? 17 : 14;
}

document.addEventListener("keydown", (event) => {
  const isTextInput = event.target.tagName === "INPUT" || event.target.tagName === "TEXTAREA";
  if (!isTextInput && !event.metaKey && !event.ctrlKey && (event.key === "i" || event.key === "o")) {
    event.preventDefault();
  }
});

const lastSelection = new Map();

document.addEventListener(
  "blur",
  (event) => {
    const el = event.target;
    if (el instanceof HTMLTextAreaElement && el.classList.contains("note-editor-field")) {
      lastSelection.set(el.id, { start: el.selectionStart, end: el.selectionEnd });
    }
  },
  true
);

function makeFieldVisible(el) {
  const box = el.closest(".review-box");
  if (box) box.classList.add("review-box--editing");
}

function restoreOrEndSelection(el, saved) {
  if (saved && saved.end <= el.value.length) {
    el.setSelectionRange(saved.start, saved.end);
  } else {
    el.setSelectionRange(el.value.length, el.value.length);
  }
}

export function setupTauri(app) {
  let storage = Promise.resolve();
  const stored = (command, args) => {
    const run = storage.then(() => storedNow(command, args));
    storage = run.catch(() => {});
    return run;
  };
  const storedNow = async (command, args) => {
    for (let attempt = 0; ; attempt++) {
      try {
        return await window.__TAURI__.core.invoke(command, args);
      } catch (error) {
        if (attempt >= 2) {
          app.ports.storageFailedPort.send(String(error));
          throw error;
        }
        await new Promise((resolve) => setTimeout(resolve, 500 * (attempt + 1)));
      }
    }
  };

  app.ports.compileTypstPort.subscribe(async ({ requestId, source: rawTypst, preamble, images }) => {
    const [status, output] = await window.__TAURI__.core.invoke("render_typst", {
      rawTypst,
      ink: inkFor(isDarkMode()),
      preamble,
      images,
      widthPt: cardWidthPt(),
      textSizePt: cardTextSizePt(),
    });
    app.ports.rawTypstCompiledPort.send([requestId, status, output]);
  });

  app.ports.highlightTypstPort.subscribe(async ([requestId, source]) => {
    const tree = await window.__TAURI__.core.invoke("highlight_typst", { source });
    app.ports.typstHighlightedPort.send([requestId, tree]);
  });

  app.ports.focusField.subscribe((id) => {
    const el = document.getElementById(id);
    if (!el) return;
    makeFieldVisible(el);
    el.focus();
    restoreOrEndSelection(el, lastSelection.get(id));
  });

  app.ports.blurField.subscribe((id) => {
    const el = document.getElementById(id);
    if (el) el.blur();
  });

  app.ports.setSelectionPort.subscribe(({ id, start, end }) => {
    const el = document.getElementById(id);
    if (el && typeof el.setSelectionRange === "function") el.setSelectionRange(start, end);
  });

  app.ports.applyEditPort.subscribe(({ id, rangeStart, rangeEnd, replacement, cursorStart, cursorEnd }) => {
    const el = document.getElementById(id);
    if (!el) return;
    el.setSelectionRange(rangeStart, rangeEnd);
    document.execCommand("insertText", false, replacement);
    el.setSelectionRange(cursorStart, cursorEnd);
  });

  window.addEventListener("blur", () => {
    app.ports.windowFocusChanged.send(false);
  });
  window.addEventListener("focus", () => {
    app.ports.windowFocusChanged.send(true);
  });

  app.ports.setPort.subscribe(async ({ key, value }) => {
    await stored("store_set", { key, value });
  });

  app.ports.deletePort.subscribe(async (key) => {
    await stored("store_delete", { key });
  });

  app.ports.getPort.subscribe(async (key) => {
    const value = await stored("store_get", { key });
    app.ports.loadedPort.send({ key, value: value ?? null });
  });

  app.ports.insertOpsPort.subscribe(async ({ ops, synced }) => {
    await stored("db_insert_ops", { ops, synced });
  });

  app.ports.markSyncedPort.subscribe(async (ids) => {
    await stored("db_mark_synced", { ids });
  });

  app.ports.requestOpsPort.subscribe(async () => {
    const ops = await stored("db_get_ops");
    app.ports.opsLoadedPort.send(ops);
  });

  app.ports.requestPendingOpsPort.subscribe(async (limit) => {
    const ops = await stored("db_get_pending_ops", { limit });
    app.ports.pendingOpsLoadedPort.send(ops);
  });

  app.ports.requestSyncCursorPort.subscribe(async (server) => {
    const seq = await stored("db_sync_cursor", { server });
    app.ports.syncCursorLoadedPort.send(seq);
  });

  app.ports.setSyncCursorPort.subscribe(async (seq) => {
    await stored("db_set_sync_cursor", { seq });
  });

  const deliverLink = async () => {
    const url = await window.__TAURI__.core.invoke("take_deep_link");
    if (url) app.ports.deepLinkPort.send(url);
  };
  window.__TAURI__.event.listen("deep-link", deliverLink);
  deliverLink();

  app.ports.setZoomPort.subscribe(async (scale) => {
    await window.__TAURI__.core.invoke("set_zoom", { scale });
    app.ports.zoomAppliedPort.send(null);
  });

  app.ports.setThemePort.subscribe((theme) => {
    if (document.documentElement.getAttribute("data-theme") === theme) return;
    document.documentElement.setAttribute("data-theme", theme);
    app.ports.themeAppliedPort.send(null);
  });

  window.matchMedia("(prefers-color-scheme: dark)").addEventListener("change", () => {
    const theme = document.documentElement.getAttribute("data-theme");
    if (theme !== "light" && theme !== "dark" && theme !== "live") app.ports.themeAppliedPort.send(null);
  });

  const invoke = window.__TAURI__.core.invoke;
  const sendStatus = (status) => app.ports.aiModelPort.send(status);
  window.__TAURI__.event.listen("ai-model", ({ payload }) => sendStatus(payload));
  invoke("ai_status").then(sendStatus);
  window.__TAURI__.event.listen("ai-pdf", ({ payload }) => app.ports.aiPageDraftedPort.send(payload));

  window.__TAURI__.event.listen("ai-card", ({ payload }) => app.ports.aiDraftedPort.send({ card: payload }));
  const drafted = (promise) =>
    promise
      .then(() => app.ports.aiDraftedPort.send({ done: true }))
      .catch((error) => app.ports.aiDraftedPort.send({ error: String(error) }));

  app.ports.aiDraftPort.subscribe(({ text, preamble }) => drafted(invoke("ai_draft", { text, preamble })));
  app.ports.aiSplitPort.subscribe(({ front, back, preamble }) => drafted(invoke("ai_split", { front, back, preamble })));
  app.ports.aiPdfPort.subscribe(({ path, preamble }) => invoke("ai_pdf", { path, preamble }));
  app.ports.aiSelectPort.subscribe((model) => invoke("ai_select", { model }));
  app.ports.aiCancelPort.subscribe(() => invoke("ai_cancel"));
  app.ports.aiDownloadPort.subscribe(() => invoke("ai_download"));

  const IMAGE = /\.(png|jpe?g|gif|webp|bmp|tiff?|heic)$/i;
  window.__TAURI__.event.listen("tauri://drag-drop", async ({ payload }) => {
    const { paths = [], position } = payload;
    for (const path of paths) {
      if (/\.pdf$/i.test(path)) {
        app.ports.pdfDroppedPort.send(path);
      } else if (IMAGE.test(path) && position) {
        const scale = window.devicePixelRatio || 1;
        const target = document.elementFromPoint(position.x / scale, position.y / scale);
        const base64 = await invoke("read_dropped_image", { path });
        const bytes = Uint8Array.from(atob(base64), (c) => c.charCodeAt(0));
        await dropImage(target, new Blob([bytes]));
      }
    }
  });

  app.ports.exportDataPort.subscribe(async (json) => {
    const blob = new Blob([json], { type: "application/json" });

    const isTouch = window.matchMedia("(pointer: coarse)").matches;
    const file = new File([blob], "psi-backup.json", { type: "application/json" });

    if (isTouch && navigator.canShare && navigator.canShare({ files: [file] })) {
      try {
        await navigator.share({ files: [file] });
      } catch (err) {}
      return;
    }

    const url = URL.createObjectURL(blob);
    const a = document.createElement("a");
    a.href = url;
    a.download = "psi-backup.json";
    a.click();
    URL.revokeObjectURL(url);
  });

  app.ports.requestImportPort.subscribe(() => {
    const input = document.createElement("input");
    input.type = "file";
    input.accept = "application/json";
    input.onchange = () => {
      const file = input.files[0];
      if (!file) return;
      const reader = new FileReader();
      reader.onload = () => {
        app.ports.importLoadedPort.send(reader.result);
      };
      reader.readAsText(file);
    };
    input.click();
  });
}
