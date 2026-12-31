const PDFJS_VERSION = '4.10.38';
const PDFJS_CDN = `https://cdn.jsdelivr.net/npm/pdfjs-dist@${PDFJS_VERSION}`;

let pdfjsPromise = null;

function loadPdfJs() {
  if (!pdfjsPromise) {
    pdfjsPromise = import(`${PDFJS_CDN}/build/pdf.min.mjs`).then((lib) => {
      lib.GlobalWorkerOptions.workerSrc = `${PDFJS_CDN}/build/pdf.worker.min.mjs`;
      return lib;
    });
  }
  return pdfjsPromise;
}

function parseInitialPage(url) {
  const m = url.match(/#(?:.*&)?page=(\d+)/i);
  return m ? Math.max(1, parseInt(m[1], 10)) : 1;
}

async function initViewer(root) {
  if (root.dataset.initialized === 'true') return;
  root.dataset.initialized = 'true';

  const rawUrl = root.dataset.pdfUrl;
  const pdfUrl = rawUrl.split('#')[0];
  const stage = root.querySelector('.pdf-slide-stage');
  const canvas = root.querySelector('.pdf-slide-canvas');
  const ctx = canvas.getContext('2d');
  const statusEl = root.querySelector('.pdf-slide-status');
  const prevBtn = root.querySelector('.pdf-slide-prev');
  const nextBtn = root.querySelector('.pdf-slide-next');
  const overlayPrev = root.querySelector('.pdf-slide-hit-prev');
  const overlayNext = root.querySelector('.pdf-slide-hit-next');
  const pageText = root.querySelector('.pdf-slide-page');
  const rangeInput = root.querySelector('.pdf-slide-range');
  const fsBtn = root.querySelector('.pdf-slide-fullscreen');

  let pdfDoc = null;
  let currentPage = parseInitialPage(rawUrl);
  let renderTask = null;
  let pendingPage = null;

  function updateControls() {
    if (!pdfDoc) return;
    const total = pdfDoc.numPages;
    pageText.textContent = `${currentPage} / ${total}`;
    rangeInput.max = String(total);
    rangeInput.value = String(currentPage);
    prevBtn.disabled = currentPage <= 1;
    nextBtn.disabled = currentPage >= total;
    overlayPrev.disabled = currentPage <= 1;
    overlayNext.disabled = currentPage >= total;
  }

  async function renderPage(num) {
    if (!pdfDoc) return;
    if (renderTask) {
      pendingPage = num;
      try {
        renderTask.cancel();
      } catch (_) {
        // ignore
      }
      return;
    }

    currentPage = Math.min(Math.max(1, num), pdfDoc.numPages);
    updateControls();

    try {
      const page = await pdfDoc.getPage(currentPage);
      const baseViewport = page.getViewport({ scale: 1 });

      // Match stage aspect ratio to the slide
      const ratio = baseViewport.width / baseViewport.height;
      stage.style.aspectRatio = `${baseViewport.width} / ${baseViewport.height}`;

      const stageWidth = stage.clientWidth || 720;
      const stageHeight = stage.clientHeight || stageWidth / ratio;
      const fitScale = Math.min(
        stageWidth / baseViewport.width,
        stageHeight / baseViewport.height
      );
      const dpr = Math.min(window.devicePixelRatio || 1, 2.5);
      const viewport = page.getViewport({ scale: fitScale * dpr });

      canvas.width = Math.floor(viewport.width);
      canvas.height = Math.floor(viewport.height);
      canvas.style.width = `${Math.floor(viewport.width / dpr)}px`;
      canvas.style.height = `${Math.floor(viewport.height / dpr)}px`;

      renderTask = page.render({ canvasContext: ctx, viewport });
      await renderTask.promise;
      renderTask = null;
      statusEl.hidden = true;
    } catch (err) {
      renderTask = null;
      if (err && err.name === 'RenderingCancelledException') {
        // expected when jumping pages rapidly
      } else {
        statusEl.textContent = 'スライドの描画に失敗しました。右下のリンクから開いてください。';
        statusEl.hidden = false;
      }
    }

    if (pendingPage !== null) {
      const next = pendingPage;
      pendingPage = null;
      renderPage(next);
    }
  }

  function goPrev() {
    if (pdfDoc && currentPage > 1) renderPage(currentPage - 1);
  }

  function goNext() {
    if (pdfDoc && currentPage < pdfDoc.numPages) renderPage(currentPage + 1);
  }

  prevBtn.addEventListener('click', goPrev);
  nextBtn.addEventListener('click', goNext);
  overlayPrev.addEventListener('click', goPrev);
  overlayNext.addEventListener('click', goNext);

  rangeInput.addEventListener('input', () => {
    const val = parseInt(rangeInput.value, 10);
    if (!Number.isNaN(val)) renderPage(val);
  });

  root.addEventListener('keydown', (e) => {
    if (e.target === rangeInput) return;
    if (e.key === 'ArrowRight' || e.key === ' ' || e.key === 'PageDown') {
      e.preventDefault();
      goNext();
    } else if (e.key === 'ArrowLeft' || e.key === 'PageUp') {
      e.preventDefault();
      goPrev();
    } else if (e.key === 'Home') {
      e.preventDefault();
      renderPage(1);
    } else if (e.key === 'End' && pdfDoc) {
      e.preventDefault();
      renderPage(pdfDoc.numPages);
    } else if (e.key === 'f' || e.key === 'F') {
      e.preventDefault();
      toggleFullscreen();
    }
  });

  // Touch swipe support
  let touchStartX = null;
  let touchStartY = null;
  stage.addEventListener('touchstart', (e) => {
    if (e.touches.length === 1) {
      touchStartX = e.touches[0].clientX;
      touchStartY = e.touches[0].clientY;
    }
  }, { passive: true });
  stage.addEventListener('touchend', (e) => {
    if (touchStartX === null || e.changedTouches.length !== 1) return;
    const dx = e.changedTouches[0].clientX - touchStartX;
    const dy = e.changedTouches[0].clientY - touchStartY;
    touchStartX = null;
    touchStartY = null;
    if (Math.abs(dx) > 40 && Math.abs(dx) > Math.abs(dy) * 1.2) {
      if (dx < 0) goNext();
      else goPrev();
    }
  }, { passive: true });

  function toggleFullscreen() {
    if (document.fullscreenElement === root) {
      document.exitFullscreen?.();
    } else {
      root.requestFullscreen?.();
    }
  }

  fsBtn.addEventListener('click', toggleFullscreen);

  const resizeObserver = new ResizeObserver(() => {
    if (pdfDoc) renderPage(currentPage);
  });
  resizeObserver.observe(stage);

  try {
    const pdfjsLib = await loadPdfJs();
    const loadingTask = pdfjsLib.getDocument({
      url: pdfUrl,
      cMapUrl: `${PDFJS_CDN}/cmaps/`,
      cMapPacked: true,
      standardFontDataUrl: `${PDFJS_CDN}/standard_fonts/`,
    });
    pdfDoc = await loadingTask.promise;
    currentPage = Math.min(currentPage, pdfDoc.numPages);
    await renderPage(currentPage);
  } catch (err) {
    statusEl.innerHTML =
      `PDF を読み込めませんでした。<a href="${pdfUrl}" target="_blank" rel="noopener noreferrer">直接開く</a>`;
    statusEl.hidden = false;
  }
}

function boot() {
  document.querySelectorAll('.pdf-slide-viewer').forEach((el) => {
    initViewer(el);
  });
}

if (document.readyState === 'loading') {
  document.addEventListener('DOMContentLoaded', boot);
} else {
  boot();
}
