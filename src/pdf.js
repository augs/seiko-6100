let manual;

async function openManual() {
  const pdf = await import("pdfjs-dist");
  pdf.GlobalWorkerOptions.workerSrc = (
    await import("pdfjs-dist/build/pdf.worker.min.mjs?url")
  ).default;
  return pdf.getDocument({
    url: "./7009A.pdf",
    wasmUrl: new URL("wasm/", document.baseURI).href,
  }).promise;
}

export class PdfPage extends HTMLElement {
  disconnectedCallback() {
    this.task?.cancel();
  }

  set pageNumber(n) {
    this.renderPage(n).catch((error) => {
      if (this.isConnected)
        this.dispatchEvent(
          new CustomEvent("pdf-error", { detail: String(error) }),
        );
    });
  }

  async renderPage(n) {
    manual ??= openManual().catch((error) => {
      manual = null;
      throw error;
    });
    const doc = await manual;
    if (!this.isConnected) return;
    const page = await doc.getPage(n);
    if (!this.isConnected) return;
    const { width, height } = page.getViewport({ scale: 1 });
    const viewport = page.getViewport({
      scale: Math.min(1600 / width, 2600 / height),
    });
    const canvas = document.createElement("canvas");
    canvas.width = Math.ceil(viewport.width);
    canvas.height = Math.ceil(viewport.height);
    this.task = page.render({ canvas, viewport });
    await this.task.promise;
    this.replaceChildren(canvas);
  }
}
