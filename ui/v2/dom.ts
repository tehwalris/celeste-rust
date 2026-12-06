// The little DOM the pages are built with.

type Child = Node | string | false | null | undefined;

/** `h("a.card", { href }, ...children)`; a function is an event's listener. */
export function h<K extends keyof HTMLElementTagNameMap>(tag: K | `${K}.${string}`, attrs: Record<string, unknown> = {}, ...children: Child[]): HTMLElementTagNameMap[K] {
  const [name, ...classes] = tag.split(".");
  const el = document.createElement(name as K);
  el.className = classes.join(" ");
  for (const [k, v] of Object.entries(attrs)) {
    if (typeof v === "function") el.addEventListener(k, v as EventListener);
    else if (v !== false && v != null) el.setAttribute(k, v === true ? "" : String(v));
  }
  el.append(...children.filter((c): c is Node | string => !!c || c === ""));
  return el;
}

const PATHS = {
  back: "M15 5l-7 7 7 7",
  next: "M9 5l7 7-7 7",
  play: "M8 5v14l11-7z",
  pause: "M7 5h4v14H7zM13 5h4v14h-4z",
  again: "M5 12a7 7 0 1 0 2.5-5.4M5 4v4h4",
  save: "M12 4v11m-5-5l5 5 5-5M5 20h14",
  share: "M12 16V4m-5 5l5-5 5 5M5 13v7h14v-7",
};

/** An icon: `play` and `pause` filled, the others lines. */
export function icon(name: keyof typeof PATHS): SVGSVGElement {
  const t = document.createElement("template");
  const line = name === "play" || name === "pause" ? 'fill="currentColor"' : 'fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"';
  t.innerHTML = `<svg viewBox="0 0 24 24" aria-hidden="true"><path ${line} d="${PATHS[name]}"/></svg>`;
  return t.content.firstChild as SVGSVGElement;
}

/** A canvas as sharp as the screen, redrawn when its size changes. */
export function sharp(canvas: HTMLCanvasElement, draw: (ctx: CanvasRenderingContext2D, w: number, h: number) => void): () => void {
  const redraw = () => {
    const [w, h, d] = [canvas.clientWidth, canvas.clientHeight, devicePixelRatio];
    if (!w) return;
    [canvas.width, canvas.height] = [Math.round(w * d), Math.round(h * d)];
    const ctx = canvas.getContext("2d")!;
    ctx.setTransform(canvas.width / w, 0, 0, canvas.height / h, 0, 0);
    draw(ctx, w, h);
  };
  new ResizeObserver(redraw).observe(canvas);
  return redraw;
}
