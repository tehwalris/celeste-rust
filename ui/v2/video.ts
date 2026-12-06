// The replay as an MP4 to share: each frame drawn, encoded with WebCodecs and
// written by mediabunny as a plain file (its length in its header).

import { BufferTarget, CanvasSource, Mp4OutputFormat, Output, getFirstEncodableVideoCodec } from "mediabunny";
import { FPS } from "./data.ts";

/** 4:5, what phones share; the game at 8x. */
const [WIDTH, HEIGHT, GAME, MARGIN, TOP] = [1080, 1350, 1024, 28, 196];

export interface Still {
  game: HTMLCanvasElement;
  title: string;
  category: string;
  clock: string;
  /** Under the game: a colour, a line. */
  lines: [string, string][];
}

function draw(ctx: CanvasRenderingContext2D, s: Still) {
  const text = (t: string, x: number, y: number, size: number, colour: string, align: CanvasTextAlign = "left") => {
    ctx.font = `700 ${size}px system-ui, sans-serif`;
    [ctx.fillStyle, ctx.textAlign] = [colour, align];
    ctx.fillText(t, x, y);
  };
  ctx.fillStyle = "#0b0c15";
  ctx.fillRect(0, 0, WIDTH, HEIGHT);
  ctx.imageSmoothingEnabled = false;
  ctx.drawImage(s.game, MARGIN, TOP, GAME, GAME);
  text(s.title, MARGIN, 96, 76, "#fff1e8");
  text(`Celeste Classic ${s.category}`, MARGIN, 158, 40, "#a3a6bf");
  text(s.clock, WIDTH - MARGIN, 150, 140, "#ffa300", "right");
  s.lines.forEach(([colour, line], i) => {
    const y = TOP + GAME + 52 + 48 * i;
    ctx.fillStyle = colour;
    ctx.fillRect(MARGIN, y - 28, 30, 30);
    text(line, MARGIN + 46, y, 36, "#fff1e8");
  });
}

/** `frames` stills, each shown `times` frames of the video, the last one a
 *  second longer. */
export async function makeVideo(frames: number, still: (i: number) => Still, times: number, progress: (done: number) => void): Promise<Blob> {
  const canvas = document.createElement("canvas");
  [canvas.width, canvas.height] = [WIDTH, HEIGHT];
  // H.264 first: what a phone can share and keep with its photos.
  const codec = await getFirstEncodableVideoCodec(["avc", "vp9", "av1"], { width: WIDTH, height: HEIGHT });
  if (!codec) throw new Error("this browser cannot encode video");
  const output = new Output({ format: new Mp4OutputFormat({ fastStart: "in-memory" }), target: new BufferTarget() });
  const source = new CanvasSource(canvas, { codec, bitrate: 8_000_000, keyFrameInterval: 2 });
  output.addVideoTrack(source, { frameRate: FPS });
  await output.start();
  for (let i = 0, at = 0; i < frames; i++) {
    draw(canvas.getContext("2d")!, still(i));
    for (let k = i === frames - 1 ? times + FPS : times; k > 0; k--) await source.add(at++ / FPS, 1 / FPS);
    progress((i + 1) / frames);
    // The page shows how far it is.
    if (i % 8 === 0) await new Promise((r) => setTimeout(r));
  }
  await output.finalize();
  return new Blob([output.target.buffer!], { type: "video/mp4" });
}
