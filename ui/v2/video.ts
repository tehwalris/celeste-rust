// The replay as an MP4 to share: each frame drawn, encoded with WebCodecs and
// written by mediabunny as a plain file (its length in its header).

import { BufferTarget, CanvasSource, Mp4OutputFormat, Output, getFirstEncodableVideoCodec } from "mediabunny";
import { FPS } from "./data.ts";
import { room as words } from "./text.ts";

/** 4:5, what phones share. */
const [WIDTH, HEIGHT, GAME, MARGIN, TOP] = [1080, 1350, 1000, 40, 186];

export interface Still {
  game: HTMLCanvasElement;
  /** Pixel by pixel, not smoothed. */
  crisp: boolean;
  title: string;
  category: string;
  clock: string;
  /** Under the game: a colour, a line. */
  lines: [string, string][];
  /** The page's, and its ink. */
  colour: string;
  ink: string;
}

function draw(ctx: CanvasRenderingContext2D, s: Still) {
  const text = (t: string, x: number, y: number, font: string, align: CanvasTextAlign = "left") => {
    [ctx.font, ctx.fillStyle, ctx.textAlign] = [font, s.ink, align];
    ctx.fillText(t, x, y);
  };
  ctx.fillStyle = s.colour;
  ctx.fillRect(0, 0, WIDTH, HEIGHT);
  ctx.imageSmoothingEnabled = !s.crisp;
  ctx.drawImage(s.game, MARGIN, TOP, GAME, (GAME * s.game.height) / s.game.width);
  text(s.title, MARGIN, 124, "110px Cut");
  text(words.videoCategory(s.category), MARGIN, 176, "600 38px Jost, sans-serif");
  text(s.clock, WIDTH - MARGIN, 150, "140px Cut", "right");
  s.lines.forEach(([colour, line], i) => {
    const y = HEIGHT - 40 - 46 * (s.lines.length - 1 - i);
    ctx.fillStyle = colour;
    ctx.fillRect(MARGIN, y - 27, 30, 30);
    text(line, MARGIN + 46, y, "600 34px Jost, sans-serif");
  });
}

/** `frames` stills, each shown `times` frames of the video, the last one a
 *  second longer. */
export async function makeVideo(frames: number, still: (i: number) => Still, times: number, progress: (done: number) => void): Promise<Blob> {
  const canvas = document.createElement("canvas");
  [canvas.width, canvas.height] = [WIDTH, HEIGHT];
  // H.264 first: what a phone can share and keep with its photos.
  const codec = await getFirstEncodableVideoCodec(["avc", "vp9", "av1"], { width: WIDTH, height: HEIGHT });
  if (!codec) throw new Error(words.cannot);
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
