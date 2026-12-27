//! THE DRAW CALLS of a run on a real PICO-8: a chain's cart
//! (`pico8::cart`), given the game's graphics and made to print, for every
//! frame of its last room, the calls `_draw` made and a hash of the screen
//! they left (`Frame`). The clouds and the snow (`rnd` decoration), the
//! room's title card and the screen shake are left out of both.

use anyhow::{bail, ensure, Context, Result};

/// A cart with the game's graphics (Celia's copy): they are not in this
/// repository, nor in anything it writes but the site's data.
fn graphics_cart() -> std::path::PathBuf {
    format!("{}/src/github.com/gonengazit/Celia/carts/celeste.p8", std::env::var("HOME").unwrap_or_default()).into()
}

/// The sprite sheet's first two pages (sprites 0-127): 64 rows of 128 hex
/// digits, a colour each.
pub fn graphics() -> Result<Vec<String>> {
    let path = graphics_cart();
    let text = std::fs::read_to_string(&path).with_context(|| format!("the game's graphics: {}", path.display()))?;
    let rows: Vec<String> = text.lines().skip_while(|l| *l != "__gfx__").skip(1).take(64).map(str::to_string).collect();
    ensure!(rows.len() == 64 && rows.iter().all(|r| r.len() == 128), "{}: no 128x64 sprites", path.display());
    Ok(rows)
}

/// Before the game starts: the font (a `font` line, a 3x5 mask per character
/// from the space on), every drawing function logged, `__screen` (the
/// frame's `draw` line). PICO-8's own functions are locals: only an
/// assignment in the text replaces them.
const LOG: &str = "local font='font'
for i=32,126 do
  cls() print(chr(i),0,0,7)
  local m=0
  for b=0,14 do if pget(b%3,b\\3)==7 then m=m|1<<b end end
  font=font..' '..m
end
printh('@P8@ '..font)
__ops=''
function __log(k,f)
  return function(...)
    if __quiet then return end
    __ops=__ops..';'..k
    for v in all({...}) do __ops=__ops..','..tostr(type(v)=='number' and flr(v) or v) end
    return f(...)
  end
end
spr,circfill,rectfill,line,map,pal,print=__log('s',spr),__log('c',circfill),__log('r',rectfill),__log('l',line),__log('m',map),__log('p',pal),__log('t',print)
function camera() end
local __draw_object=draw_object
function draw_object(o)
  __quiet=o.type==room_title
  local who=o.type==player or o.type==player_spawn
  if who then __ops=__ops..';<' end
  __draw_object(o)
  if who then __ops=__ops..';>' end
  __quiet=false
end
function __screen()
  local h=0
  for i=0,2047 do h=h*33+peek4(0x6000+i*4) end
  printh('@P8@ draw '..__frame..' '..sub(tostr(h,true),3)..__ops)
end
_init() clouds,particles={},{}";

/// `cart` (a chain's) with the graphics, logging its draws.
pub fn log(cart: &str) -> Result<String> {
    let mut out = cart.to_string();
    let mut replace = |from: &str, to: &str| -> Result<()> {
        ensure!(out.matches(from).count() == 1, "expected exactly one {from:?} in the cart");
        out = out.replacen(from, to, 1);
        Ok(())
    };
    replace("\n_init()\n", &format!("\n{LOG}\n"))?;
    replace("  _update()\n  _draw()\n", "  __ops=''\n  _update()\n  _draw()\n  if __seg==#__segs then __screen() end\n")?;
    replace(&format!("__gfx__\n{}\n", vec!["0".repeat(128); 64].join("\n")), &format!("__gfx__\n{}\n", graphics()?.join("\n")))?;
    Ok(out)
}

/// One drawn frame.
#[derive(Debug, PartialEq)]
pub struct Frame {
    /// The chain's frame.
    pub f: u32,
    /// The screen's hash: `h*33 + w` over its 2048 little-endian words.
    pub screen: String,
    /// The draw calls (`call`), `;` between them; empty while the game is
    /// frozen (it draws nothing: the screen stays).
    pub calls: String,
}

/// The `draw` lines of a run, in order.
pub fn frames(lines: &[String]) -> Result<Vec<Frame>> {
    let font: Vec<u32> = lines.iter().find_map(|l| l.strip_prefix("font ")).context("no font line")?.split(' ').map(|m| Ok(m.parse()?)).collect::<Result<_>>()?;
    let frame = |l: &str| -> Result<Frame> {
        let mut calls = l.split(';');
        let (f, screen) = calls.next().and_then(|h| h.split_once(' ')).with_context(|| format!("a draw line {l:?}"))?;
        let calls: Vec<String> = calls.filter_map(|c| call(c, &font).transpose()).collect::<Result<_>>()?;
        Ok(Frame { f: f.parse()?, screen: screen.replace('.', ""), calls: calls.join(";") })
    };
    lines.iter().filter_map(|l| l.strip_prefix("draw ")).map(frame).collect()
}

/// One call, short: `s` sprite,x,y[,1 flipped in x + 2 in y]; `m` the room's
/// tiles with flag; `r` x0,y0,x1,y1,colour; `c` x,y,r,colour; `l`
/// x0,y0,x1,y1,colour; `p` from,to (the palette, as it was at the frame's
/// start before); `t` x,y,colour,a 3x5 mask per character; `<` and `>`
/// around the player. `None`: nothing to see.
fn call(c: &str, font: &[u32]) -> Result<Option<String>> {
    let a: Vec<&str> = c.split(',').collect();
    let num = |i: usize| -> Result<i32> { a.get(i).and_then(|v| v.parse().ok()).with_context(|| format!("a draw call {c:?}")) };
    Ok(match (a[0], a.len()) {
        ("<" | ">", 1) => Some(c.to_string()),
        ("p", 1) => None,
        ("s", 4) => Some(format!("s{}", a[1..4].join(","))),
        ("s", 8) => {
            ensure!((a[4], a[5]) == ("1", "1"), "a sprite of several tiles: {c:?}");
            let flip = u8::from(a[6] == "true") + 2 * u8::from(a[7] == "true");
            Some(format!("s{}{}", a[1..4].join(","), if flip > 0 { format!(",{flip}") } else { String::new() }))
        }
        ("m", 8) => {
            ensure!((num(3)?, num(4)?) == (0, 0), "the room's tiles off their place: {c:?}");
            Some(format!("m{}", a[7]))
        }
        // A rectangle as PICO-8 fills it, its corners in either order: none
        // wholly off the screen (the frame around it, for the shake), else
        // from its least corner (the summit's bars, `rectfill(0,0,diff,128)`
        // with `diff` < 0, fill column 0).
        ("r", 6) => {
            let ((x0, x1), (y0, y1)) = ((num(1)?.min(num(3)?), num(1)?.max(num(3)?)), (num(2)?.min(num(4)?), num(2)?.max(num(4)?)));
            (x1 >= 0 && y1 >= 0 && x0 <= 127 && y0 <= 127).then(|| format!("r{x0},{y0},{x1},{y1},{}", a[5]))
        }
        ("l", 6) | ("c", 5) | ("p", 3) => Some(format!("{}{}", a[0], a[1..].join(","))),
        ("t", 5..) => {
            let (text, at) = a[1..].split_at(a.len() - 4);
            let masks: Vec<String> = text.join(",").bytes().map(|b| b.checked_sub(32).and_then(|i| font.get(usize::from(i))).map(u32::to_string).with_context(|| format!("no glyph for {:?}", b as char))).collect::<Result<_>>()?;
            Some(format!("t{},{}", at.join(","), masks.join(",")))
        }
        _ => bail!("an unknown draw call {c:?}"),
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    /// The draw lines as the cart prints them.
    #[test]
    fn draw_lines_parse() {
        let font = format!("font{}", (32..127).map(|i| format!(" {i}")).collect::<String>());
        let line = "draw 660 ebdc.486f;p;r,0,0,128,128,0;m,96,0,0,0,16,16,4;<;p,8,12;c,17,124,2,8;s,3,16,120,1,1,true,false;>;s,45,74,22;t,a,b,76,8,7;r,-5,-5,-1,133,0";
        let fs = frames(&[font.clone(), line.into(), "draw 661 ebdc.486f".into()]).expect("frames");
        assert_eq!(fs[0], Frame { f: 660, screen: "ebdc486f".into(), calls: "r0,0,128,128,0;m4;<;p8,12;c17,124,2,8;s3,16,120,1;>;s45,74,22;t76,8,7,97,44,98".into() });
        assert_eq!(fs[1].calls, "", "frozen");
        // The summit's bars near its edges: column 0 filled, the right one off the screen.
        let bars = frames(&[font.clone(), "draw 7 0;r,0,0,-14,128,0;r,142,0,128,128,0".into()]).expect("frames");
        assert_eq!(bars[0].calls, "r-14,0,0,128,0");
        assert!(frames(&[font, "draw 1 0;x,1".into()]).is_err(), "an unknown call");
    }
}
