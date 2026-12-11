// Development aid: copy art files out of the game, for tools/export/tree_ui.py.  node export/dev/art.mjs <list file: one path a line> <out dir> [folder to take all .dds of ...]
import fs from 'fs'; import path from 'path';
import { openGame } from '../lib/game.mjs';
const game = await openGame();
const [list, out, ...dirs] = process.argv.slice(2);
let files = fs.readFileSync(list, 'utf8').split('\n').filter(Boolean).map(f => f.toLowerCase());
for (const d of dirs) files.push(...game.listDir(d).files.filter(f => f.endsWith('.dds')));
let ok = 0;
for (const f of files) {
  let b; try { b = game.readFile(f); } catch (e) { b = null; }
  if (!b) { console.log('MISSING', f); continue; }
  const p = path.join(out, f); fs.mkdirSync(path.dirname(p), { recursive: true }); fs.writeFileSync(p, b); ok++;
}
console.log(ok, 'of', files.length, 'written');
