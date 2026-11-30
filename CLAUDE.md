# Notes for coding agents

## Scene code

Before writing or changing scene code (scene nodes, draw buffers, picking, camera uniforms), read `WOMBAT-HEAP-NOTES.md` in this directory and `~/projects/wombat.fable/docs/heap.md`. The renderer batches plain leaves by itself: one leaf per thing, no hand-built instance buffers for things a user can click, no camera matrices passed as uniforms, no hand-written picking.
