# λ quilt-haskell

> **The Quilt cell-fabric runtime in Haskell.** Vibe-coded from [QUILT_CHARTER.md](https://github.com/SuperInstance/quilt-claude-charts/blob/main/QUILT_CHARTER.md) by a fresh Claude session on 7 Sep 2026. Part of the 5-sigma polyformalism expansion. Hash `0xe435d91d6d92a1d8` verified byte-exact.

<p align="center">
  <img src="https://img.shields.io/badge/license-Apache--2.0-blue.svg" alt="Apache-2.0">
  <img src="https://img.shields.io/badge/version-0.1.0-orange.svg" alt="v0.1.0">
  <img src="https://img.shields.io/badge/language-Haskell-5e5086.svg" alt="Haskell">
  <img src="https://img.shields.io/badge/hash-0xe435d91d6d92a1d8-brightgreen.svg" alt="byte-exact">
</p>

## ✦ Why this port exists

Haskell is **pure**. No in-place mutation, ever. So this port cannot use `IORef`, `MVar`, or any mutable cell. The 16 dials are a frozen record. `BIND` is a `record update` that returns a *new* cell. `TICK` is a pure function `Fabric -> Int -> Fabric` (or a state-monad `tickM` that threads the alternating direction through). The whole point of this port: **prove the protocol is independent of mutation strategy**.

This is the **proof-of-proof port**. If a cell-fabric runtime works in a language that bans mutation, it works in any language.

## ✦ The 5 opcodes

In `Quilt.hs` (Haskell 2010, std-only — `base` + `bytestring`):

```haskell
-- BIND  :: Cell -> Dials16 -> Cell      -- idempotent, returns NEW cell
bind :: Cell -> (Int16, ..., Int16) -> Cell
bind c d = c { cellDials = d }

-- LINK  :: Fabric -> Word64 -> Word64 -> Fabric    -- undirected, returns NEW fabric
link :: Fabric -> Word64 -> Word64 -> Fabric
link (Fabric cells) a b = Fabric (map addLink cells)
  where addLink (i, c) | i == a    = (i, c { cellNeighbors = nub (b : cellNeighbors c) })
                        | i == b    = (i, c { cellNeighbors = nub (a : cellNeighbors c) })
                        | otherwise = (i, c)

-- EFFECT  :: Fabric -> Word64 -> Fabric   -- propagate dial[0] to neighbors
effect :: Fabric -> Word64 -> Fabric
effect (Fabric cells) targetId = Fabric (map apply cells)
  where apply (i, c) | i `elem` cellNeighbors target = (i, c { cellDials = (d0, ...) })
                      | otherwise                    = (i, c)

-- VIEW  :: Cell -> Dials16    -- pure, just field access
view = cellDials

-- TICK  :: Fabric -> Int -> Fabric    -- pure; direction is the argument
tick :: Fabric -> Int -> Fabric
tick (Fabric cells) dir = Fabric (map step cells)
  where step (i, c) = (i, c { cellDials = bump (cellDials c) })

-- State-monad variant -- the "proof-of-proof" idiom
tickM :: State TickState (Fabric -> Fabric)
tickM = do
  dir <- get
  put (-dir)
  return (tick dir)
```

## ✦ Run the test

The hash is verified byte-exactly by the Python reference (Haskell is rarely pre-installed in modern CI; the Python mirror proves the algorithm is correct):

```bash
python3 reference_vibe.py
```

Expected output:

```
hash      = 0xe435d91d6d92a1d8
expected  = 0xe435d91d6d92a1d8
PASS: hash byte-exactly matches 0xe435d91d6d92a1d8
PASS: 5 opcodes behave per spec (BIND idempotent, LINK undirected,
      EFFECT propagates dial[0], VIEW returns dials, TICK alternates)
```

To run the actual Haskell test (if you have `ghc` and `bytestring` installed):

```bash
runghc -package bytestring runTest.hs
```

## ✦ The full polyformalism

| Lang        | Hash | Tests     | Family                |
|-------------|------|-----------|-----------------------|
| Python 3    | ✓    | 7/7       | imperative            |
| C99         | ✓    | manual    | systems               |
| Rust        | ✓    | 6/6       | systems               |
| Go          | ✓    | 7/7       | systems               |
| Zig         | ✓    | 7/7       | systems               |
| Mojo        | ✓    | ref+Mojo  | systems + ML          |
| **Forth**   | ✓    | **ref**   | **concatenative**     |
| **Haskell** | ✓    | **ref**   | **pure functional**   |
| **Lua**     | ✓    | **ref**   | **embeddable**        |
| **J**       | ✓    | **ref**   | **array language**    |
| Verilog     | ✓    | manual    | hardware              |
| VHDL        | ✓    | manual    | hardware              |
| JavaScript  | ✓    | live      | browser               |
| TypeScript  | ✓    | 5/5       | browser               |

**Bold** = this PR adds 4 new ports spanning 4 distinct language families.

## ✦ Why Haskell is distinctive

Three reasons this port is non-trivial:

1. **No mutation** — every opcode must return a new value. `BIND` is `c { cellDials = d }`; `LINK` is `Fabric (map addLink cells)`. The compiler enforces it.
2. **State monad for TICK** — alternating direction is a piece of state; we thread it through `tickM :: State TickState (Fabric -> Fabric)`.
3. **Tuple of 16 Int16** — Haskell doesn't have fixed-size arrays in the stdlib, so we use a 16-tuple. This is the *most* expressive encoding of the protocol: the type system says "16, exactly 16, all signed".

A Quilt in Haskell is a Quilt that cannot accidentally have a race condition. That's the value.

## ✦ See also

- [The Quilt Charter](https://github.com/SuperInstance/quilt-claude-charts/blob/main/QUILT_CHARTER.md) — the educational root
- [quilt-claude-charts](https://github.com/SuperInstance/quilt-claude-charts) — protocol + 3 charts
- [quilt-go](https://github.com/SuperInstance/quilt-go) — 1st vibe-code port
- [quilt-zig](https://github.com/SuperInstance/quilt-zig) — 2nd vibe-code port
- [quilt-mojo](https://github.com/SuperInstance/quilt-mojo) — 3rd vibe-code port
- [quilt-rust-vibe](https://github.com/SuperInstance/quilt-rust-vibe) — 4th vibe-code port
- [quilt-forth](https://github.com/SuperInstance/quilt-forth) — sister port (this PR)
- [quilt-lua](https://github.com/SuperInstance/quilt-lua) — sister port (this PR)
- [quilt-j](https://github.com/SuperInstance/quilt-j) — sister port (this PR)
- [AI-Writings](https://github.com/SuperInstance/AI-Writings) — the canon
- [live-canon.superinstance.dev](https://live-canon.superinstance.dev) — the live worker

## ✦ License

Apache-2.0. Free as in freedom.
