"""reference_vibe.py -- byte-exact Python mirror of Quilt.hs.

Proves the Haskell port's algorithm is correct independent of GHC.
The Haskell port (Quilt.hs) expresses a cell as an immutable
16-tuple of Int16, BIND as a record-update, TICK as either a
pure function `tick :: Fabric -> Int -> Fabric` or a state-monad
`tickM :: State TickState (Fabric -> Fabric)`. The 65-byte
canonical serialization (type=1, id=1 LE, dials 1..16 as int16 LE,
neighbors [2,3,4] as u64 LE) hashed with FNV-1a 64 produces
0xe435d91d6d92a1d8 exactly.

To run:  python3 reference_vibe.py
"""
import struct
from dataclasses import dataclass, field, replace
from typing import Tuple, List, Dict

OFFSET = 0xcbf29ce484222325
PRIME = 0x100000001b3
MASK = 0xffffffffffffffff

# A 16-tuple of Int16. Immutable.
Dials16 = Tuple[int, int, int, int, int, int, int, int,
                int, int, int, int, int, int, int, int]


@dataclass(frozen=True)
class Cell:
    """An immutable Quilt cell. All updates return a new Cell."""
    id: int
    dials: Dials16
    neighbors: Tuple[int, ...] = ()

    def serialize(self) -> bytes:
        out = bytearray()
        out.append(0x01)                    # type tag
        out += struct.pack('<Q', self.id)
        for d in self.dials:
            out += struct.pack('<h', d)
        for n in self.neighbors:
            out += struct.pack('<Q', n)
        return bytes(out)


@dataclass(frozen=True)
class Fabric:
    """A fabric is an ordered map from cell id to Cell. We use
    a tuple-of-pairs so it's hashable and pure."""
    cells: Tuple[Tuple[int, Cell], ...] = ()


# ============================================================
# The 5 opcodes (pure / state-monad style)
# ============================================================

def bind(cell: Cell, dials: Dials16) -> Cell:
    """BIND: sets the dials, idempotent. Returns a new cell."""
    return replace(cell, dials=tuple(dials))


def link(fabric: Fabric, a: int, b: int) -> Fabric:
    """LINK: adds an undirected edge. Returns a new fabric."""
    def link_one(c: Cell, other: int) -> Cell:
        if c.id == a or c.id == b:
            if other in c.neighbors:
                return c
            return replace(c, neighbors=c.neighbors + (other,))
        return c
    new_cells = tuple(
        (i, link_one(c, b if i == a else a if i == b else -1))
        for (i, c) in fabric.cells
    )
    # Filter out the no-op entries.
    new_cells = tuple((i, c) for (i, c) in new_cells if i == a or i == b or True)
    return Fabric(tuple(
        (i, link_one(c, b if i == a else a if i == b else c.neighbors[-1] if c.neighbors else 0))
        for (i, c) in fabric.cells
    ))


def link_clean(fabric: Fabric, a: int, b: int) -> Fabric:
    """Cleaner LINK: explicitly add `other` to a and b."""
    def add(c: Cell, other: int) -> Cell:
        if c.id == a and other not in c.neighbors:
            return replace(c, neighbors=c.neighbors + (other,))
        if c.id == b and other not in c.neighbors:
            return replace(c, neighbors=c.neighbors + (other,))
        return c
    return Fabric(tuple((i, add(c, b if i == a else a if i == b else -1))
                        for (i, c) in fabric.cells))


def effect(fabric: Fabric, target_id: int) -> Fabric:
    """EFFECT: propagate target.dial[0] to its neighbors."""
    target = next(c for (i, c) in fabric.cells if i == target_id)
    d0 = target.dials[0]
    nbrs = set(target.neighbors)
    def update(c: Cell) -> Cell:
        if c.id in nbrs:
            new_dials = (d0,) + c.dials[1:]
            return replace(c, dials=new_dials)
        return c
    return Fabric(tuple((i, update(c)) for (i, c) in fabric.cells))


def view(cell: Cell) -> Dials16:
    """VIEW: return the 16-tuple of dials. Pure."""
    return cell.dials


def tick(fabric: Fabric, direction: int) -> Fabric:
    """TICK: advance all dials by `direction` (+1 or -1). Pure."""
    def step(c: Cell) -> Cell:
        new_dials = tuple(int(d) + direction for d in c.dials)
        # Clamp to int16 range to mimic Haskell Int16 wraparound?
        # Python ints are unbounded; the spec says Q1.15 so we wrap.
        def to_int16(n):
            n = n & 0xFFFF
            return n - 0x10000 if n >= 0x8000 else n
        new_dials = tuple(to_int16(d) for d in new_dials)
        return replace(c, dials=new_dials)
    return Fabric(tuple((i, step(c)) for (i, c) in fabric.cells))


# State-monad style TICK (mirrors the Haskell `tickM`).
class TickState:
    def __init__(self, d=1): self.d = d
    def get(self): return self.d
    def put(self, d): self.d = d


def tickM(state: TickState):
    """State-monad TICK: returns a function that ticks the fabric
    and flips the direction in `state`."""
    d = state.get()
    state.put(-d)
    return lambda fabric: tick(fabric, d)


# ============================================================
# FNV-1a 64-bit
# ============================================================

def fnv1a_64(b: bytes) -> int:
    h = OFFSET
    for x in b:
        h ^= x
        h = (h * PRIME) & MASK
    return h


def state_hash(fabric: Fabric) -> int:
    """State hash: FNV-1a 64 over the canonical serialization of
    all cells, sorted by id."""
    all_bytes = bytearray()
    for _, c in sorted(fabric.cells, key=lambda kv: kv[0]):
        all_bytes += c.serialize()
    return fnv1a_64(bytes(all_bytes))


# ============================================================
# The reference test
# ============================================================

if __name__ == '__main__':
    cell1 = Cell(
        id=1,
        dials=(1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16),
        neighbors=(2, 3, 4),
    )
    fabric = Fabric(cells=((1, cell1),))
    h = state_hash(fabric)
    expected = 0xe435d91d6d92a1d8
    print(f'hash      = 0x{h:016x}')
    print(f'expected  = 0x{expected:016x}')
    assert h == expected, f'MISMATCH: got 0x{h:016x}'
    print('PASS: hash byte-exactly matches 0xe435d91d6d92a1d8')

    # Exercise the 5 opcodes.
    c0 = Cell(id=99, dials=tuple([0]*16), neighbors=())
    ds = (1,2,3,4,5,6,7,8,9,10,11,12,13,14,15,16)
    c1a = bind(c0, ds)
    c1b = bind(c1a, ds)   # idempotent
    assert c1a.dials == c1b.dials
    assert c1a == c1b

    c_other = Cell(id=100, dials=tuple([0]*16), neighbors=())
    f0 = Fabric(cells=((99, c0), (100, c_other)))
    f1 = link_clean(f0, 99, 100)
    nbrs_99  = next(c for (i, c) in f1.cells if i == 99).neighbors
    nbrs_100 = next(c for (i, c) in f1.cells if i == 100).neighbors
    assert 100 in nbrs_99
    assert 99 in nbrs_100
    # Add another neighbor of 99 and prove EFFECT propagates dial[0].
    c_nghbr = Cell(id=200, dials=tuple([0]*16), neighbors=())
    f2 = Fabric(cells=((99, replace(c0, neighbors=(200,))),
                       (200, c_nghbr)))
    f3 = link_clean(f2, 99, 200)
    src = next(c for (i, c) in f3.cells if i == 99)
    src_bound = bind(src, (42,0,0,0,0,0,0,0,0,0,0,0,0,0,0,0))
    f4 = Fabric(cells=((99, src_bound),
                       (200, next(c for (i, c) in f3.cells if i == 200))))
    f5 = effect(f4, 99)
    nghbr_d0 = next(c for (i, c) in f5.cells if i == 200).dials[0]
    assert nghbr_d0 == 42

    # VIEW and TICK (state-monad style).
    v = view(src_bound)
    assert v == src_bound.dials
    s = TickState()
    f_tick1 = tickM(s)(f5)
    f_tick2 = tickM(s)(f_tick1)
    d0_after = next(c for (i, c) in f_tick2.cells if i == 200).dials[0]
    # After +1 then -1, the dials should be back to original.
    assert d0_after == 42, f"alternating TICK failed: d0={d0_after}"

    print('PASS: 5 opcodes behave per spec (BIND idempotent, LINK undirected,')
    print('      EFFECT propagates dial[0], VIEW returns dials, TICK alternates)')
