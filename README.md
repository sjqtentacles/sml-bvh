# sml-bvh

[![CI](https://github.com/sjqtentacles/sml-bvh/actions/workflows/ci.yml/badge.svg)](https://github.com/sjqtentacles/sml-bvh/actions/workflows/ci.yml)

Ray / axis-aligned-bounding-box intersection for Standard ML — the core test
that a bounding-volume hierarchy (BVH) is built on. Implements the classic
**slab method**, accounting for ray origin *and* direction.

## API

```sml
type ray = { origin : real * real * real, dir : real * real * real }

Bvh.hitCube { origin = (0.0, 0.0, ~5.0), dir = (0.0, 0.0, 1.0) }   (* true  *)
Bvh.hitCube { origin = (0.0, 0.0, ~5.0), dir = (0.0, 0.0, ~1.0) }  (* false *)
```

`hitCube` tests a ray against the axis-aligned cube `[-1,1]³`. It intersects the
three coordinate slabs, keeps the overlapping `[tmin, tmax]` interval, and
reports a hit when that interval is non-empty and lies in front of the ray
origin (`tmax ≥ 0`). Rays parallel to an axis are handled by the standard
degenerate-slab check.

## Scope and limitations

- A single fixed AABB (the unit cube). This is the intersection primitive, not a
  full hierarchy: there is no tree construction, splitting heuristic (SAH), or
  multi-object traversal.
- Returns a boolean hit/miss, not the hit distance, normal, or surface point.

## Installing with smlpkg

```sh
smlpkg add github.com/sjqtentacles/sml-bvh
smlpkg sync
```

Reference from your `.mlb`:

```
lib/github.com/sjqtentacles/sml-bvh/bvh.mlb
```

## Building and testing

```sh
make test        # MLton
make test-poly   # Poly/ML
make all-tests   # both
make clean
```

## Project layout

```
sml.pkg
Makefile
lib/github.com/sjqtentacles/sml-bvh/
  bvh.sig
  bvh.sml      ray-AABB slab intersection
  bvh.mlb
test/
  test.sml     inside, front/back direction, off-axis miss, diagonal hit
```

## License

MIT. See [LICENSE](LICENSE).
