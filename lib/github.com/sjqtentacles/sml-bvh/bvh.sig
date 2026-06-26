signature BVH =
sig
  type vec3 = real * real * real
  type ray = { origin : vec3, dir : vec3 }

  (* An axis-aligned bounding box in 3D. *)
  type box = { min : vec3, max : vec3 }

  (* ---- box primitives ---- *)
  val boxOfPoints  : vec3 list -> box          (* tightest box over points *)
  val merge        : box * box -> box          (* union of two boxes *)
  val boxCenter    : box -> vec3
  val surfaceArea  : box -> real               (* 2(wl+wh+lh) *)
  val containsPoint: box -> vec3 -> bool

  (* Legacy 1D-symmetric slab test (cube on each axis = [lo,hi]). *)
  val hitAABB      : (real * real) -> ray -> bool
  val hitCube      : ray -> bool

  (* General box hit; returns SOME t (entry parameter, clamped to >= 0 when the
     origin is inside) when the ray meets the box, NONE otherwise. *)
  val hitBox       : box -> ray -> real option

  (* ---- objects ---- *)
  (* An object is an id plus its bounds.  `boundsOf` extracts the box. *)
  type 'a obj = { id : 'a, bounds : box }
  val boundsOf : 'a obj -> box

  (* ---- BVH tree ---- *)
  type 'a tree

  (* Build a BVH by recursive median split on the longest axis of the centroid
     spread.  Leaves hold a single object. *)
  val build      : 'a obj list -> 'a tree
  val treeBounds : 'a tree -> box
  val depth      : 'a tree -> int
  val count      : 'a tree -> int             (* number of objects *)

  (* All object ids whose bounds the ray hits (uses box pruning). *)
  val traverse   : 'a tree -> ray -> 'a list

  (* Nearest object center to a query point (Euclidean), pruning by box. *)
  val nearest    : 'a tree -> vec3 -> 'a option
end
