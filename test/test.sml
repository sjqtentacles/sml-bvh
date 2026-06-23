structure Tests = struct open Harness structure B = Bvh
fun run () = let
  val () = section "ray origin inside cube"
  val () = checkBool "inside hits"
             (true, B.hitCube { origin = (0.0,0.0,0.0), dir = (0.0,0.0,~1.0) })

  val () = section "ray from outside, direction matters"
  (* origin at x=2 aimed in -x: travels toward the cube -> HIT *)
  val () = checkBool "aimed at box hits"
             (true, B.hitCube { origin = (2.0,0.0,0.0), dir = (~1.0,0.0,0.0) })
  (* same origin aimed in +x: travels away from the cube -> MISS
     (the old origin-only test wrongly reported this as a miss/hit by
      ignoring direction; the slab test gets it right) *)
  val () = checkBool "aimed away misses"
             (false, B.hitCube { origin = (2.0,0.0,0.0), dir = (1.0,0.0,0.0) })

  val () = section "off-axis miss"
  (* parallel to x-axis but y=5 is outside the [-1,1] slab -> miss *)
  val () = checkBool "parallel outside slab misses"
             (false, B.hitCube { origin = (2.0,5.0,0.0), dir = (~1.0,0.0,0.0) })
  (* aimed but passes above the box *)
  val () = checkBool "ray above box misses"
             (false, B.hitCube { origin = (~3.0,3.0,0.0), dir = (1.0,0.0,0.0) })

  val () = section "diagonal hit"
  val () = checkBool "corner approach hits"
             (true, B.hitCube { origin = (~3.0,~3.0,~3.0), dir = (1.0,1.0,1.0) })
in Harness.run () end end
