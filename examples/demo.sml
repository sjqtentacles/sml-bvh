(* demo.sml - build a small BVH over five boxes, then exercise box math,
   traversal, and nearest-neighbour queries. Deterministic: no wall-clock,
   no unseeded randomness, identical output on every run and both
   compilers. *)

fun fmtR x =
  let val x = if Real.== (x, 0.0) then 0.0 else x
  in Real.fmt (StringCvt.FIX (SOME 2)) x end

fun fmtVec ((x, y, z) : Bvh.vec3) =
  "(" ^ fmtR x ^ ", " ^ fmtR y ^ ", " ^ fmtR z ^ ")"

fun fmtBox ({ min, max } : Bvh.box) =
  "min=" ^ fmtVec min ^ " max=" ^ fmtVec max

val objs : int Bvh.obj list =
  [ { id = 1, bounds = { min = (0.0,0.0,0.0),    max = (1.0,1.0,1.0) } }
  , { id = 2, bounds = { min = (5.0,0.0,0.0),    max = (6.0,1.0,1.0) } }
  , { id = 3, bounds = { min = (0.0,5.0,0.0),    max = (1.0,6.0,1.0) } }
  , { id = 4, bounds = { min = (10.0,10.0,10.0), max = (11.0,11.0,11.0) } }
  , { id = 5, bounds = { min = (2.0,2.0,0.0),    max = (3.0,3.0,1.0) } }
  ]

val tree = Bvh.build objs

val () = print ("count = " ^ Int.toString (Bvh.count tree) ^ "\n")
val () = print ("depth = " ^ Int.toString (Bvh.depth tree) ^ "\n")
val () = print ("treeBounds: " ^ fmtBox (Bvh.treeBounds tree) ^ "\n")

val ptsBox = Bvh.boxOfPoints [(0.0,0.0,0.0), (3.0,4.0,0.0), (1.0,~2.0,5.0)]
val () = print ("boxOfPoints: " ^ fmtBox ptsBox ^ "\n")

val () = print ("surfaceArea(obj1) = "
                ^ fmtR (Bvh.surfaceArea (#bounds (List.nth (objs, 0)))) ^ "\n")

val ray1 = { origin = (~1.0, 0.5, 0.5), dir = (1.0, 0.0, 0.0) } : Bvh.ray
val hits = Bvh.traverse tree ray1
val () = print ("traverse hits: [" ^ String.concatWith "," (List.map Int.toString hits) ^ "]\n")

val () =
  case Bvh.nearest tree (5.5, 0.5, 0.9) of
    NONE => print "nearest to (5.50, 0.50, 0.90) = none\n"
  | SOME id => print ("nearest to (5.50, 0.50, 0.90) = " ^ Int.toString id ^ "\n")

val box2 = #bounds (List.nth (objs, 1))
val ray2 = { origin = (0.0, 0.5, 0.5), dir = (1.0, 0.0, 0.0) } : Bvh.ray
val () =
  case Bvh.hitBox box2 ray2 of
    NONE => print "hitBox(obj2, ray2) = no hit\n"
  | SOME t => print ("hitBox(obj2, ray2) t = " ^ fmtR t ^ "\n")
