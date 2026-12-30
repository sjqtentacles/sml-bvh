structure Tests = struct open Harness structure B = Bvh

fun run () = let
  (* ---- legacy cube tests still pass ---- *)
  val () = section "legacy hitCube"
  val () = checkBool "inside hits"
             (true, B.hitCube { origin = (0.0,0.0,0.0), dir = (0.0,0.0,~1.0) })
  val () = checkBool "aimed at box hits"
             (true, B.hitCube { origin = (2.0,0.0,0.0), dir = (~1.0,0.0,0.0) })
  val () = checkBool "aimed away misses"
             (false, B.hitCube { origin = (2.0,0.0,0.0), dir = (1.0,0.0,0.0) })
  val () = checkBool "parallel outside slab misses"
             (false, B.hitCube { origin = (2.0,5.0,0.0), dir = (~1.0,0.0,0.0) })

  (* ---- box primitives ---- *)
  val () = section "box primitives"
  val bx = B.boxOfPoints [(0.0,0.0,0.0),(2.0,4.0,6.0),(1.0,1.0,1.0)]
  val (cx,cy,cz) = B.boxCenter bx
  val () = checkRealTol 1E~9 "center x" (1.0, cx)
  val () = checkRealTol 1E~9 "center y" (2.0, cy)
  val () = checkRealTol 1E~9 "center z" (3.0, cz)
  (* surface area of 2x4x6 box = 2(8+12+24) = 88 *)
  val () = checkRealTol 1E~9 "surface area" (88.0, B.surfaceArea bx)
  val () = checkBool "contains interior" (true, B.containsPoint bx (1.0,1.0,1.0))
  val () = checkBool "excludes exterior" (false, B.containsPoint bx (3.0,0.0,0.0))

  val () = section "merge"
  val m = B.merge ( {min=(0.0,0.0,0.0), max=(1.0,1.0,1.0)}
                  , {min=(2.0,~1.0,0.0), max=(3.0,5.0,1.0)} )
  val () = checkRealTol 1E~9 "merge min y" (~1.0, #2 (#min m))
  val () = checkRealTol 1E~9 "merge max x" (3.0, #1 (#max m))
  val () = checkRealTol 1E~9 "merge max y" (5.0, #2 (#max m))

  (* ---- hitBox returns t ---- *)
  val () = section "hitBox t-parameter"
  val box01 = {min=(~1.0,~1.0,~1.0), max=(1.0,1.0,1.0)}
  val t = B.hitBox box01 { origin = (~3.0,0.0,0.0), dir = (1.0,0.0,0.0) }
  val () = checkBool "hit returns SOME" (true, Option.isSome t)
  val () = checkRealTol 1E~9 "entry t = 2" (2.0, valOf t)
  val () = checkBool "miss returns NONE"
             (true, case B.hitBox box01 { origin=(~3.0,0.0,0.0), dir=(~1.0,0.0,0.0) } of NONE => true | _ => false)
  (* origin inside -> t clamped to 0 *)
  val tin = B.hitBox box01 { origin=(0.0,0.0,0.0), dir=(1.0,0.0,0.0) }
  val () = checkRealTol 1E~9 "inside t = 0" (0.0, valOf tin)

  (* ---- slow rays: direction components far below 1 ---- *)
  val () = section "hitBox tiny direction components"
  fun hitT (org, dir) = B.hitBox box01 { origin=org, dir=dir }
  fun checkT name (expected, r) =
    check name (case r of
                    SOME t => Real.abs (t - expected) <= 1E~9 * expected
                  | NONE => false)
  val () = checkT "dir 1e~11" (2.0E11, hitT ((~3.0,0.0,0.0), (1.0E~11,0.0,0.0)))
  val () = checkT "dir 1e~13" (2.0E13, hitT ((~3.0,0.0,0.0), (1.0E~13,0.0,0.0)))
  val () = checkT "dir ~1e~13" (2.0E13, hitT ((3.0,0.0,0.0), (~1.0E~13,0.0,0.0)))
  val () = checkT "dir 1e~200 on y" (2.0E200, hitT ((0.0,~3.0,0.0), (0.0,1.0E~200,0.0)))
  val () = checkT "long ray with one tiny component"
             (2.0E13, hitT ((~2.0E13,~2.0,0.0), (1.0,1.0E~13,0.0)))
  val () = check "tiny component aimed away misses"
             (not (Option.isSome (hitT ((~3.0,0.0,0.0), (~1.0E~13,0.0,0.0)))))
  val () = check "entry parameter past the largest real misses"
             (not (Option.isSome (hitT ((~3.0,0.0,0.0), (1.0E~309,0.0,0.0)))))
  val () = checkT "zero component, origin on the slab face"
             (2.0, hitT ((~3.0,1.0,0.0), (1.0,0.0,0.0)))
  val () = checkT "negative zero component, origin on the slab face"
             (2.0, hitT ((~3.0,~1.0,0.0), (1.0,~0.0,0.0)))
  val () = check "zero component outside the slab misses"
             (not (Option.isSome (hitT ((~3.0,1.5,0.0), (1.0,0.0,0.0)))))
  val () = check "negative zero component outside the slab misses"
             (not (Option.isSome (hitT ((~3.0,1.5,0.0), (1.0,~0.0,0.0)))))

  (* ---- build a small scene ---- *)
  val () = section "tree build / bounds / count / depth"
  fun cubeAt (id, (x,y,z)) =
    { id = id, bounds = { min=(x-0.5,y-0.5,z-0.5), max=(x+0.5,y+0.5,z+0.5) } }
  val centers = [ (0, (0.0,0.0,0.0)), (1, (5.0,0.0,0.0)), (2, (0.0,5.0,0.0))
                , (3, (5.0,5.0,0.0)), (4, (2.5,2.5,0.0)), (5, (~5.0,0.0,0.0)) ]
  val objs = List.map cubeAt centers
  val tree = B.build objs
  val () = checkInt "count = 6" (6, B.count tree)
  val () = checkBool "depth >= 3 (balanced-ish)" (true, B.depth tree >= 3)
  val tb = B.treeBounds tree
  val () = checkRealTol 1E~9 "tree min x" (~5.5, #1 (#min tb))
  val () = checkRealTol 1E~9 "tree max x" (5.5, #1 (#max tb))

  (* ---- traverse vs brute force ---- *)
  val () = section "traverse vs brute force"
  fun bruteHit ray =
    List.mapPartial (fn o' => case B.hitBox (B.boundsOf o') ray of
                                  SOME _ => SOME (#id o') | NONE => NONE) objs
  fun sorted xs =
    let fun ins (x, []) = [x]
          | ins (x, y :: ys) = if x <= y then x :: y :: ys else y :: ins (x, ys)
    in List.foldr ins [] xs end
  val rays = [ { origin=(~10.0,0.0,0.0), dir=(1.0,0.0,0.0) }     (* along x: hits 5,0,4?,1 *)
             , { origin=(2.5,2.5,~10.0), dir=(0.0,0.0,1.0) }     (* up z through (2.5,2.5) *)
             , { origin=(100.0,100.0,100.0), dir=(1.0,1.0,1.0) } (* away from all -> none *)
             , { origin=(5.0,5.0,~10.0), dir=(0.0,0.0,1.0) } ]
  fun checkRay (i, ray) =
    let val a = sorted (B.traverse tree ray)
        val b = sorted (bruteHit ray)
    in checkIntList ("ray " ^ Int.toString i ^ " matches brute") (b, a) end
  val () = List.app checkRay (List.tabulate (List.length rays, fn i => (i, List.nth (rays, i))))

  (* ---- nearest vs brute force ---- *)
  val () = section "nearest vs brute force"
  fun bruteNearest (p : real*real*real) =
    let
      fun d2 ((x0,y0,z0),(x1,y1,z1)) =
        let val dx=x1-x0 val dy=y1-y0 val dz=z1-z0 in dx*dx+dy*dy+dz*dz end
      fun go [] best = best
        | go (o' :: tl) best =
            let val dd = d2 (B.boxCenter (B.boundsOf o'), p)
            in case best of
                   NONE => go tl (SOME (#id o', dd))
                 | SOME (_, bd) => go tl (if dd < bd then SOME (#id o', dd) else best)
            end
    in case go objs NONE of SOME (id,_) => SOME id | NONE => NONE end
  fun checkNearest p =
    checkInt ("nearest to point") (valOf (bruteNearest p), valOf (B.nearest tree p))
  val () = checkNearest (0.1,0.1,0.0)      (* -> 0 *)
  val () = checkNearest (4.9,0.2,0.0)      (* -> 1 *)
  val () = checkNearest (~6.0,0.0,0.0)     (* -> 5 *)
  val () = checkNearest (5.0,4.0,0.0)      (* -> 3 *)
  val () = checkNearest (2.4,2.6,0.0)      (* -> 4 *)

  (* ---- single-object tree ---- *)
  val () = section "single object"
  val one = B.build [cubeAt (42, (1.0,1.0,1.0))]
  val () = checkInt "count 1" (1, B.count one)
  val () = checkInt "depth 1" (1, B.depth one)
  val () = checkBool "nearest = 42" (true, B.nearest one (0.0,0.0,0.0) = SOME 42)

in Harness.run () end end
