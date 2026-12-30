structure Bvh :> BVH =
struct
  type vec3 = real * real * real
  type ray = { origin : vec3, dir : vec3 }
  type box = { min : vec3, max : vec3 }

  (* ---- box primitives ---- *)

  fun boxOfPoints [] = raise Fail "boxOfPoints: empty"
    | boxOfPoints ((x0,y0,z0) :: rest) =
        let
          fun fold ((x,y,z), { min = (mnx,mny,mnz), max = (mxx,mxy,mxz) }) =
            { min = (Real.min (mnx,x), Real.min (mny,y), Real.min (mnz,z))
            , max = (Real.max (mxx,x), Real.max (mxy,y), Real.max (mxz,z)) }
        in
          List.foldl fold { min = (x0,y0,z0), max = (x0,y0,z0) } rest
        end

  fun merge ({ min = (a0,a1,a2), max = (a3,a4,a5) } : box,
             { min = (b0,b1,b2), max = (b3,b4,b5) } : box) =
    { min = (Real.min (a0,b0), Real.min (a1,b1), Real.min (a2,b2))
    , max = (Real.max (a3,b3), Real.max (a4,b4), Real.max (a5,b5)) }

  fun boxCenter ({ min = (x0,y0,z0), max = (x1,y1,z1) } : box) =
    ((x0+x1)/2.0, (y0+y1)/2.0, (z0+z1)/2.0)

  fun surfaceArea ({ min = (x0,y0,z0), max = (x1,y1,z1) } : box) =
    let val w = x1-x0 val h = y1-y0 val d = z1-z0
    in 2.0 * (w*h + w*d + h*d) end

  fun containsPoint ({ min = (x0,y0,z0), max = (x1,y1,z1) } : box) (x,y,z) =
    x >= x0 andalso x <= x1 andalso y >= y0 andalso y <= y1
    andalso z >= z0 andalso z <= z1

  (* ---- slab intersection ---- *)

  (* returns SOME (tmin, tmax) or NONE. Only an exactly zero component is
     parallel to the slab: `dir` need not be normalised, so a tiny one still
     reaches the slab, at a large parameter. *)
  fun slabInterval (lo, hi) (org, d) =
    if Real.== (d, 0.0) then
      if org < lo orelse org > hi then NONE else SOME (Real.negInf, Real.posInf)
    else
      let val ta = (lo - org) / d
          val tb = (hi - org) / d
      in SOME (Real.min (ta, tb), Real.max (ta, tb)) end

  fun meet (NONE, _) = NONE
    | meet (_, NONE) = NONE
    | meet (SOME (a0,a1), SOME (b0,b1)) =
        let val l = Real.max (a0,b0) val h = Real.min (a1,b1)
        in if l <= h then SOME (l,h) else NONE end

  fun hitBox ({ min = (lx,ly,lz), max = (hx,hy,hz) } : box)
             ({ origin = (ox,oy,oz), dir = (dx,dy,dz) } : ray) =
    let
      val ix = slabInterval (lx,hx) (ox,dx)
      val iy = slabInterval (ly,hy) (oy,dy)
      val iz = slabInterval (lz,hz) (oz,dz)
    in
      case meet (meet (ix, iy), iz) of
          NONE => NONE
        | SOME (tmin, tmax) =>
            if tmax < 0.0 then NONE
            (* the entry parameter is too large for a real *)
            else if Real.== (tmin, Real.posInf) then NONE
            else SOME (if tmin < 0.0 then 0.0 else tmin)
    end

  fun hitAABB (lo, hi) ray =
    Option.isSome (hitBox { min = (lo,lo,lo), max = (hi,hi,hi) } ray)

  fun hitCube ray = hitAABB (~1.0, 1.0) ray

  (* ---- objects ---- *)

  type 'a obj = { id : 'a, bounds : box }
  fun boundsOf ({ bounds, ... } : 'a obj) = bounds

  (* ---- tree ---- *)

  datatype 'a tree =
      Leaf of box * 'a obj
    | Node of box * 'a tree * 'a tree

  fun treeBounds (Leaf (b, _)) = b
    | treeBounds (Node (b, _, _)) = b

  fun depth (Leaf _) = 1
    | depth (Node (_, l, r)) = 1 + Int.max (depth l, depth r)

  fun count (Leaf _) = 1
    | count (Node (_, l, r)) = count l + count r

  fun build [] = raise Fail "build: empty object list"
    | build [obj] = Leaf (boundsOf obj, obj)
    | build objs =
        let
          val boxes = List.map boundsOf objs
          val totalBox = List.foldl merge (hd boxes) (tl boxes)
          (* centroid spread to choose split axis *)
          val centers = List.map (boxCenter o boundsOf) objs
          fun axisOf 0 (x,_,_) = x | axisOf 1 (_,y,_) = y | axisOf _ (_,_,z) = z
          fun spread ax =
            let val vs = List.map (axisOf ax) centers
                val lo = List.foldl Real.min (hd vs) (tl vs)
                val hi = List.foldl Real.max (hd vs) (tl vs)
            in hi - lo end
          val sx = spread 0 val sy = spread 1 val sz = spread 2
          val axis = if sx >= sy andalso sx >= sz then 0
                     else if sy >= sz then 1 else 2
          (* sort objects by center on the chosen axis (insertion sort) *)
          fun key o' = axisOf axis (boxCenter (boundsOf o'))
          fun ins (x, []) = [x]
            | ins (x, y :: ys) = if key x <= key y then x :: y :: ys else y :: ins (x, ys)
          val sorted = List.foldr ins [] objs
          val n = List.length sorted
          val half = n div 2
          fun take (0, _) = [] | take (_, []) = []
            | take (k, x :: xs) = x :: take (k-1, xs)
          fun drop (0, xs) = xs | drop (_, []) = []
            | drop (k, _ :: xs) = drop (k-1, xs)
          val leftObjs = take (half, sorted)
          val rightObjs = drop (half, sorted)
        in
          Node (totalBox, build leftObjs, build rightObjs)
        end

  fun traverse tree ray =
    let
      fun go (Leaf (b, obj)) acc =
            (case hitBox b ray of SOME _ => (#id obj) :: acc | NONE => acc)
        | go (Node (b, l, r)) acc =
            (case hitBox b ray of
                 NONE => acc
               | SOME _ => go r (go l acc))
    in
      List.rev (go tree [])
    end

  fun dist2 ((x0,y0,z0), (x1,y1,z1)) =
    let val dx = x1-x0 val dy = y1-y0 val dz = z1-z0
    in dx*dx + dy*dy + dz*dz end

  (* squared distance from a point to a box (0 if inside) *)
  fun boxDist2 ({ min = (lx,ly,lz), max = (hx,hy,hz) } : box) (px,py,pz) =
    let
      fun axis (v, lo, hi) =
        if v < lo then lo - v else if v > hi then v - hi else 0.0
      val dx = axis (px,lx,hx) val dy = axis (py,ly,hy) val dz = axis (pz,lz,hz)
    in dx*dx + dy*dy + dz*dz end

  fun nearest tree (p : vec3) =
    let
      (* best : (id * dist2) option ref-ish via accumulation *)
      fun go node best =
        case node of
            Leaf (_, obj) =>
              let val d = dist2 (boxCenter (boundsOf obj), p)
              in case best of
                     NONE => SOME (#id obj, d)
                   | SOME (_, bd) => if d < bd then SOME (#id obj, d) else best
              end
          | Node (b, l, r) =>
              (* prune: if the box can't beat current best, skip *)
              (case best of
                   SOME (_, bd) => if boxDist2 b p > bd then best
                                   else go r (go l best)
                 | NONE => go r (go l best))
    in
      case go tree NONE of SOME (id, _) => SOME id | NONE => NONE
    end
end
