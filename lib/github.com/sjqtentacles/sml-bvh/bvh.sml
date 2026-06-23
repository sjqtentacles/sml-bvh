structure Bvh :> BVH =
struct
  type ray = { origin : real * real * real, dir : real * real * real }

  (* Ray vs axis-aligned bounding box by the slab method.  For each axis the
     ray enters/exits the slab [lo,hi] at parameters t1,t2; the box is hit when
     the intersection of the three [tmin,tmax] intervals is non-empty and
     reaches forward along the ray (tmax >= 0).  A ray parallel to a slab
     (direction component ~0) only hits if its origin already lies within that
     slab.  This correctly accounts for ray DIRECTION (a ray aimed away from
     the box misses even if it would hit when extended backwards). *)
  fun hitAABB (lo : real, hi : real) ({ origin = (ox,oy,oz), dir = (dx,dy,dz) } : ray) =
    let
      fun slab (org : real) (d : real) : (real * real) option =
        if Real.abs d < 1.0E~12 then
          if org < lo orelse org > hi then NONE
          else SOME (Real.negInf, Real.posInf)
        else
          let val ta = (lo - org) / d
              val tb = (hi - org) / d
          in SOME (Real.min (ta, tb), Real.max (ta, tb)) end
      fun meet (NONE, _) = NONE
        | meet (_, NONE) = NONE
        | meet (SOME (a0,a1), SOME (b0,b1)) =
            let val l = Real.max (a0, b0)
                val h = Real.min (a1, b1)
            in if l <= h then SOME (l, h) else NONE end
      val ix = slab ox dx
      val iy = slab oy dy
      val iz = slab oz dz
    in
      case meet (meet (ix, iy), iz) of
          NONE => false
        | SOME (tmin, tmax) => tmax >= 0.0
    end

  (* The canonical unit cube [-1,1] on each axis. *)
  fun hitCube ray = hitAABB (~1.0, 1.0) ray
end
