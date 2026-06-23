signature BVH =
sig
  type ray = { origin : real * real * real, dir : real * real * real }
  val hitCube : ray -> bool
end
