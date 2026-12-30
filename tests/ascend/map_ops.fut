-- ==
-- input { 2.0f32 [1.0f32, 2.0f32, 3.0f32] [4.0f32, 5.0f32, 6.0f32] }
-- output { [6.0f32, 9.0f32, 12.0f32] }
-- input { 2.0f32 empty([0]f32) empty([0]f32) }
-- output { empty([0]f32) }
-- input { -1.0f32 [1.0f32, 2.0f32, 3.0f32] [10.0f32, 20.0f32, 30.0f32] }
-- output { [9.0f32, 18.0f32, 27.0f32] }

def main (a: f32) (x: []f32) (y: []f32) : []f32 =
  map2 (\u v -> v + u * a) x y
