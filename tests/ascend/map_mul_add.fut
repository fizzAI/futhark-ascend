-- ==
-- input { [1.0f32, 2.0f32, 3.0f32] }
-- output { [3.0f32, 6.0f32, 11.0f32] }

def main (x: []f32) : []f32 = map (\v -> v * v + 2.0) x
