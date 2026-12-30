-- ==
-- input { [1.0f32, 2.0f32, 3.0f32] }
-- output { [0.0f32, -1.0f32, -2.0f32] }

def main (x: []f32) : []f32 = map (\v -> 1.0 - v) x
