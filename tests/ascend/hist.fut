-- ==
-- input { [1i32, 1i32, 3i32] }
-- output { [0i32, 2i32, 0i32, 1i32] }

def main (is: []i32) : []i32 =
  let vals = map (\_ -> 1i32) is
  in reduce_by_index (replicate 4 0i32) (+) 0 (map i64.i32 is) vals
