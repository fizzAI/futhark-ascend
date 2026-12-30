-- | @futhark ascend@
module Futhark.CLI.Ascend (main) where

import Futhark.Actions (compileAscendAction)
import Futhark.Compiler.CLI
import Futhark.Passes (ascendMemPipeline)

-- | Run @futhark ascend@.
main :: String -> [String] -> IO ()
main = compilerMain
  ()
  []
  "Compile to Ascend"
  "Generate C host code and Ascend C kernel code for Atlas A2/A3."
  ascendMemPipeline
  $ \fcfg () mode outpath prog ->
    actionProcedure (compileAscendAction fcfg mode outpath) prog
