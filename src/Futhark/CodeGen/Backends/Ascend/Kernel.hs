-- | Ascend kernel code generation.
module Futhark.CodeGen.Backends.Ascend.Kernel
  ( KernelPlan (..),
    KernelStrategy (..),
    compileKernel,
    renderDeviceFunction,
    launchWrapperPrototype,
    wrapperName,
    deviceFunName,
  )
where

import Data.Set qualified as S
import Data.Text qualified as T
import Futhark.CodeGen.Backends.Ascend.Kernel.Common
import Futhark.CodeGen.Backends.Ascend.Kernel.Scalar
import Futhark.CodeGen.Backends.Ascend.Kernel.Vector
import Futhark.CodeGen.ImpCode.Ascend qualified as Ascend
import Language.Futhark.Core (Name)

-- | How a kernel is executed on the NPU.
data KernelStrategy
  = -- | Process whole tiles on all available Vector cores.
    VectorStrategy
      { strategyUBBytesPerElem :: Int,
        strategyTileAlign :: Int
      }
  | -- | Execute the kernel sequentially on one Vector core.
    ScalarStrategy
  deriving (Eq, Show)

-- | A checked kernel, ready for host code generation.
data KernelPlan = KernelPlan
  { planStrategy :: KernelStrategy,
    planSource :: T.Text,
    planFailures :: [(Int, Ascend.KernelFailure)]
  }

compileKernel :: S.Set Name -> Int -> Ascend.Kernel -> KernelPlan
compileKernel deviceFuns base kernel =
  checkKernelTypes kernel `seq`
    case planVectorKernel kernel of
      Right vp ->
        KernelPlan
          { planStrategy =
              VectorStrategy
                { strategyUBBytesPerElem = vectorUBBytesPerElem vp,
                  strategyTileAlign = 32
                },
            planSource = renderVectorKernel kernel vp,
            planFailures = []
          }
      Left _ ->
        let (source, failures) = renderScalarKernel deviceFuns base kernel
         in KernelPlan
              { planStrategy = ScalarStrategy,
                planSource = source,
                planFailures = failures
              }
