-- | Imperative code with Ascend kernel launches.
module Futhark.CodeGen.ImpCode.Ascend
  ( Program (..),
    HostOp (..),
    Kernel (..),
    KernelArg (..),
    KernelFailure (..),
    KernelKind (..),
    KernelOp (..),
    module Futhark.CodeGen.ImpCode,
    module Futhark.IR.GPU.Sizes,
  )
where

import Futhark.CodeGen.ImpCode
import Futhark.CodeGen.ImpCode.GPU (Bookkeeping (..))
import Futhark.IR.GPU.Sizes
import Futhark.Util.Pretty

-- | A program calling Ascend kernels.
data Program = Program
  { ascendKernels :: [(Name, Kernel)],
    ascendHost :: Definitions HostOp
  }
  deriving (Show)

-- | One entry in the ordered list of arguments passed to a kernel.
-- The same list drives the generated kernel signature and the host
-- side launch call.
data KernelArg
  = ScalarKArg VName PrimType
  | MemKArg VName Space
  deriving (Eq, Ord, Show)

-- | Operations that may occur in a kernel body.  The current subset
-- only needs ordinary imperative statements (reads, writes, and
-- scalar expressions), so there are no extra operations yet.
data KernelOp = KernelOp
  deriving (Eq, Ord, Show)

-- | Information about a possible runtime failure in a kernel.
data KernelFailure = KernelFailure
  { kernelFailureError :: ErrorMsg Exp,
    kernelFailureBacktrace :: String
  }
  deriving (Show)

-- | How the kernel body is executed.
data KernelKind
  = -- | The body is executed once for each logical element.
    ElementKernel
  | -- | The body contains its own loops and is executed once.
    BatchKernel
  deriving (Eq, Ord, Show)

-- | A logical kernel.  For an 'ElementKernel' the body is generated for
-- a single logical element; for a 'BatchKernel' the body is executed
-- once and contains all loops itself.
data Kernel = Kernel
  { kernelName :: Name,
    kernelKind :: KernelKind,
    -- | Number of logical elements, as an expression over host
    -- variables.
    kernelElements :: TExp Int64,
    -- | The variable holding the flat logical index inside the body.
    kernelFlat :: VName,
    -- | Captured arguments, in launch order.
    kernelArgs :: [KernelArg],
    kernelFailures :: [KernelFailure],
    kernelBody :: Code KernelOp
  }
  deriving (Show)

-- | Host-level operations.
data HostOp
  = LaunchKernel Kernel
  | GetSize VName Name SizeClass
  | CmpSizeLe VName Name SizeClass Exp
  | GetSizeMax VName SizeClass
  | GetBookkeeping VName Bookkeeping
  deriving (Show)

instance Pretty KernelKind where
  pretty ElementKernel = "element"
  pretty BatchKernel = "batch"

instance Pretty Program where
  pretty (Program kernels host) =
    "kernels"
      <+> nestedBlock (stack $ map (pretty . snd) kernels)
      </> pretty host

instance Pretty KernelOp where
  pretty KernelOp = "kernel_op"

instance Pretty KernelArg where
  pretty (ScalarKArg v pt) = pretty pt <+> pretty v
  pretty (MemKArg v sp) = "mem" <> pretty sp <+> pretty v

instance Pretty Kernel where
  pretty kernel =
    "ascend_kernel"
      <+> pretty (kernelName kernel)
      <+> braces
        ( "kind"
            <+> pretty (kernelKind kernel)
            </> "n"
            <+> braces (pretty (kernelElements kernel))
            </> "flat"
            <+> pretty (kernelFlat kernel)
            </> "args"
            <+> braces (stack $ map pretty (kernelArgs kernel))
            </> "body"
            <+> braces (pretty (kernelBody kernel))
        )

instance Pretty HostOp where
  pretty (LaunchKernel kernel) = pretty kernel
  pretty (GetSize dest key size_class) =
    pretty dest
      <+> "<-"
      <+> "get_size"
      <> parens (commasep [pretty key, pretty size_class])
  pretty (CmpSizeLe dest key size_class x) =
    pretty dest
      <+> "<-"
      <+> "cmp_size"
      <> parens (commasep [pretty key, pretty size_class])
        <+> "<="
        <+> pretty x
  pretty (GetSizeMax dest size_class) =
    pretty dest <+> "<-" <+> "get_size_max" <> parens (pretty size_class)
  pretty (GetBookkeeping dest b) =
    pretty dest <+> "<-" <+> pretty (show b)

instance FreeIn KernelOp where
  freeIn' KernelOp = mempty

instance FreeIn KernelArg where
  freeIn' (ScalarKArg v _) = freeIn' v
  freeIn' (MemKArg v _) = freeIn' v

instance FreeIn Kernel where
  freeIn' kernel =
    freeIn' (kernelBody kernel) <> freeIn' (kernelElements kernel)

instance FreeIn HostOp where
  freeIn' (LaunchKernel kernel) = freeIn' kernel
  freeIn' (GetSize dest _ _) = freeIn' dest
  freeIn' (CmpSizeLe dest _ _ x) = freeIn' dest <> freeIn' x
  freeIn' (GetSizeMax dest _) = freeIn' dest
  freeIn' (GetBookkeeping dest _) = freeIn' dest
