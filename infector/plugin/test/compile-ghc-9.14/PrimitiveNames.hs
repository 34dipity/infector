{-# LANGUAGE OverloadedStrings #-}

-- | The names of primitives in the simplified Core that GHC 9.14 prints, which @ghc-internal@ defines.
module PrimitiveNames (primitiveDuplication, stringDecoding) where

import Data.Text (Text)

-- | The primitive that keeps two threads from evaluating one thunk, which @unsafePerformIO@ calls.
primitiveDuplication :: Text
primitiveDuplication = "GHC.Internal.Prim.noDuplicate#"

-- | The primitive that decodes a string literal.
stringDecoding :: Text
stringDecoding = "GHC.Internal.CString.unpackCString#"
