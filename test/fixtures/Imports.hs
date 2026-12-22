-- | Uses of imported functions.
module Imports where

import Types

use :: Int -> Int
use n =
    impNone (A n n) + impInline (A n n) + impNoInline (A n n)
        + impOpaque (A n n)
