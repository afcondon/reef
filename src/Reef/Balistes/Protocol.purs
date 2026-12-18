-- | `Reef.Balistes.Protocol` — the wire format for a Balistes rhythm pushed to the
-- | rig: the frontend projects its pattern onto a `FixedPattern` and encodes it to
-- | JSON; the BEAM `reef_balistes_voice` decodes it and evals `renderFixed` per step.
-- | `FixedPattern` is wire-flat (cells carry condX/condY, not a `TrigCond`), so
-- | simple-json's generic `writeJSON`/`readJSON` cover it with no hand-written codec,
-- | the same encode/decode compiling to the JS frontend and the BEAM (where
-- | readJSON defers to `jsx`).
module Reef.Balistes.Protocol
  ( encodeFixed
  , decodeFixed
  ) where

import Data.Either (Either)
import Foreign (MultipleErrors)
import Reef.Balistes.Fixed (FixedPattern)
import Simple.JSON (readJSON, writeJSON)

encodeFixed :: FixedPattern -> String
encodeFixed = writeJSON

decodeFixed :: String -> Either MultipleErrors FixedPattern
decodeFixed = readJSON
