module Test.Envelope (envelopeTests) where

import Prelude

import Data.Number (abs)
import Effect (Effect)
import Effect.Console (log)
import Reef.Selene.Envelope (envAt, envEndMs, shaped)
import Reef.Selene.Model (EnvSlot, defaultEnvSlot)
import Test.Assert (assertTrue')

near :: Number -> Number -> Boolean
near a b = abs (a - b) < 1.0e-9

-- | Attack, decay and release each a full 127 in the 200 ms range (so 200 ms
-- | each), sustain half, full depth, straight lines, velocity doing nothing.
plain :: EnvSlot
plain = defaultEnvSlot { attack = 127, decay = 127, release = 127, sustain = 127, timeRange = 0, velDepth = 64 }

loud :: { velocity :: Int, gateMs :: Number, random :: Number }
loud = { velocity: 127, gateMs: 1000.0, random: 0.0 }

envelopeTests :: Effect Unit
envelopeTests = do
  log "Selene envelope (envAt)"
  let half = plain { sustain = 0 }
  assertTrue' "rest before the note" (near (envAt plain loud (-5.0)) 0.0)
  assertTrue' "straight attack: halfway up at half its time" (near (envAt half loud 100.0) 0.5)
  assertTrue' "peak at the end of the attack" (near (envAt half loud 200.0) 1.0)
  assertTrue' "straight decay to sustain 0: halfway down at half its time" (near (envAt half loud 300.0) 0.5)
  let susHalf = plain { sustain = 64 }
  assertTrue' "sustain is a level, held while the gate is" (near (envAt susHalf loud 900.0) (64.0 / 127.0))
  assertTrue' "release from sustain: halfway at half its time" (near (envAt susHalf loud 1100.0) (32.0 / 127.0))
  assertTrue' "over after gate and release" (near (envAt susHalf loud 1200.0) 0.0 && near (envEndMs susHalf loud) 1200.0)
  assertTrue' "a short gate releases from where the attack got to"
    (near (envAt plain (loud { gateMs = 100.0 }) 200.0) 0.25)
  assertTrue' "the time range scales every stage (500 ms range)"
    (near (envAt (half { timeRange = 1 }) loud 250.0) 0.5)
  assertTrue' "depth 64 moves nothing" (near (envAt (plain { depth = 64 }) loud 200.0) 0.0)
  assertTrue' "depth 1 inverts, full" (near (envAt (half { depth = 1 }) loud 200.0) (-1.0))
  assertTrue' "velocity 127 plays full depth whatever velDepth" (near (envAt (half { velDepth = 127 }) loud 200.0) 1.0)
  assertTrue' "velDepth 127: velocity 1 plays nothing" (near (envAt (half { velDepth = 127 }) (loud { velocity = 1 }) 200.0) 0.0)
  assertTrue' "shape 64 is straight" (near (shaped 64 0.25) 0.25)
  assertTrue' "shape below 64 is fast then slow" (shaped 0 0.25 > 0.25)
  assertTrue' "shape above 64 is slow then fast" (shaped 127 0.25 < 0.25)
  assertTrue' "random draw scales by randomDepth"
    (near (envAt (half { randomDepth = 127, depth = 95 }) (loud { random = 1.0 }) 200.0) (2.0 * 31.0 / 63.0))
