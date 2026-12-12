-- | **An envelope, played through**: the value of a Selene envelope slot
-- | (`Reef.Selene.Model.EnvSlot`) at a moment of one note. For the Geode
-- | synths' modulation in Cenote (docs/kb/plans/cenote.md), which plays an
-- | envelope where the FH-2 would.
-- |
-- | `EnvSlot` is the FH-2's own envelope setting, and the FH-2's firmware
-- | plays it; nothing else in the ecosystem did until this. So what is
-- | followed exactly is what the slot's fields say:
-- |
-- | * a stage's time is its value / 127 of the time range's full scale
-- |   (`timeRangeMs`, the firmware's eight buckets);
-- | * `depth` and `velDepth` are attenuverters centred on 64: depth 64
-- |   moves nothing, below 64 inverts; velocity 127 plays the full depth,
-- |   and velocity 1 plays `1 - (velDepth - 64) / 63` of it;
-- | * `sustain` is a level (/ 127), held while the gate is;
-- | * the release starts from wherever the envelope is when the gate ends,
-- |   so a short note released mid-attack falls from where it got to.
-- |
-- | What is a CHOICE, not the FH-2's measured curve: the three shapes. 64 is
-- | a straight line; further from 64 bends a stage as a power curve, below
-- | 64 fast-then-slow and above slow-then-fast, up to a power of 8 either
-- | way at 0 and 127. Holding these to the hardware (fh2-measure can capture
-- | an FH-2 envelope) is open.
module Reef.Selene.Envelope
  ( Strike
  , envAt
  , envEndMs
  , timeRangeMs
  , shaped
  ) where

import Prelude

import Data.Array ((!!))
import Data.Int (toNumber)
import Data.Maybe (fromMaybe)
import Reef.Numeric (pow)
import Reef.Selene.Model (EnvSlot)

-- | One note's part in its envelope: its velocity (1..127), how long its
-- | gate holds, ms, and a random draw in -1..1 for `randomDepth` (the caller
-- | draws it, once a note, so this stays pure).
type Strike = { velocity :: Int, gateMs :: Number, random :: Number }

-- | The firmware's eight time ranges, in ms of full scale (127).
timeRangeMs :: Int -> Number
timeRangeMs n = fromMaybe 1000.0 ([ 200.0, 500.0, 1000.0, 2000.0, 5000.0, 10000.0, 20000.0, 50000.0 ] !! n)

stageMs :: EnvSlot -> Int -> Number
stageMs sl v = toNumber v / 127.0 * timeRangeMs sl.timeRange

-- | A stage's progress 0..1 bent by its shape: 64 straight; below 64 a
-- | power under 1 (fast then slow), above it a power over 1.
shaped :: Int -> Number -> Number
shaped shape u = pow (clamp01 u) (pow 8.0 ((toNumber shape - 64.0) / 63.0))

-- | The envelope's level, before depth: 0 at rest, 1 at its peak.
levelAt :: EnvSlot -> Number -> Number -> Number
levelAt sl gateMs t = go unit
  where
  go _
    | t < 0.0 = 0.0
    | t < gateMs = held t
    | otherwise =
        let from = held gateMs
            r = stageMs sl sl.release
        in if r <= 0.0 then 0.0 else from * (1.0 - shaped sl.releaseShape ((t - gateMs) / r))
  a = stageMs sl sl.attack
  d = stageMs sl sl.decay
  sus = toNumber sl.sustain / 127.0
  held x
    | x < a = shaped sl.attackShape (x / a)
    | x < a + d = 1.0 - (1.0 - sus) * shaped sl.decayShape ((x - a) / d)
    | otherwise = sus

-- | The envelope's value at `t` ms after its note began, in -1..1: its level
-- | through depth, velocity and the note's random draw.
envAt :: EnvSlot -> Strike -> Number -> Number
envAt sl strike t = clampUnit (amount * levelAt sl strike.gateMs t)
  where
  depth = (toNumber sl.depth - 64.0) / 63.0
  velK = (toNumber sl.velDepth - 64.0) / 63.0
  v = toNumber (clamp 1 127 strike.velocity)
  velScale = 1.0 - velK * (127.0 - v) / 126.0
  rnd = 1.0 + toNumber sl.randomDepth / 127.0 * strike.random
  amount = depth * velScale * rnd

-- | When the envelope is over, ms after its note began: the gate and the
-- | release. Past it the value is 0, so nothing needs scheduling.
envEndMs :: EnvSlot -> Strike -> Number
envEndMs sl strike = strike.gateMs + stageMs sl sl.release

clamp01 :: Number -> Number
clamp01 = clamp 0.0 1.0

clampUnit :: Number -> Number
clampUnit = clamp (-1.0) 1.0
