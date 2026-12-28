import Lean4Terria.OriginalWorldGenTerrain

/-!
# World-generation passes 014 "Wavy Caves" and 015 "Generate Ice Biome" of desktop Terraria 1.4.5.8

Hand transcription of the real CIL (`Terraria.exe` sha256 `d52c7ea7…03e0`):

* `WorldGen/<>c.<AddPasses>b__285_14` (token 0x06004029, pass 014 "Wavy Caves") and its private helper
  `WorldGen.WavyCaverer` (token 0x060013b1);
* `WorldGen/<>c.<AddPasses>b__285_15` (token 0x0600402a, pass 015 "Generate Ice Biome").

Every pass starts from `Main.rand = new UnifiedRandom(seed)` (`WorldGenerator.RunPass`); the caller passes that generator in.
Doubles are Lean `Float`. `conv.i4` of NaN is CPU dependent natively (arm64 0, x86_64 `Int32.MinValue`); the probe measures
it and it is the input `nanToInt`; `conv.i4` of an out-of-range value is a `Fault`.

## Wavy Caves

The pass body only runs for the "Don't Starve" seed (`WorldGen.dontStarveWorldGen`); for every other world it only checks
`Skyblock.denyAllGeneration` and returns. Its only world effect is `WorldGen.KillTile(x, y, false, false, false)` on every cell
of the carved columns (`WavyCaverer` always gets `type = -1`; the `PlaceTile` branch is unreachable from the pass and is not
transcribed). `KillTile` (clear the cell, then `SquareTileFrame` → `TileFrame` of the eight neighbours, which can in turn kill
unsupported tiles and draw from `genRand`) is **not** transcribed: it is the callee `Callees.killTile`, which returns the number
of `genRand` samples it consumed; the pass advances its generator by that many samples.

## Generate Ice Biome

Pure integer pass over `Main.tile` (wall 2 → 40, dirt/grass/corrupt grass/clay/sand → ice-biome snow 147, stone → ice 161) and
the `GenVars` arrays `snowMinX`/`snowMaxX` plus `snowTop`/`snowBottom`.
-/
namespace Lean4Terria.OriginalWorldGenWavyCavesGenerateIceBiome

open Lean4Terria.OriginalWorldGenPlan (UnifiedRandom)
open Lean4Terria.OriginalWorldGenTerrain (Fault Tile World convI4 nextMax nextRange)

/-! ## Helpers -/

/-- Lift an `Except Fault` computation into any monad that can fault. -/
def lift {m : Type → Type} [Monad m] [MonadExcept Fault m] {α : Type} (e : Except Fault α) : m α :=
  match e with
  | .ok a => pure a
  | .error f => throw f

/-- `conv.i4` of a double on the running CPU (`nanToInt` is what the CPU gives for NaN). -/
def conv (nanToInt : Int32) (v : Float) : Except Fault Int32 :=
  if v.isNaN then pure nanToInt else convI4 v

/-- `n` further `genRand` samples (`Next`, `Next(n)`, `NextDouble` all consume exactly one `InternalSample`). -/
def advance (r : UnifiedRandom) : Nat → UnifiedRandom
  | 0 => r
  | k + 1 => advance (r.next).2 k

/-- `Math.Min(double, double)` / `Math.Max(double, double)` for finite arguments. -/
def fmin (a b : Float) : Float := if a < b then a else b
def fmax (a b : Float) : Float := if a > b then a else b

/-! ## Pass 014 Wavy Caves -/

/-- The statics pass 014 reads. -/
structure WavyEnv where
  maxTilesX : Int32
  maxTilesY : Int32
  /-- `Main.worldSurface`. -/
  worldSurface : Float
  /-- `WorldGen.Skyblock.denyAllGeneration`. -/
  denyAll : Bool
  /-- `WorldGen.dontStarveWorldGen`. -/
  dontStarve : Bool
  /-- `Main.remixWorld`. -/
  remixWorld : Bool
  /-- `(int)double.NaN` on the running CPU. -/
  nanToInt : Int32
deriving Repr, Inhabited

/-- Everything outside this module that Wavy Caves uses. -/
structure Callees (m : Type → Type) where
  /-- `WorldGen.KillTile(x, y, false, false, false)`; returns how many `genRand` samples the call consumed. -/
  killTile : Int32 → Int32 → m Nat

/-- `WorldGen.InWorld(x, y, fluff)`. -/
def inWorld (e : WavyEnv) (x y fluff : Int32) : Bool :=
  !(x < fluff) && x < e.maxTilesX - fluff && !(y < fluff) && y < e.maxTilesY - fluff

/-- `WorldGen.WavyCaverer(x0, y0, amp, freq, steps, -1)`. -/
def wavyCaverer {m : Type → Type} [Monad m] [MonadExcept Fault m] (c : Callees m) (e : WavyEnv)
    (rng : UnifiedRandom) (x0 y0 : Int32) (amp freq : Float) (steps : Int32) : m UnifiedRandom := do
  let mut rng := rng
  let mut posX : Float := Float.ofInt x0.toInt
  let mut posY : Float := Float.ofInt y0.toInt
  let goLeft : Bool := x0 > e.maxTilesX / 2
  let (r1, rngA) ← lift (nextMax rng 2)
  rng := rngA
  let n2 : Int32 := 2 + r1
  let (r2, rngB) ← lift (nextMax rng 11)
  rng := rngB
  let n3 : Int32 := 15 + r2
  let (r3, rngC) ← lift (nextMax rng 2)
  rng := rngC
  let n4 : Int32 := 1 + r3
  let n5 : Int32 ← lift (conv e.nanToInt (Float.ceil (Float.ofInt n3.toInt / Float.ofInt n4.toInt)))
  let mut v6 : Float := 1.0
  let mut v7 : Float := 1.0
  let (d0, rngD) := rng.sample
  rng := rngD
  let n8 : Int32 ← lift (conv e.nanToInt (-1.0 + d0 * 3.0))
  let mut n9 : Int32 := n2
  let mut n10 : Int32 := 0
  for k in [0:steps.toInt.toNat] do
    let n11 : Int32 := Int32.ofNat k
    let inGrow : Bool := n11 < n5
    let inShrink : Bool := !(n11 < steps - n5)
    posX := posX + (if goLeft then -1.0 else 1.0)
    if !inGrow && !inShrink then
      n10 := n10 + 1
      let (da, rngE) := rng.sample
      rng := rngE
      v6 := fmin 2.0 (fmax 0.5 (v6 + (-0.5 + da) * 0.25))
      let (db, rngF) := rng.sample
      rng := rngF
      v7 := fmin 1.1 (fmax 0.9 (v7 + (-0.5 + db) * 0.02))
    let n14 : Float := Float.sin (Float.ofInt n10.toInt * 0.1 * v7 * freq) * v6 * amp
    posY := Float.ofInt y0.toInt + n14 + Float.ofInt (n10 * n8).toInt
    let n15 : Int32 := n9
    if inGrow then
      n9 := if n3 < n9 + n4 then n3 else n9 + n4
    else if inShrink then
      n9 := if n2 > n9 - n4 then n2 else n9 - n4
    posY := posY - Float.ofInt ((n15 + n9) / 4).toInt
    for j in [0:n9.toInt.toNat] do
      let px ← lift (conv e.nanToInt posX)
      let py0 ← lift (conv e.nanToInt posY)
      let py : Int32 := py0 + Int32.ofNat j
      if inWorld e px py 20 then
        let draws ← c.killTile px py
        rng := advance rng draws
  return rng

/-- Pass 014 "Wavy Caves"; returns the generator after the pass. -/
def wavyCaves {m : Type → Type} [Monad m] [MonadExcept Fault m] (c : Callees m) (e : WavyEnv)
    (rng : UnifiedRandom) : m UnifiedRandom := do
  if e.denyAll then return rng
  if !e.dontStarve then return rng
  let mut rng := rng
  let mut f0 : Float := Float.ofInt e.maxTilesX.toInt / 4200.0
  f0 := f0 * f0
  let mut num1 : Int32 ← lift (conv e.nanToInt (35.0 * f0))
  if e.remixWorld then num1 := num1 / 3
  let mut num2 : Int32 := 0
  let num3 : Int32 := 80
  for i in [0:num1.toInt.toNat] do
    let i32 : Int32 := Int32.ofNat i
    let f5 : Float := Float.ofInt i32.toInt / Float.ofInt (num1 - 1).toInt
    let sur ← lift (conv e.nanToInt e.worldSurface)
    let lo : Int32 := sur + 100
    let hi : Int32 := (e.maxTilesY - 200) - 100
    let (v6a, rngA) ← lift (nextRange rng lo hi)
    rng := rngA
    let mut n6 := v6a
    let mut t : Int32 := 0
    let mut go := true
    while go do
      let diff := n6 - num2
      let ad : Int32 := if diff < 0 then 0 - diff else diff
      if ad < num3 then
        t := t + 1
        if t > 100 then
          go := false
        else
          let (v, rngB) ← lift (nextRange rng lo hi)
          rng := rngB
          n6 := v
      else
        go := false
    num2 := n6
    let n8 : Int32 := 80
    let n9 : Int32 ← lift (conv e.nanToInt (Float.ofInt (e.maxTilesX - n8 * 2).toInt * f5))
    let x0 := n8 + n9
    let (ra, rngC) ← lift (nextRange rng 3 6)
    rng := rngC
    let amp : Float := Float.ofInt (12 + ra).toInt
    let (dd, rngD) := rng.sample
    rng := rngD
    let freq : Float := 0.25 + dd
    let (steps, rngE) ← lift (nextRange rng 300 500)
    rng := rngE
    rng ← wavyCaverer c e rng x0 n6 amp freq steps
  return rng

/-! ## Pass 015 Generate Ice Biome -/

/-- The statics pass 015 reads. -/
structure IceEnv where
  maxTilesY : Int32
  worldSurface : Float
  /-- `GenVars.lavaLine`. -/
  lavaLine : Int32
  snowOriginLeft : Int32
  snowOriginRight : Int32
  /-- `GenVars.CurrentDungeonGenVars.dungeonSide` and `DungeonSide.Right`. -/
  dungeonSide : Int32
  dungeonSideRight : Int32
  denyAll : Bool
  /-- `WorldGen.remixWorldGen`. -/
  remixWorldGen : Bool
  nanToInt : Int32
deriving Repr, Inhabited

/-- The `GenVars` values the pass writes (and reads back: `snowBottom` is compared before it is raised). -/
structure IceVars where
  snowTop : Int32
  snowBottom : Int32
  snowMinX : Array Int32
  snowMaxX : Array Int32
deriving Repr, Inhabited

/-- The ice-biome conversion of one cell: wall 2 → 40; types 0/2/23/40/53 → 147, type 1 → 161. -/
def iceCell (t : Tile) : Tile :=
  let t := if t.wall == 2 then { t with wall := 40 } else t
  let ty := t.type
  if ty == 0 || ty == 2 || ty == 23 || ty == 40 || ty == 53 then { t with type := 147 }
  else if ty == 1 then { t with type := 161 }
  else t

def getI (name : String) (a : Array Int32) (i : Int32) : Except Fault Int32 :=
  if i < 0 || i.toInt ≥ a.size then .error (.indexOutOfRange name s!"{i}") else .ok a[i.toInt.toNat]!

def setI (name : String) (a : Array Int32) (i v : Int32) : Except Fault (Array Int32) :=
  if i < 0 || i.toInt ≥ a.size then .error (.indexOutOfRange name s!"{i}") else .ok (a.set! i.toInt.toNat v)

/-- Pass 015 "Generate Ice Biome": the new world, `GenVars` values and generator. -/
def generateIceBiome (e : IceEnv) (world : World) (rng : UnifiedRandom) (gv : IceVars) :
    Except Fault (World × UnifiedRandom × IceVars) := do
  if e.denyAll then return (world, rng, gv)
  let mut world := world
  let mut rng := rng
  let mut snowMinX := gv.snowMinX
  let mut snowMaxX := gv.snowMaxX
  let mut snowBottom := gv.snowBottom
  let snowTop ← conv e.nanToInt e.worldSurface
  let (r0, rngA) ← nextRange rng 160 200
  rng := rngA
  let mut num0 : Int32 := e.lavaLine - r0
  let mut num1 : Int32 := e.lavaLine
  if e.remixWorldGen then
    num1 := e.maxTilesY - 250
    let (r1, rngB) ← nextRange rng 160 200
    rng := rngB
    num0 := num1 - r1
  let mut num2 : Int32 := e.snowOriginLeft
  let mut num3 : Int32 := e.snowOriginRight
  let mut num4 : Int32 := 10
  let lim : Int := (num1 - 140).toInt
  let count : Nat := if lim < 0 then 0 else lim.toNat + 1
  for k in [0:count] do
    let i : Int32 := Int32.ofNat k
    let (a, rngC) ← nextRange rng (-4) 4
    rng := rngC
    num2 := num2 + a
    let (b, rngD) ← nextRange rng (-3) 5
    rng := rngD
    num3 := num3 + b
    if i > 0 then
      num2 := (num2 + (← getI "GenVars.snowMinX" snowMinX (i - 1))) / 2
      num3 := (num3 + (← getI "GenVars.snowMaxX" snowMaxX (i - 1))) / 2
    if e.dungeonSide < e.dungeonSideRight then
      let (z, rngE) ← nextMax rng 4
      rng := rngE
      if z == 0 then
        num2 := num2 - 1
        num3 := num3 - 1
    else
      let (z, rngE) ← nextMax rng 4
      rng := rngE
      if z == 0 then
        num2 := num2 + 1
        num3 := num3 + 1
    snowMinX ← setI "GenVars.snowMinX" snowMinX i num2
    snowMaxX ← setI "GenVars.snowMaxX" snowMaxX i num3
    let mut j := num2
    while j < num3 do
      if i < num0 then
        world ← world.modify j i iceCell
      else
        let (c1, rngF) ← nextRange rng (-3) 4
        rng := rngF
        num4 := num4 + c1
        let (z1, rngG) ← nextMax rng 3
        rng := rngG
        if z1 == 0 then
          let (c2, rngH) ← nextRange rng (-4) 5
          rng := rngH
          num4 := num4 + c2
          let (z2, rngI) ← nextMax rng 3
          rng := rngI
          if z2 == 0 then
            let (c3, rngJ) ← nextRange rng (-6) 7
            rng := rngJ
            num4 := num4 + c3
        if num4 < 0 then
          let (c4, rngK) ← nextMax rng 3
          rng := rngK
          num4 := c4
        else if num4 > 50 then
          let (c5, rngL) ← nextMax rng 3
          rng := rngL
          num4 := 50 - c5
        let mut y := i
        while y < i + num4 do
          world ← world.modify j y iceCell
          y := y + 1
      j := j + 1
    if snowBottom < i then snowBottom := i
  return (world, rng, { snowTop, snowBottom, snowMinX, snowMaxX })

end Lean4Terria.OriginalWorldGenWavyCavesGenerateIceBiome
