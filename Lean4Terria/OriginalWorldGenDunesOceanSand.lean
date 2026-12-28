import Lean4Terria.OriginalWorldGenTerrain

/-!
# World-generation passes 001 "Dunes" and 002 "Ocean Sand" of desktop Terraria 1.4.5.8

Hand transcription of the real CIL (`Terraria.exe` sha256 `d52c7ea7…03e0`):

* `WorldGen/<>c.<AddPasses>b__285_1` (token 0x0600401c, pass 001 "Dunes");
* `WorldGen/<>c.<AddPasses>b__285_2` (token 0x0600401d, pass 002 "Ocean Sand");
* what pass 001 calls: `WorldGen.RandomWorldPoint` 0x060011c0, `DunesBiome.Place` 0x06003861 / `PlaceSingle` / `PlaceHill` /
  `PlaceCurvedLine`, `DunesDescription.CreateFromPlacement`, `SurfaceMap.FromArea`, `StructureMap.AddStructure`,
  `WorldGenRange.GetRandom` / `ScaleValue`, `Tile.ClearEverything`, `Tile.ResetToType`, `Utils.ToPoint(Vector2D)`.

Every pass starts from `Main.rand = new UnifiedRandom(seed)` (`WorldGenerator.RunPass`); the caller passes that generator in
`State.rng`. Doubles are Lean `Float`. `conv.i4` of NaN is CPU dependent natively (arm64 0, x86_64 `Int32.MinValue`); the probe
measures it and it is the input `Env.nanToInt`; `conv.i4` of an out-of-range value is a `Fault`.

Callee: `DungeonCrawler.SetupDungeonGenVarVariables` is not transcribed. It draws from `genRand` and writes only dungeon
variables (no tile): the callee returns the generator after the call.
-/
namespace Lean4Terria.OriginalWorldGenDunesOceanSand

open Lean4Terria.OriginalWorldGenPlan (UnifiedRandom)
open Lean4Terria.OriginalWorldGenTerrain (Fault Tile World convI4 nextMax nextRange flag)

abbrev M := Except Fault

/-- `Microsoft.Xna.Framework.Rectangle`. -/
structure Rect where
  x : Int32
  y : Int32
  w : Int32
  h : Int32
deriving Repr, BEq, Inhabited

/-- `WorldGenRange` (`ScaleWith` is the `ScalingMode` value). -/
structure GenRange where
  min : Int32
  max : Int32
  scaleWith : Int32
deriving Repr, Inhabited

/-- The statics the passes read. -/
structure Env where
  maxTilesX : Int32
  maxTilesY : Int32
  worldSurface : Float
  rockLayer : Float
  jungleOriginX : Int32
  snowOriginLeft : Int32
  snowOriginRight : Int32
  leftBeachEnd : Int32
  rightBeachStart : Int32
  /-- `Skyblock.denyAllGeneration`, `SecretSeed.noSurface/dualDungeons/surfaceIsDesert`, `WorldGen.drunkWorldGen`. -/
  denyAll : Bool
  noSurface : Bool
  dualDungeons : Bool
  surfaceIsDesert : Bool
  drunk : Bool
  /-- `(int)double.NaN` on the running CPU. -/
  nanToInt : Int32
deriving Repr, Inhabited

/-- The Dunes configuration (`Count`, `ChanceOfPyramid`, `DunesBiome._singleDunesWidth/_heightScale`). -/
structure Config where
  count : GenRange
  chanceOfPyramid : Float
  singleDunesWidth : GenRange
  heightScale : Float
deriving Repr, Inhabited

/-- `GenVars.numPyr`, `PyrX`, `PyrY`. -/
structure Pyr where
  num : Int32
  x : Array Int32
  y : Array Int32
deriving Repr, Inhabited

structure State where
  world : World
  rng : UnifiedRandom
  pyr : Pyr
  /-- `GenVars.structures._structures`. -/
  structures : Array Rect

structure Callees where
  /-- `DungeonCrawler.SetupDungeonGenVarVariables(GenVars.CurrentDungeonGenVars, genRand)`; the argument is
  `GenVars.CurrentDungeon` during the call. -/
  setupDungeonGenVarVariables : Int32 → UnifiedRandom → M UnifiedRandom

/-! ## Small helpers -/

/-- `conv.i4` of a double on the running CPU. -/
def conv (e : Env) (v : Float) : M Int32 := if v.isNaN then pure e.nanToInt else convI4 v

def draw (s : State) (n : Int32) : M (Int32 × State) := do
  let (v, r) ← nextMax s.rng n
  pure (v, { s with rng := r })

def drawR (s : State) (lo hi : Int32) : M (Int32 × State) := do
  let (v, r) ← nextRange s.rng lo hi
  pure (v, { s with rng := r })

/-- `UnifiedRandom.NextDouble()`. -/
def drawD (s : State) : Float × State :=
  let (v, r) := s.rng.sample
  (v, { s with rng := r })

/-- `Math.Abs(int)`. -/
def abs32 (v : Int32) : M Int32 :=
  if v == -2147483648 then .error (.callee "Math.Abs" "overflow") else pure (if v < 0 then -v else v)

def toI16 (v : Int32) : Int32 := Int32.ofInt (Int16.ofInt v.toInt).toInt

def count (lo hi : Int32) : Nat := (hi.toInt - lo.toInt).toNat

/-! ## Tiles -/

def clearEverything : Tile := Tile.empty

/-- `Tile.ResetToType(type)`. -/
def resetToType (t : Tile) (type : UInt16) : Tile :=
  { t with liquid := 0, sTileHeader := 32, bTileHeader := 0, bTileHeader2 := 0, bTileHeader3 := 0,
           frameX := 0, frameY := 0, type := type }

def setPyr (p : Pyr) (x y : Int32) : M Pyr := do
  let i := p.num
  if i < 0 || i.toInt ≥ p.x.size || i.toInt ≥ p.y.size then throw (.indexOutOfRange "GenVars.PyrX" s!"{i}")
  pure { num := i + 1, x := p.x.set! i.toInt.toNat x, y := p.y.set! i.toInt.toNat y }

/-! ## `WorldGenRange` -/

def scaleValue (e : Env) (g : GenRange) (v : Int32) : M Int32 :=
  let scale : Float :=
    if g.scaleWith == 1 then Float.ofInt (e.maxTilesX * e.maxTilesY).toInt / 5040000
    else if g.scaleWith == 2 then Float.ofInt e.maxTilesX.toInt / 4200
    else 1
  conv e (scale * Float.ofInt v.toInt)

/-- `WorldGenRange.GetRandom(genRand)`. -/
def getRandom (e : Env) (g : GenRange) (s : State) : M (Int32 × State) := do
  let lo ← scaleValue e g g.min
  let hi ← scaleValue e g g.max
  drawR s lo (hi + 1)

/-! ## The dunes -/

structure Desc where
  area : Rect
  surfX : Int32
  surf : Array Int32
  /-- `WindDirection` (0 / 1). -/
  wind : Int32

/-- `SurfaceMap.get_Item`. -/
def surfAt (d : Desc) (i : Int32) : M Int32 :=
  let k := i.toInt - d.surfX.toInt
  if k < 0 || k ≥ d.surf.size then .error (.indexOutOfRange "SurfaceMap._heights" s!"{k}") else pure d.surf[k.toNat]!

/-- `SurfaceMap.FromArea(x0, width)`: the heights (as `short`). -/
def fromArea (e : Env) (clouds : Array Bool) (w : World) (x0 width : Int32) : M (Array Int32) := do
  let half := e.maxTilesY / 2
  let mut hs : Array Int32 := #[]
  for dx in [0:width.toInt.toNat] do
    let x := x0 + Int32.ofNat dx
    let mut seen := false
    let mut res : Int32 := 0
    for k in [0:half.toInt.toNat] do
      let y : Int32 := 50 + Int32.ofNat k
      let t ← w.get x y
      if t.active then
        if ← flag "Clouds" clouds t.type.toNat then seen := false
        else if !seen then
          res := y
          seen := true
      if !seen then res := half + 50
    hs := hs.push (toI16 res)
  pure hs

/-- `DunesDescription.CreateFromPlacement(center, width, height)` (draws the wind direction last). -/
def createFromPlacement (e : Env) (clouds : Array Bool) (s : State) (px py w h : Int32) : M (Desc × State) := do
  let area : Rect := ⟨px - w / 2, py - h / 2, w, h⟩
  let surf ← fromArea e clouds s.world (area.x - 20) (w + 40)
  let (b, s) ← draw s 2
  pure ({ area, surfX := area.x - 20, surf, wind := if b == 0 then 0 else 1 }, s)

/-- `ReLogic.Utilities.Vector2D.Lerp` per component. -/
def lerpD (a b t : Float) : Float := a + (b - a) * t

/-- `DunesBiome.PlaceCurvedLine(a, b, offset, desc)`. -/
def placeCurvedLine (e : Env) (s : State) (d : Desc) (a b off : Int32 × Int32) : M State := do
  let c : Int32 × Int32 := ((a.1 + b.1) / 2 + off.1, (a.2 + b.2) / 2 + off.2)
  let v1 : Float × Float := (Float.ofInt a.1.toInt, Float.ofInt a.2.toInt)
  let v2 : Float × Float := (Float.ofInt b.1.toInt, Float.ofInt b.2.toInt)
  let v3 : Float × Float := (Float.ofInt c.1.toInt, Float.ofInt c.2.toInt)
  let step : Float := 0.5 / (v2.1 - v1.1)
  let lerp (p q : Float × Float) (t : Float) : Float × Float := (lerpD p.1 q.1 t, lerpD p.2 q.2 t)
  let centerX : Int32 := d.area.x + d.area.w / 2
  let mut s := s
  let mut t : Float := 0
  let mut last : Int32 × Int32 := (-1, -1)
  let mut done := false
  for _ in [0:10000000] do
    if !(t ≤ 1) then
      done := true
      break
    let q := lerp (lerp v1 v3 t) (lerp v3 v2 t) t
    let pt : Int32 × Int32 := (← conv e q.1, ← conv e q.2)
    if !(pt.1 == last.1 && pt.2 == last.2) then
      last := pt
      let dx ← abs32 (pt.1 - centerX)
      let v9 : Int32 := d.area.w / 2 - dx
      let top : Int32 := (← surfAt d pt.1) + (← conv e (Float.sqrt (Float.ofInt v9.toInt) * 3))
      let mut w := s.world
      for k in [0:count (pt.2 - 10) pt.2] do
        let y := pt.2 - 10 + Int32.ofNat k
        let tl ← w.get pt.1 y
        if tl.active && tl.type != 53 then w ← w.set pt.1 y clearEverything
      for k in [0:count pt.2 top] do
        let y := pt.2 + Int32.ofNat k
        w ← w.modify pt.1 y (fun tl => resetToType tl 53)
      s := { s with world := w }
    t := t + step
  if !done then throw (.callee "PlaceCurvedLine" "iteration bound")
  pure s

/-- `DunesBiome.PlaceHill(x0, x1, scale, desc)`. -/
def placeHill (e : Env) (s : State) (d : Desc) (x0 x1 : Int32) (scale : Float) : M State := do
  let p0 : Int32 × Int32 := (x0, ← surfAt d x0)
  let p1 : Int32 × Int32 := (x1, ← surfAt d x1)
  let p2x0 : Int32 := (p0.1 + p1.1) / 2
  let p2y : Int32 := (p0.2 + p1.2) / 2 - (← conv e (35 * scale))
  let v3 : Int32 := (p1.1 - p2x0) / 4
  let v4 : Int32 := (p1.1 - p2x0) / 16
  let (r, s) ← drawR s v4 (v3 + 1)
  let p2x : Int32 := if d.wind == 0 then p2x0 - r else p2x0 + r
  let p2 : Int32 × Int32 := (p2x, p2y)
  let o5 : Int32 × Int32 := (0, ← conv e (scale * 12))
  let o6 : Int32 × Int32 := (o5.1 / -2, o5.2 / -2)
  let s ← placeCurvedLine e s d p0 p2 (if d.wind == 0 then o5 else o6)
  placeCurvedLine e s d p2 p1 (if d.wind == 0 then o6 else o5)

/-- `DunesBiome.PlaceSingle(desc, structures)`. -/
def placeSingle (e : Env) (cfg : Config) (s : State) (d : Desc) : M State := do
  let (r0, s0) ← draw s 3
  let n : Int32 := r0 + 8
  let mut s := s0
  let wF := Float.ofInt d.area.w.toInt
  for i in [0:(n - 1).toInt.toNat] do
    let iI : Int32 := Int32.ofNat i
    let a : Int32 ← conv e (2 / Float.ofInt n.toInt * wF)
    let c0 : Int32 ← conv e (Float.ofInt iI.toInt / Float.ofInt n.toInt * wF + Float.ofInt d.area.x.toInt)
    let (r, s1) ← drawR s (-5) 6
    s := s1
    let cx : Int32 := c0 + a * 2 / 5 + r
    let f5 : Float := Float.ofInt iI.toInt / Float.ofInt (n - 2).toInt
    let f6 : Float := 1 - Float.abs (f5 - 0.5) * 2
    s ← placeHill e s d (cx - a / 2) (cx + a / 2) ((f6 * 0.3 + 0.2) * cfg.heightScale)
  let (r1, s1) ← draw s 2
  s := s1
  for _ in [0:(r1 + 1).toInt.toNat] do
    let half : Int32 := d.area.w / 2
    let (r, s1) ← drawR s (-10) 11
    s := s1
    let cx : Int32 := d.area.x + d.area.w / 2 + r
    s ← placeHill e s d (cx - half / 2) (cx + half / 2) (0.8 * cfg.heightScale)
  -- StructureMap.AddStructure(area, 20): Rectangle.Inflate(20, 20)
  let a := d.area
  pure { s with structures := s.structures.push ⟨a.x - 20, a.y - 20, a.w + 40, a.h + 40⟩ }

/-- `DunesBiome.Place(origin, structures, null)`. -/
def placeDunes (e : Env) (cfg : Config) (clouds : Array Bool) (s : State) (px py : Int32) : M State := do
  let (r1, s) ← drawR s 60 100
  let h1 ← conv e (Float.ofInt r1.toInt * cfg.heightScale)
  let (r2, s) ← drawR s 60 100
  let h2 ← conv e (Float.ofInt r2.toInt * cfg.heightScale)
  let (w1, s) ← getRandom e cfg.singleDunesWidth s
  let (w2, s) ← getRandom e cfg.singleDunesWidth s
  let (d1, s) ← createFromPlacement e clouds s (px - w1 / 2 + 30) py w1 h1
  let (d2, s) ← createFromPlacement e clouds s (px + w2 / 2 - 30) py w2 h2
  let s ← placeSingle e cfg s d1
  placeSingle e cfg s d2

/-! ## Pass 001 "Dunes" -/

/-- `WorldGen/<>c.<AddPasses>b__285_1`. -/
def dunes (c : Callees) (e : Env) (cfg : Config) (clouds : Array Bool) (s : State) : M State := do
  let mut s := { s with rng := ← c.setupDungeonGenVarVariables 0 s.rng }
  if e.dualDungeons then s := { s with rng := ← c.setupDungeonGenVarVariables 1 s.rng }
  if e.denyAll then return s
  if e.noSurface then return s
  let (n, s1) ← getRandom e cfg.count s
  s := s1
  let chance : Float := if e.drunk || e.surfaceIsDesert then 1 else cfg.chanceOfPyramid
  let scale : Float := Float.ofInt e.maxTilesX.toInt / 4200
  if n + 3 < 0 then throw (.argumentOutOfRange "PyrX")
  s := { s with pyr := { s.pyr with x := Array.replicate (n + 3).toInt.toNat 0, y := Array.replicate (n + 3).toInt.toNat 0 } }
  for _ in [0:n.toInt.toNat] do
    let mut pt : Int32 × Int32 := (0, 0)
    let mut seen := false
    let mut v7 : Int32 := 0
    let mut finished := false
    for _ in [0:4 * e.maxTilesX.toInt.toNat + 100000] do
      let (x, s1) ← drawR s 500 (e.maxTilesX - 500)
      let (y, s2) ← drawR s1 0 e.maxTilesY
      s := s2
      pt := (x, y)
      let mut v8 : Bool := decide ((← abs32 (x - e.jungleOriginX)) < (← conv e (600 * scale)))
      let v9 : Bool := decide ((← abs32 (x - e.maxTilesX / 2)) < 300)
      let mut v10 : Bool := if x ≤ e.snowOriginLeft - 300 then false else decide (x < e.snowOriginRight + 300)
      v7 := v7 + 1
      if v7 ≥ e.maxTilesX then v8 := false
      if v7 ≥ e.maxTilesX * 2 then v10 := false
      seen := !(v8 || v9 || v10)
      if seen then
        finished := true
        break
    if !finished then throw (.callee "Dunes" "point search bound")
    s ← placeDunes e cfg clouds s pt.1 pt.2
    let (dv, s1) := drawD s
    s := s1
    if dv ≤ chance then
      let (xx, s1) ← drawR s (pt.1 - 200) (pt.1 + 200)
      s := s1
      for k in [0:e.maxTilesY.toInt.toNat] do
        let y : Int32 := Int32.ofNat k
        let t ← s.world.get xx y
        if t.active then
          s := { s with pyr := ← setPyr s.pyr xx (y + 20) }
          break
  pure s

/-! ## Pass 002 "Ocean Sand" -/

/-- `WorldGen/<>c.<AddPasses>b__285_2`. -/
def oceanSand (e : Env) (s : State) : M State := do
  if e.denyAll then return s
  if e.noSurface then return s
  let mut s := s
  let mxF : Float := Float.ofInt e.maxTilesX.toInt
  for i in [0:3] do
    let (v1a, s1) ← draw s e.maxTilesX
    s := s1
    let mut v1 := v1a
    for _ in [0:100000000] do
      if Float.ofInt v1.toInt ≤ mxF * 0.4 then break
      if !(Float.ofInt v1.toInt < mxF * 0.6) then break
      let (n, s1) ← draw s e.maxTilesX
      s := s1
      v1 := n
    let (a, s1) ← drawR s 35 90
    s := s1
    let mut v2 := a
    if i == 1 then
      let (r, s1) ← drawR s 20 40
      s := s1
      v2 := v2 + (← conv e (Float.ofInt r.toInt * (mxF / 4200)))
    let (r3, s1) ← draw s 3
    s := s1
    if r3 == 0 then v2 := v2 * 2
    if i == 1 then v2 := v2 * 2
    let mut v3 : Int32 := v1 - v2
    let (b, s1) ← drawR s 35 90
    s := s1
    v2 := b
    let (r3b, s1) ← draw s 3
    s := s1
    if r3b == 0 then v2 := v2 * 2
    if i == 1 then v2 := v2 * 2
    let mut v4 : Int32 := v1 + v2
    if v3 < 0 then v3 := 0
    if v4 > e.maxTilesX then v4 := e.maxTilesX
    if i == 0 then
      v3 := 0
      v4 := e.leftBeachEnd
    else if i == 2 then
      v3 := e.rightBeachStart
      v4 := e.maxTilesX
    else if i == 1 then
      continue
    let (d0, s1) ← drawR s 50 100
    s := s1
    let mut v5 := d0
    for kx in [0:count v3 v4] do
      let x : Int32 := v3 + Int32.ofNat kx
      let (r2, s1) ← draw s 2
      s := s1
      if r2 == 0 then
        let (r, s1) ← drawR s (-1) 2
        s := s1
        v5 := v5 + r
        if v5 < 50 then v5 := 50
        if v5 > 200 then v5 := 200
      for ky in [0:e.maxTilesY.toInt.toNat] do
        let y : Int32 := Int32.ofNat ky
        if !(Float.ofInt y.toInt < (e.worldSurface + e.rockLayer) / 2) then break
        let t ← s.world.get x y
        if t.active then
          if x == (v3 + v4) / 2 then
            let (r6, s1) ← draw s 6
            s := s1
            if r6 == 0 then s := { s with pyr := ← setPyr s.pyr x y }
          let mut v9 := v5
          if x - v3 < v9 then v9 := x - v3
          if v4 - x < v9 then v9 := v4 - x
          let (r5, s1) ← draw s 5
          s := s1
          v9 := v9 + r5
          for kz in [0:count y (y + v9)] do
            let z : Int32 := y + Int32.ofNat kz
            let (ra, s1) ← draw s 5
            s := s1
            if x > v3 + ra then
              let (rb, s1) ← draw s 5
              s := s1
              if x < v4 - rb then
                s := { s with world := ← s.world.modify x z (fun tl => { tl with type := 53 }) }
          break
  pure s

end Lean4Terria.OriginalWorldGenDunesOceanSand
