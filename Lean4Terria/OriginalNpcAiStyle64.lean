import Lean4Terria.UnifiedRandom

/-! The `aiStyle = 64` branch of `Terraria.NPC::AI()` (Terraria 1.4.5.8): the glowing critters Firefly (355),
Lightning Bug (358), Lavafly (654) and Faeling (677). The branch is inline in `NPC.AI` (IL_31fd6…IL_32c25); there is no
separate `AI_064_*` method.

What it does, in the order of the original:
* `netMode ≠ 1` and the wander timer `localAI[0]` has run out: `TargetClosest(true)`, a new timer, and a new drift target
  `(ai[0], ai[1])` — a long first move when the player is far away at spawn (`localAI[3] = 0`, > 700 px), otherwise a short
  random drift. `scale := ai[3]` (a one-time random 0.75…1.10).
* Faeling only (type 677): a push back from the map edge (40 tiles), and every 15 frames a scan of `Main.npc` (hostile, damage
  above 0, within 100 px) and `Main.player` (within 150 px) that pushes the critter away.
* every other type: the glow timer `localAI[2]` (Lightning Bug / Lavafly / Firefly colours, `Lighting.AddLight`) and its re-arm.
* the shared tail: velocity eases to the drift target over 80 frames, bounces off solid tiles / liquid below and open space
  above, flips the drift on a wall hit, sets `rotation` (Faeling) and `direction`.

Callees convention: nothing outside this module is called directly. `NPC.TargetClosest` (verified elsewhere), the statics
`Main.netMode/dayTime/worldSurface/maxTilesX/maxTilesY/maxNPCs/tileSolid`, `Main.tile[x, y]`, `Main.player[i]`, `Main.npc[i]`
and `Lighting.AddLight` (a request effect) are fields of `Callees m`. Randomness: every draw is taken from the `UnifiedRandom`
threaded through `step`. `Utils.Distance(Rectangle, Vector2)`, `Entity.DirectionFrom`, `Vector2.Normalize/Length/Distance`,
`Utils.SafeNormalize`, `Utils.ToTileCoordinates` and `WorldGen.InWorld` are ported here (pure float / integer code).

Float discipline. Every float is `Float32`, every constant is spelled by its IEEE-754 bits (`ofBits`), and comparisons are
IEEE-ordered (`Float32.lt/le/beq` are false on NaN). The original's `*.un` branch instructions skip the body when the operand
is unordered, so each `if` below is the C# source condition, e.g. `ble.un skip` is `if (a > b)`. -/

namespace OriginalNpcAiStyle64
open Lean4Terria

/-- Entity fields the aiStyle-64 branch reads or writes (keep in sync with STATE in Probe.cs). -/
structure State where
  type : Int32
  posX : Float32
  posY : Float32
  velX : Float32
  velY : Float32
  ai0 : Float32
  ai1 : Float32
  ai3 : Float32
  localAI0 : Float32
  localAI1 : Float32
  localAI2 : Float32
  localAI3 : Float32
  direction : Int32
  directionY : Int32
  target : Int32
  netUpdate : Bool
  scale : Float32
  rotation : Float32
  collideX : Bool
  width : Int32
  height : Int32
  deriving Repr, Inhabited

/-- What the branch reads from `Main.tile[x, y]`: `nactive()` (active and not inactive), the type, and the liquid amount. -/
structure TileView where
  nactive : Bool
  type : UInt16
  liquid : UInt8
  deriving Repr, Inhabited, BEq

/-- An entity seen from outside: `active`, `position`, `width`, `height` (centre and hitbox derive from them). -/
structure Body where
  active : Bool
  posX : Float32
  posY : Float32
  width : Int32
  height : Int32
  deriving Repr, Inhabited

/-- A `Main.npc[i]` slot: its body plus the two fields of the danger test. -/
structure NpcSlot where
  body : Body
  damage : Int32
  friendly : Bool
  deriving Repr, Inhabited

/-- Everything outside this module that the original uses (one field per original method / static). -/
structure Callees (m : Type → Type) where
  /-- `Main.netMode`. -/
  netMode : m Int32
  /-- `Main.dayTime`. -/
  dayTime : m Bool
  /-- `Main.worldSurface` (a `double`). -/
  worldSurface : m Float
  /-- `(Main.maxTilesX, Main.maxTilesY)`. -/
  maxTiles : m (Int32 × Int32)
  /-- `Main.maxNPCs`. -/
  maxNpcs : m Int32
  /-- `Main.tile[x, y]` (tile coordinates, already checked by `WorldGen.InWorld`). -/
  tile : Int32 → Int32 → m TileView
  /-- `Main.tileSolid[type]`. -/
  tileSolid : UInt16 → m Bool
  /-- `NPC.TargetClosest(faceTarget)`: returns the NPC with `target`, `direction`, `directionY` and `netUpdate` as the
  original leaves them. -/
  targetClosest : Bool → State → m State
  /-- `Main.player[i]`. -/
  player : Int32 → m Body
  /-- `Main.npc[i]`. -/
  npc : Int32 → m NpcSlot
  /-- One `Lighting.AddLight(i, j, r, g, b)` call. -/
  addLight : Int32 → Int32 → Float32 → Float32 → Float32 → m Unit

/-! ### Constants, as IEEE-754 binary32 bits -/
def kZero : Float32 := Float32.ofBits 0x00000000      -- 0f
def kOne : Float32 := Float32.ofBits 0x3F800000       -- 1f
def kTwo : Float32 := Float32.ofBits 0x40000000       -- 2f
def kThree : Float32 := Float32.ofBits 0x40400000     -- 3f
def kNegThree : Float32 := Float32.ofBits 0xC0400000  -- -3f
def kEight : Float32 := Float32.ofBits 0x41000000     -- 8f
def kTen : Float32 := Float32.ofBits 0x41200000       -- 10f
def kFifteen : Float32 := Float32.ofBits 0x41700000   -- 15f
def kNegOne : Float32 := Float32.ofBits 0xBF800000    -- -1f
def kHalf : Float32 := Float32.ofBits 0x3F000000      -- 0.5f
def k001 : Float32 := Float32.ofBits 0x3C23D70A       -- 0.01f
def k015 : Float32 := Float32.ofBits 0x3E19999A       -- 0.15f
def k03 : Float32 := Float32.ofBits 0x3E99999A        -- 0.3f
def k09 : Float32 := Float32.ofBits 0x3F666666        -- 0.9f
def kNeg02 : Float32 := Float32.ofBits 0xBE4CCCCD     -- -0.2f
def k700 : Float32 := Float32.ofBits 0x442F0000       -- 700f
def k850 : Float32 := Float32.ofBits 0x44548000       -- 850f
def k1000 : Float32 := Float32.ofBits 0x447A0000      -- 1000f
def k100 : Float32 := Float32.ofBits 0x42C80000       -- 100f
def k150 : Float32 := Float32.ofBits 0x43160000       -- 150f
def k16 : Float32 := Float32.ofBits 0x41800000       -- 16f
def k79 : Float32 := Float32.ofBits 0x429E0000        -- 79f  (num15 - 1)
def k80 : Float32 := Float32.ofBits 0x42A00000        -- 80f  (num15)
-- Lightning Bug (358), Lavafly (654) and Firefly glow colours (multiplied by `scale`)
def kLb0 : Float32 := Float32.ofBits 0x3DCF5C28       -- 0.10124999f
def kLb1 : Float32 := Float32.ofBits 0x3E5AE147       -- 0.21374999f
def kLb2 : Float32 := Float32.ofBits 0x3E666666       -- 0.225f
def kLv0 : Float32 := Float32.ofBits 0x3E666666       -- 0.225f
def kLv1 : Float32 := Float32.ofBits 0x3DD70A3E       -- 0.105000004f
def kLv2 : Float32 := Float32.ofBits 0x3D75C290       -- 0.060000002f
def kFf0 : Float32 := Float32.ofBits 0x3DE0418A       -- 0.109500006f
def kFf1 : Float32 := Float32.ofBits 0x3E19999A       -- 0.15f
def kFf2 : Float32 := Float32.ofBits 0x3D7BE76D       -- 0.0615f

/-- `a > b` as the C# source means it: false when either side is NaN. -/
def gt (a b : Float32) : Bool := Float32.lt b a
/-- `a < b`, false on NaN. -/
def lt (a b : Float32) : Bool := Float32.lt a b
/-- `a <= b`, false on NaN. -/
def le (a b : Float32) : Bool := Float32.le a b
/-- `a >= b`, false on NaN. -/
def ge (a b : Float32) : Bool := Float32.le b a
/-- `a == b`, false on NaN. -/
def eq (a b : Float32) : Bool := Float32.beq a b

/-- `conv.r4` of an int. -/
def i2f (x : Int32) : Float32 := Float32.ofInt x.toInt
/-- `(float)Math.Sqrt((double)x)`: the double square root of the float, rounded back to float. -/
def sqrt32 (x : Float32) : Float32 := (Float.sqrt x.toFloat).toFloat32
/-- `Math.Abs(float)`. -/
def abs32 (x : Float32) : Float32 := Float32.ofBits (x.toBits &&& 0x7FFFFFFF)

/-- `Entity.Center` of a body. -/
def center (b : Body) : Float32 × Float32 := (b.posX + i2f b.width / kTwo, b.posY + i2f b.height / kTwo)

/-- `Vector2.Normalize` (FNA): the reciprocal of the double square root, multiplied in. A zero vector gives NaNs. -/
def normalize (x y : Float32) : Float32 × Float32 :=
  let v := kOne / sqrt32 (x * x + y * y)
  (x * v, y * v)

/-- `Entity.DirectionFrom(other)` as called on `self`: `Normalize(self.Center - other)`. -/
def directionFrom (self : Float32 × Float32) (other : Float32 × Float32) : Float32 × Float32 :=
  normalize (self.1 - other.1) (self.2 - other.2)

/-- `Vector2.Distance(a, b)`. -/
def vdist (ax ay bx by_ : Float32) : Float32 :=
  let v1 := ax - bx
  let v2 := ay - by_
  sqrt32 (v1 * v1 + v2 * v2)

/-- `Utils.Distance(Rectangle, Vector2)` for the hitbox `(int)position.X, (int)position.Y, width, height`. -/
def rectDistance (b : Body) (px py : Float32) : Float32 :=
  let rx : Int32 := b.posX.toInt32
  let ry : Int32 := b.posY.toInt32
  let left := i2f rx
  let top := i2f ry
  let right := i2f (rx + b.width)
  let bottom := i2f (ry + b.height)
  -- Utils.FloatIntersect(left, top, w, h, px, py, 0, 0)
  let inside := !(gt left (px + kZero)) && !(gt top (py + kZero)) && !(lt (left + i2f b.width) px) && !(lt (top + i2f b.height) py)
  if inside then kZero
  else if ge px left && le px right then
    (if lt py top then top - py else py - bottom)
  else if ge py top && le py bottom then
    (if lt px left then left - px else px - right)
  else if lt px left then
    (if lt py top then vdist px py left top else vdist px py left bottom)
  else
    (if lt py top then vdist px py right top else vdist px py right bottom)

/-- `WorldGen.InWorld(x, y, fluff)`. -/
def inWorld (mtx mty x y fluff : Int32) : Bool :=
  !(x < fluff) && x < mtx - fluff && !(y < fluff) && y < mty - fluff

/-- The avoidance scan of the Faeling: counts what is too close and sums the unit directions away from it. -/
def scan {m : Type → Type} [Monad m] (c : Callees m) (s : State) : m (Float32 × Float32 × Float32) := do
  let me := center { active := true, posX := s.posX, posY := s.posY, width := s.width, height := s.height }
  let mut count := kZero
  let mut vx := kZero
  let mut vy := kZero
  let n ← c.maxNpcs
  for i in [0:n.toInt.toNat] do
    let o ← c.npc (Int32.ofNat i)
    if o.body.active && o.damage > 0 && !o.friendly && le (rectDistance o.body me.1 me.2) k100 then
      count := count + kOne
      let d := directionFrom me (center o.body)
      vx := vx + d.1
      vy := vy + d.2
  for j in [0:255] do
    let p ← c.player (Int32.ofNat j)
    if p.active && le (rectDistance p me.1 me.2) k150 then
      count := count + kOne
      let d := directionFrom me (center p)
      vx := vx + d.1
      vy := vy + d.2
  return (count, vx, vy)

/-- One call of the original `NPC.AI()` on an `aiStyle = 64` critter. -/
def step {m : Type → Type} [Monad m] (c : Callees m) (rng : UnifiedRandom) (s : State) : m (State × UnifiedRandom) := do
  let mut s := s
  let mut rng := rng
  let mut num := s.ai0
  let mut num2 := s.ai1
  -- IL_31ff…IL_322d0: the wander timer and a new drift target (not on a client)
  if (← c.netMode) != 1 then
    s := { s with localAI0 := s.localAI0 - kOne }
    if eq s.ai3 kZero then
      let (r, r') := rng.next 75 111
      rng := r'
      s := { s with ai3 := Float32.ofInt r * k001 }
    if le s.localAI0 kZero then
      s ← c.targetClosest true s
      let (r, r') := rng.next 60 180
      rng := r'
      s := { s with localAI0 := Float32.ofInt r }
      let me := center { active := true, posX := s.posX, posY := s.posY, width := s.width, height := s.height }
      let tgt ← c.player s.target
      let num3 := abs32 (me.1 - (center tgt).1)
      if gt num3 k700 && eq s.localAI3 kZero then
        -- far away at spawn: one long first move
        let (r1, r1') := rng.next 50 151
        rng := r1'
        let mut num4 := Float32.ofInt r1 * k001
        if gt num3 k1000 then
          let (r2, r2') := rng.next 150 201
          rng := r2'
          num4 := Float32.ofInt r2 * k001
        else if gt num3 k850 then
          let (r2, r2') := rng.next 100 151
          rng := r2'
          num4 := Float32.ofInt r2 * k001
        let (r3, r3') := rng.next 100 251
        rng := r3'
        let num5 : Int32 := s.direction * Int32.ofInt r3
        let (r4, r4') := rng.next (-50) 51
        rng := r4'
        let mut num6 : Int32 := Int32.ofInt r4
        if gt s.posY (tgt.posY - k100) then
          let (r5, r5') := rng.next 100 251
          rng := r5'
          num6 := num6 - Int32.ofInt r5
        let num7 := num4 / sqrt32 (Float32.ofInt (num5 * num5 + num6 * num6).toInt)
        num := i2f num5 * num7
        num2 := i2f num6 * num7
      else
        s := { s with localAI3 := kOne }
        let (r1, r1') := rng.next 5 151
        rng := r1'
        let num8 := Float32.ofInt r1 * k001
        let (r2, r2') := rng.next (-100) 101
        rng := r2'
        let (r3, r3') := rng.next (-100) 101
        rng := r3'
        let num9 : Int32 := Int32.ofInt r2
        let num10 : Int32 := Int32.ofInt r3
        let num11 := num8 / sqrt32 (Float32.ofInt (num9 * num9 + num10 * num10).toInt)
        num := i2f num9 * num11
        num2 := i2f num10 * num11
      s := { s with netUpdate := true }
  s := { s with scale := s.ai3 }
  if s.type == 677 then
    -- Faeling: stay inside the map, and keep away from hostile NPCs and players
    let mut flag := true
    let me := center { active := true, posX := s.posX, posY := s.posY, width := s.width, height := s.height }
    let tx : Int32 := me.1.toInt32 >>> 4
    let ty : Int32 := me.2.toInt32 >>> 4
    let (mtx, mty) ← c.maxTiles
    if tx < 40 then
      num := num + kHalf
      if gt num kThree then num := kThree
      flag := false
    else if tx > mtx - 40 then
      num := num - kHalf
      if lt num kNegThree then num := kNegThree
      flag := false
    if ty < 40 then
      num2 := num2 + kHalf
      if gt num2 kThree then s := { s with velY := kThree }
      flag := false
    else if ty > mty - 40 then
      num2 := num2 - kHalf
      if lt num2 kNegThree then num2 := kNegThree
      flag := false
    if gt s.localAI1 kZero then
      s := { s with localAI1 := s.localAI1 - kOne }
    else if flag then
      s := { s with localAI1 := kFifteen }
      let (count, vx, vy) ← scan c s
      if gt count kZero then
        -- vector / count (a true division per component), * 2, added to the velocity, speed limit 8
        let dx := (vx / count) * kTwo
        let dy := (vy / count) * kTwo
        let nvx := s.velX + dx
        let nvy := s.velY + dy
        s := { s with velX := nvx, velY := nvy }
        if gt (sqrt32 (s.velX * s.velX + s.velY * s.velY)) kEight then
          -- Utils.SafeNormalize(velocity, Vector2.Zero) * 8
          let isZero := eq s.velX kZero && eq s.velY kZero
          let hasNaN := s.velX.isNaN || s.velY.isNaN
          if isZero || hasNaN then
            s := { s with velX := kZero * kEight, velY := kZero * kEight }
          else
            let (nx, ny) := normalize s.velX s.velY
            s := { s with velX := nx * kEight, velY := ny * kEight }
        s := { s with localAI0 := kTen, netUpdate := true }
  else
    -- Firefly / Lightning Bug / Lavafly: glow timer
    if gt s.localAI2 kZero then
      let me := center { active := true, posX := s.posX, posY := s.posY, width := s.width, height := s.height }
      let tx : Int32 := me.1.toInt32 / 16
      let ty : Int32 := me.2.toInt32 / 16
      if gt s.localAI2 kThree then
        if s.type == 358 then c.addLight tx ty (kLb0 * s.scale) (kLb1 * s.scale) (kLb2 * s.scale)
        else if s.type == 654 then c.addLight tx ty (kLv0 * s.scale) (kLv1 * s.scale) (kLv2 * s.scale)
        else c.addLight tx ty (kFf0 * s.scale) (kFf1 * s.scale) (kFf2 * s.scale)
      s := { s with localAI2 := s.localAI2 - kOne }
    else if gt s.localAI1 kZero then
      s := { s with localAI1 := s.localAI1 - kOne }
    else
      let (r, r') := rng.next 30 180
      rng := r'
      s := { s with localAI1 := Float32.ofInt r }
      let day ← c.dayTime
      let ws ← c.worldSurface
      -- `if (Main.dayTime && position.Y / 16f > worldSurface + 10.0) skip`: the glow is armed at night and deep underground
      if !day || Float.lt (ws + 10.0) (s.posY / k16).toFloat then
        let (r2, r2') := rng.next 10 30
        rng := r2'
        s := { s with localAI2 := Float32.ofInt r2 }
  -- IL_3286a…: ease the velocity to the drift target (80 frames)
  s := { s with velX := (s.velX * k79 + num) / k80, velY := (s.velY * k79 + num2) / k80 }
  if gt s.velY kZero then
    let (mtx, mty) ← c.maxTiles
    let me := center { active := true, posX := s.posX, posY := s.posY, width := s.width, height := s.height }
    let tx : Int32 := me.1.toInt32 / 16
    let ty : Int32 := me.2.toInt32 / 16
    for k in [0:4] do
      let y := ty + Int32.ofNat k
      if inWorld mtx mty tx y 2 then
        let t ← c.tile tx y
        let solid ← if t.nactive then c.tileSolid t.type else pure false
        if (t.nactive && solid) || t.liquid > 0 then
          num2 := num2 * kNegOne
          if gt s.velY kZero then s := { s with velY := s.velY * k09 }
  if lt s.velY kZero then
    let (mtx, mty) ← c.maxTiles
    let me := center { active := true, posX := s.posX, posY := s.posY, width := s.width, height := s.height }
    let tx : Int32 := me.1.toInt32 / 16
    let ty : Int32 := me.2.toInt32 / 16
    let mut flag2 := false
    for k in [0:30] do
      let y := ty + Int32.ofNat k
      if inWorld mtx mty tx y 2 then
        let t ← c.tile tx y
        if t.nactive then
          if (← c.tileSolid t.type) then flag2 := true
    if !flag2 then
      num2 := num2 * kNegOne
      if lt s.velY kZero then s := { s with velY := s.velY * k09 }
  if s.collideX then
    if lt s.velX kZero then num := abs32 num
    else num := -(abs32 num)
    s := { s with velX := s.velX * kNeg02 }
  if s.type == 677 then s := { s with rotation := s.velX * k03 }
  if lt s.velX kZero then s := { s with direction := -1 }
  if gt s.velX kZero then s := { s with direction := 1 }
  s := { s with ai0 := num, ai1 := num2 }
  return (s, rng)

end OriginalNpcAiStyle64
