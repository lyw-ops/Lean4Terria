import Lean4Terria.UnifiedRandom

/-! `Terraria.NPC::AI_002_FloatingEye` for the Demon Eye family, Terraria 1.4.5.8: the Demon Eye netIDs −43…−38
(`type = 2`), types 2, 190–194, 317 and 318, together with the private helpers it calls,
`DespawnEncouragement_AIStyle2_FloatingEye_IsDiscouraged` and `EncourageDespawn`.

Scope. The original method dispatches on `type`: 170/171/180 (the pigron branch), 116 (the lava-bat style branch) and 133
(the wandering-eye branch) run other code. Those five types are outside this leaf: `step` returns `none` for them before
touching anything, so a caller can tell "not ported" from "ported and unchanged". Every other type takes the Demon Eye
path (IL_10b5…IL_1351 plus the shared tail IL_1351…IL_1519).

Callees convention: nothing outside this module is called directly. `NPC.TargetClosest(true)` (verified elsewhere, with its
`TryTrackingTarget`/`SetTargetTrackingValues` helpers), `Main.IsItDay()`, `Main.worldSurface`, `Player.ZoneGraveyard` and
`Dust.NewDust` (a request effect; the client dust pool is not modelled) are fields of `Callees m`. Randomness: the only draw
is `Main.rand.Next(40)` in the tail, taken from the `UnifiedRandom` threaded through `step`.

Float discipline. Every float is `Float32`, every constant is spelled by its IEEE-754 bits (`ofBits`), and every comparison
is IEEE-ordered (`Float32.lt/le/beq` are false on NaN). The original's `*.un` branch instructions only skip the body on an
unordered operand, so each `if` below is the C# source condition, e.g. `ble.un skip` is `if (a > b)`. -/

namespace OriginalNpcAiFloatingEye
open Lean4Terria

/-- Entity fields the Demon Eye path of `AI_002_FloatingEye` reads or writes (keep in sync with STATE in Probe.cs). -/
structure State where
  type : Int32
  posX : Float32
  posY : Float32
  velX : Float32
  velY : Float32
  oldVelX : Float32
  oldVelY : Float32
  netOffsetX : Float32
  netOffsetY : Float32
  direction : Int32
  directionY : Int32
  target : Int32
  timeLeft : Int32
  noGravity : Bool
  noTileCollide : Bool
  collideX : Bool
  collideY : Bool
  wet : Bool
  netUpdate : Bool
  despawnEncouraged : Bool
  scale : Float32
  width : Int32
  height : Int32
  deriving Repr, Inhabited

/-- The nine arguments of the original's `Dust.NewDust(position, width, height, type, speedX, speedY, alpha, color, scale)`;
`color` is `Color.PackedValue` (default colour = 0). -/
structure DustRequest where
  x : Float32
  y : Float32
  width : Int32
  height : Int32
  kind : Int32
  speedX : Float32
  speedY : Float32
  alpha : Int32
  color : UInt32
  scale : Float32
  deriving Repr, Inhabited

/-- Everything outside this module that the original uses (one field per original method / static). -/
structure Callees (m : Type → Type) where
  /-- `NPC.TargetClosest(faceTarget)`: returns the NPC with `target`, `direction`, `directionY` and `netUpdate` as the
  original leaves them. -/
  targetClosest : Bool → State → m State
  /-- `Main.IsItDay()`. -/
  isItDay : m Bool
  /-- `Main.worldSurface` (a `double`). -/
  worldSurface : m Float
  /-- `Main.player[target].ZoneGraveyard`. -/
  zoneGraveyard : Int32 → m Bool
  /-- One `Dust.NewDust(…)` call (its returned dust index only scales a dust particle's own velocity). -/
  newDust : DustRequest → m Unit

/-! ### Constants, as IEEE-754 binary32 bits -/
def kHalf : Float32 := Float32.ofBits 0x3F000000      -- 0.5f
def kQuarter : Float32 := Float32.ofBits 0x3E800000   -- 0.25f
def kOne : Float32 := Float32.ofBits 0x3F800000       -- 1f
def kOneHalf : Float32 := Float32.ofBits 0x3FC00000   -- 1.5f
def kTwo : Float32 := Float32.ofBits 0x40000000       -- 2f
def kFour : Float32 := Float32.ofBits 0x40800000      -- 4f
def kNegHalf : Float32 := Float32.ofBits 0xBF000000   -- -0.5f
def kNegOne : Float32 := Float32.ofBits 0xBF800000    -- -1f
def kNegTwo : Float32 := Float32.ofBits 0xC0000000    -- -2f
def kNegFour : Float32 := Float32.ofBits 0xC0800000   -- -4f
def kZero : Float32 := Float32.ofBits 0x00000000      -- 0f
def k01 : Float32 := Float32.ofBits 0x3DCCCCCD        -- 0.1f
def k005 : Float32 := Float32.ofBits 0x3D4CCCCD       -- 0.05f
def k004 : Float32 := Float32.ofBits 0x3D23D70A       -- 0.04f
def k003 : Float32 := Float32.ofBits 0x3CF5C28F       -- 0.03f
def k095 : Float32 := Float32.ofBits 0x3F733333       -- 0.95f

/-- `a > b` as the C# source means it: false when either side is NaN. -/
def gt (a b : Float32) : Bool := Float32.lt b a
/-- `a < b`, false on NaN. -/
def lt (a b : Float32) : Bool := Float32.lt a b

/-- `NPC.EncourageDespawn(10)`. -/
def encourageDespawn10 (s : State) : State :=
  { s with timeLeft := if s.timeLeft > 10 then 10 else s.timeLeft, despawnEncouraged := true }

/-- `NPC.DespawnEncouragement_AIStyle2_FloatingEye_IsDiscouraged(type, position, target)`. -/
def isDiscouraged {m : Type → Type} [Monad m] (c : Callees m) (s : State) : m Bool := do
  if (← c.zoneGraveyard s.target) then return false
  if !(← c.isItDay) then return false
  let ws ← c.worldSurface
  -- `ldarg.1.Y; conv.r8; … bgt.un` : the type test runs only when Y <= worldSurface * 16 (false on NaN)
  if !(Float.le s.posY.toFloat (ws * 16.0)) then return false
  return s.type == 2 || s.type == 133 || s.type == 190 || s.type == 191 || s.type == 192 || s.type == 193 ||
    s.type == 194 || s.type == 317 || s.type == 318

/-- IL_0076…IL_01a6: velocity bounce after a tile collision, only for NPCs that collide with tiles. -/
def collisionBounce (s : State) : State := Id.run do
  let mut s := s
  if s.noTileCollide then return s
  if s.collideX then
    s := { s with velX := s.oldVelX * kNegHalf }
    if s.direction == -1 && gt s.velX kZero && lt s.velX kTwo then s := { s with velX := kTwo }
    if s.direction == 1 && lt s.velX kZero && gt s.velX kNegTwo then s := { s with velX := kNegTwo }
  if s.collideY then
    s := { s with velY := s.oldVelY * kNegHalf }
    if gt s.velY kZero && lt s.velY kOne then s := { s with velY := kOne }
    if lt s.velY kZero && gt s.velY kNegOne then s := { s with velY := kNegOne }
  return s

/-- IL_10b5…IL_1351: the Demon Eye acceleration towards the target, capped by `scale`. -/
def demonSteer (s : State) : State := Id.run do
  let mut vx := s.velX
  let mut vy := s.velY
  let maxX := kFour * (kOne + (kOne - s.scale))
  let maxY := kOneHalf * (kOne + (kOne - s.scale))
  if s.direction == -1 && gt vx (-maxX) then
    vx := vx - k01
    if gt vx maxX then vx := vx - k01
    else if gt vx kZero then vx := vx + k005
    if lt vx (-maxX) then vx := -maxX
  else if s.direction == 1 && lt vx maxX then
    vx := vx + k01
    if lt vx (-maxX) then vx := vx + k01
    else if lt vx kZero then vx := vx - k005
    if gt vx maxX then vx := maxX
  if s.directionY == -1 && gt vy (-maxY) then
    vy := vy - k004
    if gt vy maxY then vy := vy - k005
    else if gt vy kZero then vy := vy + k003
    if lt vy (-maxY) then vy := -maxY
  else if s.directionY == 1 && lt vy maxY then
    vy := vy + k004
    if lt vy (-maxY) then vy := vy + k005
    else if lt vy kZero then vy := vy - k003
    if gt vy maxY then vy := maxY
  return { s with velX := vx, velY := vy }

/-- Types whose `AI_002_FloatingEye` code is not part of this leaf (pigron 170/171/180, 116, 133). -/
def ported (t : Int32) : Bool := !(t == 170 || t == 171 || t == 180 || t == 116 || t == 133)

/-- Types that draw `Next(40)` for the blood-dust puff at the end of the call. -/
def dustType (t : Int32) : Bool := t == 2 || t == 133 || t == 190 || t == 191 || t == 192 || t == 193 || t == 194

/-- One call of the original `NPC.AI_002_FloatingEye()` on a Demon Eye. Returns `none` (and changes nothing) for the five
types that take other branches of the original. -/
def step {m : Type → Type} [Monad m] (c : Callees m) (rng : UnifiedRandom) (s : State) :
    m (Option (State × UnifiedRandom)) := do
  if !(ported s.type) then return none
  let mut s := { s with noGravity := true }
  s := collisionBounce s
  -- IL_01a6…IL_0210: encourage the daytime surface despawn, else look for the closest player
  if (← isDiscouraged c s) then
    s := encourageDespawn10 s
    s := { s with directionY := -1 }
    if gt s.velY kZero then s := { s with direction := 1 }
    s := { s with direction := -1 }
    if gt s.velX kZero then s := { s with direction := 1 }
  else
    s ← c.targetClosest true s
  s := demonSteer s
  -- IL_1351…IL_1484: occasional blood dust (the draw happens for every dust type, the puff on a 0)
  let mut rng := rng
  if dustType s.type then
    let (r, rng') := rng.next 0 40
    rng := rng'
    if r == 0 then
      s := { s with posX := s.posX + s.netOffsetX, posY := s.posY + s.netOffsetY }
      c.newDust { x := s.posX, y := s.posY + s.height.toFloat32 * kQuarter, width := s.width,
                  height := (s.height.toFloat32 * kHalf).toInt32, kind := 5, speedX := s.velX, speedY := kTwo,
                  alpha := 0, color := 0, scale := kOne }
      s := { s with posX := s.posX - s.netOffsetX, posY := s.posY - s.netOffsetY }
  -- IL_1484…IL_1519: swimming
  if s.wet then
    if gt s.velY kZero then s := { s with velY := s.velY * k095 }
    s := { s with velY := s.velY - kHalf }
    if lt s.velY kNegFour then s := { s with velY := kNegFour }
    s ← c.targetClosest true s
  return some (s, rng)

end OriginalNpcAiFloatingEye
