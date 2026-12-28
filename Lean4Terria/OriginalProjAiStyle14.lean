/-! `Terraria.Projectile::AI()` for `aiStyle = 14`, the Glowstick (`type = 50`), Terraria 1.4.5.8.

Source: the aiStyle-14 branch of the original `Projectile.AI` (IL_59b2…IL_7449 of `il-Terraria.Projectile.AI.txt`; the dispatch
chain before it is a series of `aiStyle` tests with no side effects). The branch is a run of `type`-guarded blocks (870, 473, 352,
346, 196, 53, 277, 261, 378, 483, 538, 450, 480, 326–328, 400–402/1107–1109) and, for every type except 538, one shared block
(IL_68d4…IL_69b8) before the final fall-speed cap (IL_7424…IL_7444). The Glowstick (`type = 50`) matches no `type` guard, so it runs:

  1. `ai[0] += 1`
  2. if `ai[0] > 5` (`ble.un`: skipped for NaN):
       `ai[0] = 5`;
       if `velocity.Y == 0 && velocity.X != 0` (rolling on the ground): `velocity.X *= 0.97`, and if the **double** comparison
         `(double)velocity.X > -0.01 && (double)velocity.X < 0.01` holds: `velocity.X = 0`, `netUpdate = true`;
       `velocity.Y += 0.2`
  3. `rotation += velocity.X * 0.1`
  4. if `velocity.Y > 16` (`ble.un`: skipped for NaN): `velocity.Y = 16`

Scope. `step` handles `aiStyle = 14` and `type = 50` only and returns `none` for anything else (other types take other blocks of
the same original method and are not ported here), so a caller can tell "not ported" from "ported and unchanged". There are no
callees: the path reads no tile, no player and no static, and it draws no random number (the replay checks the original's raw
`Main.rand` counter is unchanged across every call).

Float discipline. Every float is `Float32` and every constant is spelled by its IEEE-754 bits (`ofBits`); the two `±0.01` seam
constants are C# `double` literals (`ldc.r8`) compared against `(double)velocity.X`, so they are `Float` bits, not `Float32`.
Every comparison is IEEE-ordered (`Float32.lt`/`Float.lt`/`beq` are false on NaN): each `*.un` branch below is the C# source
condition, e.g. `ble.un skip` is `if (a > b)`. -/

namespace Lean4Terria.OriginalProjAiStyle14

/-- Entity fields the Glowstick path of the aiStyle-14 branch reads or writes (keep in sync with STATE in Probe.cs). -/
structure State where
  type : Int32
  aiStyle : Int32
  velX : Float32
  velY : Float32
  ai0 : Float32
  rotation : Float32
  netUpdate : Bool
  deriving Repr, Inhabited

def glowstickType : Int32 := 50
def aiStyleThrown : Int32 := 14

def kOne : Float32 := Float32.ofBits 0x3F800000        -- 1f
def kFive : Float32 := Float32.ofBits 0x40A00000       -- 5f
def kZero : Float32 := Float32.ofBits 0x00000000       -- 0f
def kFriction : Float32 := Float32.ofBits 0x3F7851EC   -- 0.97f
def kGravity : Float32 := Float32.ofBits 0x3E4CCCCD    -- 0.2f
def kSpin : Float32 := Float32.ofBits 0x3DCCCCCD       -- 0.1f
def kFallCap : Float32 := Float32.ofBits 0x41800000    -- 16f
def kStopLo : Float := Float.ofBits 0xBF847AE147AE147B -- -0.01 (double literal)
def kStopHi : Float := Float.ofBits 0x3F847AE147AE147B -- 0.01 (double literal)

/-- IEEE-ordered `a > b` (false on NaN). -/
def gt (a b : Float32) : Bool := Float32.lt b a

/-- IL_68d4…IL_699f: the counter, the rolling friction and the gravity (the `ai[0] > 5` block). -/
def thrownPhysics (s : State) : State :=
  let s := { s with ai0 := s.ai0 + kOne }
  if gt s.ai0 kFive then
    let s := { s with ai0 := kFive }
    let s :=
      if s.velY == kZero && s.velX != kZero then
        let s := { s with velX := s.velX * kFriction }
        if Float.lt kStopLo s.velX.toFloat && Float.lt s.velX.toFloat kStopHi then
          { s with velX := kZero, netUpdate := true }
        else s
      else s
    { s with velY := s.velY + kGravity }
  else s

/-- One call of the original `Projectile.AI()` for a Glowstick with `aiStyle = 14`; `none` = not this leaf's path. -/
def step (s : State) : Option State :=
  if s.aiStyle == aiStyleThrown && s.type == glowstickType then
    let s := thrownPhysics s
    -- IL_69b8: rotation += velocity.X * 0.1
    let s := { s with rotation := s.rotation + s.velX * kSpin }
    -- IL_7424: fall-speed cap
    let s := if gt s.velY kFallCap then { s with velY := kFallCap } else s
    some s
  else none

end Lean4Terria.OriginalProjAiStyle14
