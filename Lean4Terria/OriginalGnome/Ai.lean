import Lean4Terria.OriginalNightEnemies
import Lean4Terria.OriginalForestCritter

/-!
# Gnome (NPC 624) actor: `NPC.UpdateNPC → AI_003_Fighters → FindFrame` (desktop 1.4.5.8, Classic)

Hand transcription of the CIL in `.lake/original-gnome/stage2/il/` (desktop `Terraria.exe` d52c7e…).
The type-624 path through `AI_003_Fighters` was isolated with a constant-propagating reachability
pass over the CIL (`stage2/ilreach.py 624 3`): apart from the sites below it is the instruction
path of the base Zombie (type 3) without door knocking, i.e. the verified non-knocking fighter path
of `OriginalZombieVariants` (armed zombies), whose private helpers are restated here unchanged.
The 624 sites:

* IL_004d … IL_024f: `AI_003_Gnomes_ShouldTurnToStone` (`remixWorld ? Y/16 > maxTilesY-350 :
  dayTime && WorldGen.InAPlaceWithWind(position, width, height)`). When true: one dust 43, and on a
  `SolidTileAllowBottomSlope` tile five more, then `TileObject.CanPlace(x, y-1, 567, 0, direction)`,
  `WorldGen.PlaceTile(x, y-1, 567, style = Main.rand.Next(5))`, kill credit (bestiary, banner), `life = 0`,
  `active = false`, achievement 24, `return`;
* IL_3ea2: no door knocking (`V_5 = false`): no `ai[1]`/`ai[2]` resets;
* IL_489b … IL_49f1: with a target: outside remix, no `Collision.CanHit` → `ai[3] = 60` (`V_3`),
  `directionY = -1`, and when not turning to stone and farther than 500 px: `velocity.X *= 0.95`, zeroed
  inside ±0.1 (double compare), `return`; with sight (or remix) a target less than 128 px above clears `ai[3]`;
* `DespawnEncouragement_AIStyle3_Fighters_NotDiscouraged(624, …)` is always true and IL_4f10 exempts 624
  from `EncourageDespawn(10)`; no ambient `Next(1000)` (IL_4e3d: 624 > 280);
* IL_7ab6: speed cap 2.5 (no scale factor: 624 is not in the IL_7bf2 chain);
* IL_da9c: wall ahead at `y-1`: `velocity.Y = -8`, and when `SolidTile((int)Center.X/16, (int)(Y+height)/16 - 8)`
  the gnome turns: `direction *= -1`, `spriteDirection = direction`, `velocity.X = 3*direction`;
* `FindFrame` IL_15714 … IL_15856: idle row 0, rising row 9, falling row 10, walking rows 1…8 every 8 px.

Outside this module (`Callees`): `TileObject.CanPlace` and `WorldGen.PlaceTile` for tile 567 (the
world edit is the callee's), bestiary/banner kill credit and the achievement (reported in `Step`).
Declared environment: Classic (not Expert), single player, ordinary dry ground (water uses the
zombie port's ordinary transition), no statue spawn, shimmer transparency 0.
-/

namespace Lean4Terria.OriginalGnome.Ai

open OriginalCollision (Grid Vector single tileIndex)
open OriginalGreenSlime (Rng Slime)
open OriginalForestGuideArrow (DustPool DustParticle DustRequest)
open OriginalNightEnemies (Enemy Sound)

/-- The native `WallID.Sets.AllowsWind` ids (meta record of the corpus). -/
def allowsWindWalls : List Nat := [0, 106, 107, 138, 139, 140, 141, 145, 150, 152, 245, 315, 317]

/-- The shipped `NPC_624` frame height (meta record of the corpus). -/
def defaultFrameHeight : Int := 42

/-- World facts read by the gnome besides the tiles. -/
structure Env where
  world : OriginalGreenSlime.World
  remixWorld : Bool := false
  /-- `WallID.Sets.AllowsWind` (native table, `allowsWindWalls` below). -/
  allowsWind : UInt16 → Bool := fun w => allowsWindWalls.contains w.toNat
  /-- `TextureAssets.Npc[624].Height() / Main.npcFrameCount[624]`. -/
  frameHeight : Int := defaultFrameHeight

/-- The calls this module does not port. -/
structure Callees where
  /-- `TileObject.CanPlace(x, y, 567, 0, direction, out _, true, null)`. -/
  canPlaceStatue : Int → Int → Int → Bool
  /-- `WorldGen.PlaceTile(x, y, 567, false, false, -1, style)`; the tile edit is the callee's. -/
  placeStatue : Int → Int → Int → Bool

/-- Branch tags (coverage of the port by the corpus; `allBranches` lists every tag). -/
abbrev Trace := Array String

def allBranches : List String :=
  [ "stone:no", "stone:air", "stone:noPlace", "stone:placeFail", "stone:placed", "stone:remix"
  , "los:none", "los:blocked", "los:far", "los:farZero", "los:near", "los:seenBelow", "los:seenAbove"
  , "seek:track", "seek:wander", "seek:flip", "seek:dir0"
  , "accel:over", "accel:right", "accel:left", "accel:none"
  , "jump:notGround", "jump:wrongWay", "jump:wall", "jump:turn", "jump:ledge", "jump:gap", "jump:none"
  , "frame:idle", "frame:rise", "frame:fall", "frame:walk", "frame:advance", "frame:wrap" ]

/-- Tags the corpus cannot reach (the branches are kept because the CIL has them):
* `stone:placeFail`: `WorldGen.PlaceTile(567)` failing right after `TileObject.CanPlace` accepted the same cell (the
  declared world has no state that separates the two checks);
* `seek:dir0`: `direction` is 0 only before the first `TargetClosest` (tick 0 after `NewNPC`, `target` 255, so the
  line-of-sight block is skipped and `ai[3]` ≤ 1 < 60): the wander branch never sees it. -/
def uncoverable : List String := ["stone:placeFail", "seek:dir0"]

structure Step where
  enemy : Enemy
  rng : Rng
  nearby : Array (Nat × Float32) := #[]
  dustPool : DustPool := {}
  dust : Array DustParticle := #[]
  sounds : Array Sound := #[]
  /-- `(x, y, style)` of the placed statue tile 567. -/
  statue : Option (Int × Int × Int) := none
  /-- The stone conversion killed the gnome: bestiary kill, `CountKillForBannersAndDropThem`, achievement 24. -/
  killCredit : Bool := false
  trace : Trace := #[]

/-! ## World helpers (restated from `OriginalZombieVariants`) -/

private def tileAt (grid : Grid) (x y : Int) : OriginalWorld.Tile :=
  if x < 0 || y < 0 || x ≥ (grid.width : Int) || y ≥ (grid.height : Int) then {}
  else grid.tileAt x.toNat y.toNat

private def solidTile (grid : Grid) (t : OriginalWorld.Tile) (allowSolidTop : Bool := false) : Bool :=
  !t.actuated && (t.id.any fun id =>
    let rule := grid.rules id
    rule.solid && (allowSolidTop || !rule.solidTop))

private def topSlope (t : OriginalWorld.Tile) : Bool :=
  t.shape == .slope 1 || t.shape == .slope 2

private def solidNoPlatforms (grid : Grid) (x y : Int) : Bool :=
  let t := tileAt grid x y
  !t.actuated && (t.id.any fun id =>
    let rule := grid.rules id
    (rule.solid || rule.solidTop) && !rule.platform)

private def solidAllowBottomSlope (grid : Grid) (x y : Int) : Bool :=
  let t := tileAt grid x y
  !t.actuated && (t.id.any fun id =>
    let rule := grid.rules id
    let frame := ((t.frame.map Prod.fst).getD (-18)).tdiv 18
    let platformTop := rule.platform &&
      ((0 ≤ frame && frame ≤ 7) || (12 ≤ frame && frame ≤ 16) || (25 ≤ frame && frame ≤ 26))
    (rule.solid || rule.solidTop) && t.shape != .halfBlock && (!topSlope t || platformTop))

/-- `WorldGen.SolidTile(i, j, false)`: active, solid, not solid-top, no half brick, no slope, not actuated;
outside the array the `IndexOutOfRangeException` is caught (false). -/
private def solidTileAt (grid : Grid) (x y : Int) : Bool :=
  if x < 0 || y < 0 || x ≥ (grid.width : Int) || y ≥ (grid.height : Int) then false
  else
    let t := tileAt grid x y
    !t.actuated && t.shape == .full && (t.id.any fun id =>
      let rule := grid.rules id
      rule.solid && !rule.solidTop)

private def grounded (grid : Grid) (n : Slime) : Bool := Id.run do
  if n.velocity.y != 0 then return false
  let left := tileIndex n.position.x
  let right := tileIndex (n.position.x + single n.width)
  let first := tileIndex (n.position.x + 8)
  let last := tileIndex (n.position.x + single n.width - 8)
  let feet := tileIndex (n.position.y + single n.height + 7)
  let head := tileIndex (n.position.y - 9)
  let mut supported := false
  for x in [first.toNat:last.toNat + 1] do
    if solidNoPlatforms grid x head then return false
    if left ≤ (x : Int) && (x : Int) ≤ right then
      let tile := tileAt grid x feet
      if !tile.actuated && (tile.id.any fun id => (grid.rules id).solid) then supported := true
  return supported

/-- `Entity.Center`: integer half sizes. -/
private def centerOf (position : Vector) (width height : Nat) : Vector :=
  ⟨position.x + single (width / 2), position.y + single (height / 2)⟩

/-- `Vector2.Length`: the squared length in `float`, `Math.Sqrt` in `double`, back to `float`. -/
private def length (v : Vector) : Float32 :=
  (v.x * v.x + v.y * v.y).toFloat.sqrt.toFloat32

/-- `Collision.CanHit(pos, w, h, pos2, w2, h2)`: both positions truncated (`Utils.ToPoint`), plus integer half
sizes, then the `Point` tile walk (`OriginalForestCritter.canHit`), as in `OriginalCavernEnemies.canHit`. -/
private def canHit (grid : Grid) (pos : Vector) (w h : Nat) (pos2 : Vector) (w2 h2 : Nat) : Bool :=
  let pt := fun (v : Vector) (dx dy : Nat) =>
    (⟨single (v.x.toInt32.toInt + (dx / 2 : Nat)), single (v.y.toInt32.toInt + (dy / 2 : Nat))⟩ : Vector)
  OriginalForestCritter.canHit grid (pt pos w h) (pt pos2 w2 h2)

/-- C# `(int)f`: truncation toward zero (the values here are inside the int range). -/
private def truncI (f : Float32) : Int := f.toInt32.toInt

/-- `>> 4` on an `int`: floor division by 16. -/
private def shr4 (i : Int) : Int := Int.fdiv i 16

/-! ## `AI_003_Gnomes_ShouldTurnToStone` -/

/-- `WorldGen.InAPlaceWithWind(Vector2, int, int)`: `ToTileCoordinates` of the corners, then the tile
scan; `DoesWindBlowAtThisHeight(y)` is `y < worldSurface`, inverted in a remix world. -/
def inAPlaceWithWind (env : Env) (position : Vector) (width height : Nat) : Bool := Id.run do
  let grid := env.world.grid
  let x := shr4 (truncI position.x)
  let y := shr4 (truncI position.y)
  let far : Vector := position + ⟨single width, single height⟩
  let w := 1 + shr4 (truncI far.x) - x
  let h := 1 + shr4 (truncI far.y) - y
  let blows := Float.ofInt y < env.world.worldSurface
  if !(if env.remixWorld then !blows else blows) then return false
  for i in [0:w.toNat] do
    for j in [0:h.toNat] do
      let tx := x + i
      let ty := y + j
      if 0 ≤ tx && tx < (grid.width : Int) && 0 ≤ ty && ty < (grid.height : Int) then
        let t := tileAt grid tx ty
        if t.liquid.any (·.amount > 0) then return false
        if t.wall > 0 && !env.allowsWind t.wall then return false
  return true

def shouldTurnToStone (env : Env) (n : Slime) : Bool :=
  if env.remixWorld then n.position.y / 16 > single ((env.world.grid.height : Int) - 350)
  else env.world.dayTime && inAPlaceWithWind env n.position n.width n.height

/-! ## The update -/

private def prepare (n : Slime) : Slime :=
  let step := (1 + n.velocity.x.abs / 3) * n.stepSpeed
  let gfx := if n.gfxOffY > 0 then max 0 (n.gfxOffY - step)
    else if n.gfxOffY < 0 then min 0 (n.gfxOffY + step) else n.gfxOffY
  { n with
    soundDelay := if n.soundDelay > 0 then n.soundDelay - 1 else n.soundDelay
    oldTarget := n.target, oldDirection := n.direction, oldDirectionY := n.directionY
    gfxOffY := max (-16) (min 16 gfx) }

/-- IL_0000 … IL_0045: a target standing on the same floor line points `directionY` up. -/
private def sameFloor (players : Array OriginalGreenSlime.Player) (n : Slime) : Slime :=
  let target := OriginalGreenSlime.playerAt players n.target
  if target.position.y + single target.height == n.position.y + single n.height then
    { n with directionY := -1 } else n

/-- One `Dust.NewDust(position, width, height, 43, 0, 0, 254, Color.White, 0.5)` and `velocity *= 0.2`. -/
private def stoneDust (n : Slime) (pool : DustPool) (rng : Rng) (dust : Array DustParticle) :
    DustPool × Rng × Array DustParticle :=
  let request : DustRequest := { position := n.position, width := n.width, height := n.height, typeId := 43
                                 alpha := 254, color := 0xFFFFFFFF, scale := 0.5 }
  let (pool, particle, random) := pool.create request ⟨rng.table, rng.inext⟩
  let (table, inext) := random.state
  let dust := match particle with
    | some p => dust.push { p with velocity := ⟨p.velocity.x * 0.2, p.velocity.y * 0.2⟩ }
    | none => dust
  (pool, { table, inext }, dust)

/-- The stone block (IL_0057 … IL_024f). `none`: the AI goes on; `some`: the gnome became a statue. -/
private def turnToStone (callees : Callees) (env : Env) (n : Slime) (pool : DustPool) (rng : Rng) (trace : Trace) :
    Option (Int × Int × Int) × DustPool × Rng × Array DustParticle × Trace := Id.run do
  let center := centerOf n.position n.width n.height
  let x := truncI (center.x / 16)
  let y := truncI ((n.position.y + single n.height) / 16)
  let (pool, rng, dust) := stoneDust n pool rng #[]
  if !solidAllowBottomSlope env.world.grid x y then
    return (none, pool, rng, dust, trace.push "stone:air")
  let mut pool := pool
  let mut rng := rng
  let mut dust := dust
  for _ in [0:5] do
    (pool, rng, dust) := stoneDust n pool rng dust
  if !callees.canPlaceStatue x (y - 1) n.direction then
    return (none, pool, rng, dust, trace.push "stone:noPlace")
  let (style, drawn) := rng.next 5
  if !callees.placeStatue x (y - 1) (style : Int) then
    return (none, pool, drawn, dust, trace.push "stone:placeFail")
  return (some (x, y - 1, (style : Int)), pool, drawn, dust, trace.push "stone:placed")

/-- The stuck counter `ai[3]` (as `zombieStuck`). -/
private def stuck (players : Array OriginalGreenSlime.Player) (n : Slime) : Slime :=
  let vx := n.velocity.x
  let reversed := n.velocity.y == 0 &&
    ((vx > 0 && n.direction < 0) || (vx < 0 && n.direction > 0))
  let counter := if n.position.x == n.oldPosition.x || n.ai3 ≥ 60 || reversed then n.ai3 + 1
    else if vx.abs.toFloat > 0.9 && n.ai3 > 0 then n.ai3 - 1 else n.ai3
  let p := OriginalGreenSlime.playerAt players n.target
  let x := n.position.x.toInt32.toInt
  let y := n.position.y.toInt32.toInt
  let px := p.position.x.toInt32.toInt
  let py := p.position.y.toInt32.toInt
  let overlaps := x < px + p.width && px < x + n.width && y < py + p.height && py < y + n.height
  { n with ai3 := if counter > 600 || n.justHit || overlaps then 0 else counter }

/-- IL_4895 … IL_49f1. `true` in the result: the AI returned (the far branch). -/
private def lineOfSight (env : Env) (players : Array OriginalGreenSlime.Player) (n : Slime) (trace : Trace) :
    Slime × Bool × Trace :=
  if n.target ≥ 255 then (n, false, trace.push "los:none")
  else
    let p := OriginalGreenSlime.playerAt players n.target
    let own := centerOf n.position n.width n.height
    let theirs := centerOf p.position p.width p.height
    if !env.remixWorld && !canHit env.world.grid n.position n.width n.height p.position p.width p.height then
      let n := { n with ai3 := 60, directionY := -1 }
      if shouldTurnToStone env n then (n, false, trace.push "los:blocked")
      else if !(length ⟨own.x - theirs.x, own.y - theirs.y⟩ > 500) then (n, false, trace.push "los:near")
      else
        let vx := n.velocity.x * 0.95
        let zero := vx.toFloat > -0.1 && vx.toFloat < 0.1
        (if zero then { n with velocity.x := 0 } else { n with velocity.x := vx }, true,
          trace.push (if zero then "los:farZero" else "los:far"))
    else if theirs.y > own.y - 128 then ({ n with ai3 := 0 }, false, trace.push "los:seenBelow")
    else (n, false, trace.push "los:seenAbove")

private def track (players : Array OriginalGreenSlime.Player) (n : Slime) : Slime :=
  let n := OriginalGreenSlime.targetClosest players n
  let target := OriginalGreenSlime.playerAt players n.target
  if n.directionY > 0 && target.center.y ≤ n.position.y + single n.height then
    { n with directionY := -1 }
  else n

/-- IL_49f2 …: `NotDiscouraged(624)` is true and 624 is exempt from `EncourageDespawn`. -/
private def seek (players : Array OriginalGreenSlime.Player) (n : Slime) (trace : Trace) : Slime × Trace :=
  if n.ai3 < 60 then (track players n, trace.push "seek:track")
  else
    let (n, trace) := if n.velocity.x != 0 then ({ n with ai0 := 0 }, trace.push "seek:wander")
      else if n.velocity.y != 0 then (n, trace.push "seek:wander")
      else if n.ai0 + 1 < 2 then ({ n with ai0 := n.ai0 + 1 }, trace.push "seek:wander")
      else ({ n with direction := -n.direction, spriteDirection := -n.direction, ai0 := 0 }, trace.push "seek:flip")
    if n.direction == 0 then ({ n with direction := 1 }, trace.push "seek:dir0") else (n, trace)

/-- IL_7aa9 … IL_7d73 with `V_172 = 2.5`. -/
private def accelerate (n : Slime) (trace : Trace) : Slime × Trace :=
  let cap : Float32 := 2.5
  let vx := n.velocity.x
  if vx < -cap || vx > cap then
    if n.velocity.y == 0 then ({ n with velocity := ⟨vx * 0.8, n.velocity.y * 0.8⟩ }, trace.push "accel:over")
    else (n, trace.push "accel:over")
  else if n.direction == 1 && vx < cap then ({ n with velocity.x := min cap (vx + 0.07) }, trace.push "accel:right")
  else if n.direction == -1 && vx > -cap then ({ n with velocity.x := max (-cap) (vx - 0.07) }, trace.push "accel:left")
  else (n, trace.push "accel:none")

private def stepUp (grid : Grid) (n : Slime) : Slime := Id.run do
  if n.velocity.y < 0 then return n
  let direction : Int := if n.velocity.x < 0 then -1 else if n.velocity.x > 0 then 1 else 0
  let nextX := n.position.x + n.velocity.x
  let half : Int := n.width / 2
  let x := tileIndex (nextX + single half + single ((half + 1) * direction))
  let bottom := n.position.y + single n.height
  let y := tileIndex (bottom - 1)
  if x < 4 || y < 4 || x ≥ (grid.width : Int) - 4 || y ≥ (grid.height : Int) - 4 then return n
  let left := single (x * 16)
  if left ≥ nextX + single n.width || left + 16 ≤ nextX then return n
  let atY := tileAt grid x
  let ahead := atY y
  let above := atY (y - 1)
  let upperHalf := above.id.isSome && !above.actuated && above.shape == .halfBlock
  let ledge := solidTile grid ahead && !topSlope ahead && !topSlope above
  if !ledge && !upperHalf then return n
  if solidTile grid above && (!upperHalf || solidTile grid (atY (y - 4))) then return n
  if solidTile grid (atY (y - 2)) || solidTile grid (atY (y - 3)) ||
      solidTile grid (tileAt grid (x - direction) (y - 3)) true then return n
  let surface : Float32 := single (y * 16) + (if ahead.shape == .halfBlock then 8 else 0) -
    (if above.shape == .halfBlock then 8 else 0)
  let rise := bottom - surface
  if rise ≤ 0 || rise > 16.1 then return n
  return { n with
    position.y := surface - single n.height
    gfxOffY := n.gfxOffY + rise
    stepSpeed := if rise < 9 then 1 else 2 }

/-- The grounded jump (IL_d9af …) without door knocking, with the 624 wall rule (IL_da96 … IL_db1d). -/
private def jump (grid : Grid) (n : Slime) (trace : Trace) : Slime × Trace := Id.run do
  let x := tileIndex (n.position.x + single (n.width / 2) + single (15 * n.direction))
  let bottom := n.position.y + single n.height
  let y := tileIndex (bottom - 15)
  unless (n.spriteDirection == -1 && n.velocity.x < 0) ||
      (n.spriteDirection == 1 && n.velocity.x > 0) do return (n, trace.push "jump:wrongWay")
  -- the `height >= 32` branch (IL_d9e5 …, -8/-7) is never taken: the gnome is 30 px tall
  if solidNoPlatforms grid x (y - 1) then
    let n := { n with velocity.y := -8 }
    let feet := (truncI (n.position.y + single n.height)).tdiv 16
    let column := (truncI (centerOf n.position n.width n.height).x).tdiv 16
    if solidTileAt grid column (feet - 8) then
      let direction := n.direction * -1
      return ({ n with direction, spriteDirection := direction, velocity.x := single (3 * direction), netUpdate := true },
        trace.push "jump:turn")
    return ({ n with netUpdate := true }, trace.push "jump:wall")
  if bottom - single (y * 16) > 20 && !topSlope (tileAt grid x y) && solidNoPlatforms grid x y then
    return ({ n with velocity.y := -5, netUpdate := true }, trace.push "jump:ledge")
  if n.directionY < 0 && !solidAllowBottomSlope grid x (y + 1) &&
      !solidAllowBottomSlope grid (x + n.direction) (y + 1) then
    return ({ n with velocity := ⟨n.velocity.x * 1.5, -8⟩, netUpdate := true }, trace.push "jump:gap")
  return (n, trace.push "jump:none")

private def move (grid : Grid) (gravity : Float32) (n : Slime) : Slime :=
  let fallThrough := n.directionY == 1
  let velocity := OriginalCollision.walkDownSlope grid n.position n.velocity n.width n.height gravity
  let hit := OriginalCollision.tileCollision grid n.position velocity n.width n.height
    { fallThrough, fall2 := fallThrough, hoik := true }
  let displacement := if hit.hitAbove then { hit.displacement with y := 0.01 } else hit.displacement
  let physical : Vector := if n.wet then
    ⟨if displacement.x != velocity.x then displacement.x else displacement.x * 0.5,
     if displacement.y != velocity.y then displacement.y else displacement.y * 0.5⟩ else displacement
  let position := n.position + physical
  let slope := OriginalCollision.slopeCollision grid position displacement n.width n.height
    (fallThrough || n.stairFall)
  let dy := slope.position.y - position.y
  let step := slope.stair && dy.abs > 8
  { n with
    position := slope.position + ⟨0, 0⟩, velocity := slope.velocity
    oldPosition := n.position, oldVelocity := velocity, oldDirection := n.direction
    collideX := velocity.x != displacement.x, collideY := velocity.y != displacement.y
    stairFall := fallThrough || slope.stairFall
    gfxOffY := if step then n.gfxOffY - dy else n.gfxOffY
    stepSpeed := if step then 2 else n.stepSpeed }

/-- Ordinary water transitions in `Collision_WaterCollision` (as in the zombie port). -/
private def waterContact (grid : Grid) (enemy : Enemy) (pool : DustPool) (rng : Rng) :
    Except String (Enemy × DustPool × Rng × Array DustParticle × Array Sound) := do
  let n := enemy.body
  let hit := OriginalPlayerWet.wetCollision grid n.position n.width n.height
  if hit.honey || hit.shimmer || enemy.honeyWet || enemy.shimmerWet || enemy.lavaWet ||
      OriginalPlayerLiquidHealth.lavaCollision grid n.position n.width n.height then
    throw "NPC honey/shimmer/lava collision"
  let changed := hit.wet != n.wet
  let splash := changed && enemy.wetCount == 0
  let leaving := n.wet && !hit.wet
  let n := { n with wet := hit.wet, velocity.x := if leaving then n.velocity.x * 0.5 else n.velocity.x }
  let mut pool := pool
  let mut random : UnifiedRandom := ⟨rng.table, rng.inext⟩
  let mut particles := #[]
  if splash then
    for _ in [:30] do
      let request : DustRequest := {
        position := ⟨n.position.x - 6, n.position.y + single (n.height / 2) - 8⟩
        width := n.width + 12, height := 24, typeId := 33 }
      let (nextPool, particle, nextRandom) := pool.create request random
      pool := nextPool
      random := nextRandom
      if let some p := particle then
        particles := particles.push { p with
          velocity := ⟨(p.velocity.x * 0.5) * 2.5, (p.velocity.y * 0.5 + 1) - 4⟩
          request := { p.request with alpha := 100 }, scale := p.scale * 0.8, noGravity := true }
  let (table, inext) := random.state
  let sounds : Array Sound := if splash && !enemy.noGravity then
    #[{ typeId := 19, style := 0, position := n.position }] else #[]
  return ({ enemy with body := n, wetCount := if splash then 9 else enemy.wetCount - 1 }, pool, { table, inext }, particles, sounds)

/-- `FindFrame` for 624 (IL_15714 … IL_15856); `h` is the frame height. -/
def findFrame (h : Int) (n : Slime) (trace : Trace) : Slime × Trace :=
  let n := if n.velocity.y == 0 then { n with spriteDirection := n.direction } else n
  if n.velocity.x == 0 && n.velocity.y == 0 then ({ n with frameCounter := 0, frameY := 0 }, trace.push "frame:idle")
  else if n.velocity.y < 0 then ({ n with frameCounter := 0, frameY := 9 * h }, trace.push "frame:rise")
  else if n.velocity.y > 0 then ({ n with frameCounter := 0, frameY := 10 * h }, trace.push "frame:fall")
  else
    let counter := n.frameCounter + n.velocity.x.abs.toFloat
    if !(counter > 8) then ({ n with frameCounter := counter }, trace.push "frame:walk")
    else
      let row := n.frameY.tdiv h + 1
      let (row, tag) := if row > 8 then (1, "frame:wrap") else (row, "frame:advance")
      ({ n with frameCounter := counter - 8, frameY := row * h }, trace.push tag)

/-- One `NPC.UpdateNPC` of an active gnome (Classic, single player). -/
def update (callees : Callees) (env : Env) (players : Array OriginalGreenSlime.Player)
    (rng : Rng) (enemy : Enemy) (pool : DustPool := {}) : Except String Step := do
  if !enemy.body.active then return { enemy, rng, dustPool := pool }
  if enemy.npcType != 624 then throw s!"not a gnome: {enemy.npcType}"
  if enemy.noTileCollide || enemy.noGravity then throw "unsupported NPC collision flags"
  if enemy.body.life ≤ 0 then
    return { enemy := { enemy with body := { enemy.body with active := false, netUpdate := false, justHit := false } }, rng, dustPool := pool }
  let world := env.world
  let (gravity, maxFall) := if enemy.body.wet then (0.2, 7) else OriginalGreenSlime.gravityFor world enemy.body
  let mut n := prepare enemy.body
  -- AI_003_Fighters
  n := sameFloor players n
  let mut trace : Trace := #[]
  let mut pool := pool
  let mut rng := rng
  let mut dust : Array DustParticle := #[]
  let mut statue : Option (Int × Int × Int) := none
  if shouldTurnToStone env n then
    if env.remixWorld then trace := trace.push "stone:remix"
    let (placed, pool', rng', dust', trace') := turnToStone callees env n pool rng trace
    pool := pool'
    rng := rng'
    dust := dust'
    trace := trace'
    if let some spot := placed then
      statue := some spot
      n := { n with life := 0, active := false }
  else trace := trace.push "stone:no"
  let mut returned := statue.isSome
  if !returned then
    n := stuck players n
    let (n', far, trace') := lineOfSight env players n trace
    n := n'
    trace := trace'
    returned := far
  if !returned then
    let (n1, t) := seek players n trace
    let (n2, t) := accelerate n1 t
    let canJump := grounded world.grid n2
    let n3 := stepUp world.grid n2
    let (n4, t) := if canJump then jump world.grid n3 t else (n3, t.push "jump:notGround")
    n := n4
    trace := t
  -- UpdateNPC after AI()
  let p := n
  let p := { p with immune := p.immune.map fun value => if value > 0 then value - 1 else value }
  let p := { p with velocity.y := min maxFall (p.velocity.y + gravity) }
  let p := if p.velocity.x.toFloat < 0.005 && p.velocity.x.toFloat > -0.005 then { p with velocity.x := 0 } else p
  let velocity := OriginalCollision.walkDownSlope world.grid p.position p.velocity p.width p.height gravity
  let (wetEnemy, pool', rng', splashDust, splashSounds) ←
    waterContact world.grid { enemy with body := { p with velocity } } pool rng
  let p := move world.grid gravity wetEnemy.body
  let (p, trace') := findFrame env.frameHeight p trace
  -- `CheckActive` only for a still active NPC (after the statue the tail runs without it)
  let (p, nearby) := if p.active then OriginalGreenSlime.checkActive world players p else (p, #[])
  let p := { p with netUpdate := false, justHit := false }
  return { enemy := { wetEnemy with body := p }, nearby, rng := rng', dustPool := pool'
           dust := dust ++ splashDust, sounds := splashSounds, statue, killCredit := statue.isSome, trace := trace' }

end Lean4Terria.OriginalGnome.Ai
