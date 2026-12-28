using System;
using System.Collections.Generic;
using System.Linq;
using System.Reflection;
using System.Reflection.Emit;

// Registry exporter (not a leaf): dumps ID tables (NPC incl. negative netIDs, projectiles, items) with the key
// SetDefaults fields, method inventories of the core types, aiStyle -> method dispatch scanned from the IL of
// NPC.AI / Projectile.AI, and ordered callee lists of the main system entry points.
// Read-only use of the original: SetDefaults on fresh objects, reflection, GetILAsByteArray. Floats as bits.
static partial class Probe
{
    const bool NeedsWorldInit = true;

    static readonly string[] CoreTypes = {
        "Terraria.NPC", "Terraria.Projectile", "Terraria.Player", "Terraria.Item", "Terraria.WorldGen", "Terraria.Main",
        "Terraria.Lighting", "Terraria.Liquid", "Terraria.Collision", "Terraria.Dust", "Terraria.Gore", "Terraria.Wiring",
        "Terraria.Chest", "Terraria.Recipe", "Terraria.Mount", "Terraria.Rain", "Terraria.Cloud", "Terraria.Star",
        "Terraria.Sign", "Terraria.Tile", "Terraria.Map.WorldMap", "Terraria.IO.WorldFile", "Terraria.IO.PlayerFileData",
        "Terraria.Player+SavedPlayerDataWithAnnoyingRules", "Terraria.GameContent.Events.Sandstorm",
        "Terraria.GameContent.Events.DD2Event", "Terraria.Main+CurrentFrameFlags", "Terraria.Utilities.UnifiedRandom",
        "Terraria.GameContent.ItemDropRules.ItemDropDatabase", "Terraria.GameContent.ShopHelper", "Terraria.WorldBuilding.WorldGenerator",
        "Terraria.ItemSlot", "Terraria.UI.ItemSorting", "Terraria.Minecart", "Terraria.Framing", "Terraria.Animation",
        "Terraria.CombatText", "Terraria.PopupText", "Terraria.Lang", "Terraria.NPCSpawnParams",
        "Terraria.WorldGen+<>c", "Terraria.NPC+<>c", "Terraria.Projectile+<>c", "Terraria.Player+<>c",
    };

    static readonly string[][] CallLists = {
        new[] {"Terraria.Player", "Update"}, new[] {"Terraria.Player", "ItemCheck"}, new[] {"Terraria.Player", "ItemCheck_Inner"},
        new[] {"Terraria.Player", "UpdateEquips"}, new[] {"Terraria.Player", "ResetEffects"}, new[] {"Terraria.Player", "UpdateBuffs"},
        new[] {"Terraria.Main", "DoUpdate"}, new[] {"Terraria.Main", "DoUpdateInWorld"}, new[] {"Terraria.Main", "UpdateTime"},
        new[] {"Terraria.Main", "DoDraw"}, new[] {"Terraria.Main", "DrawInterface"}, new[] {"Terraria.Main", "UpdateWeather"},
        new[] {"Terraria.WorldGen", "GenerateWorld"}, new[] {"Terraria.WorldGen", "AddPasses"}, new[] {"Terraria.WorldGen", "UpdateWorld"},
        new[] {"Terraria.WorldGen", "UpdateWorld_Inner"}, new[] {"Terraria.WorldGen", "playWorldCallBack"},
        new[] {"Terraria.NPC", "UpdateNPC"}, new[] {"Terraria.NPC", "UpdateNPC_Inner"}, new[] {"Terraria.NPC", "SpawnNPC"},
        new[] {"Terraria.NPC", "AI"}, new[] {"Terraria.NPC", "VanillaAI"}, new[] {"Terraria.Projectile", "Update"},
        new[] {"Terraria.Projectile", "AI"}, new[] {"Terraria.Projectile", "VanillaAI"},
    };

    static IEnumerable<Dictionary<string, object>> Generate()
    {
        yield return new Dictionary<string, object> { ["kind"] = "counts" };
        int npcCount = I(SF("Terraria.ID.NPCID", "Count").ToString());
        for (int i = -120; i < npcCount; i++) yield return new Dictionary<string, object> { ["kind"] = "npc", ["id"] = i };
        int projCount = I(SF("Terraria.ID.ProjectileID", "Count").ToString());
        for (int i = 0; i < projCount; i++) yield return new Dictionary<string, object> { ["kind"] = "proj", ["id"] = i };
        int itemCount = I(SF("Terraria.ID.ItemID", "Count").ToString());
        for (int i = 0; i < itemCount; i++) yield return new Dictionary<string, object> { ["kind"] = "item", ["id"] = i };
        foreach (var t in CoreTypes) yield return new Dictionary<string, object> { ["kind"] = "methods", ["type"] = t };
        yield return new Dictionary<string, object> { ["kind"] = "subclasses", ["type"] = "Terraria.WorldBuilding.GenPass" };
        yield return new Dictionary<string, object> { ["kind"] = "aidispatch", ["type"] = "Terraria.NPC" };
        yield return new Dictionary<string, object> { ["kind"] = "aidispatch", ["type"] = "Terraria.Projectile" };
        foreach (var c in CallLists) yield return new Dictionary<string, object> { ["kind"] = "calls", ["type"] = c[0], ["method"] = c[1] };
        foreach (var tn in new[] { "Terraria.NPC", "Terraria.Projectile" })
            foreach (var n in T(tn).GetMethods(F | BindingFlags.DeclaredOnly).Select(m => m.Name).Where(n => n.StartsWith("AI_")).Distinct().OrderBy(n => n, StringComparer.Ordinal))
                yield return new Dictionary<string, object> { ["kind"] = "calls", ["type"] = tn, ["method"] = n };
        foreach (var n in new[] { "TileRunner", "Caverer", "Mountinater", "CloudLake", "SonOfLakinater", "Pyramid", "DirtyRockRunner", "WavyCaverer", "CaveOpenater", "Cavinator", "ShimmerMakeBiome", "oceanCave", "TuneOceanDepth", "SpreadGrass", "PlaceTile", "KillTile", "SquareTileFrame", "MakeDungeon", "GrowLivingTree", "AddBuriedChest", "PlaceChest", "GrowTree", "PlaceAltar", "Spread" })
            yield return new Dictionary<string, object> { ["kind"] = "calls", ["type"] = "Terraria.WorldGen", ["method"] = n };
    }

    static object GV(object o, string n)
    {
        for (var c = o.GetType(); c != null; c = c.BaseType)
        {
            var f = c.GetField(n, F | BindingFlags.DeclaredOnly); if (f != null) return f.GetValue(o);
            var p = c.GetProperty(n, F | BindingFlags.DeclaredOnly); if (p != null && p.GetIndexParameters().Length == 0) return p.GetValue(o);
        }
        return null;
    }
    static object Norm(object v)
    {
        switch (v)
        {
            case null: return null;
            case float f: return new Dictionary<string, object> { ["f32"] = Bits(f) };
            case double d: return new Dictionary<string, object> { ["f64"] = Bits(d) };
            case bool b: return b;
            case string s: return s;
            case Enum e: return e.ToString();
            case byte _: case sbyte _: case short _: case ushort _: case int _: case long _: case uint _: return Convert.ToInt64(v);
            default: return v.ToString();
        }
    }
    static Dictionary<string, object> Pick(object o, string[] names)
    {
        var d = new Dictionary<string, object>();
        foreach (var n in names) { try { d[n] = Norm(GV(o, n)); } catch (Exception e) { d[n] = "!" + e.GetType().Name; } }
        return d;
    }

    static readonly string[] NpcFields = { "type", "netID", "aiStyle", "width", "height", "damage", "defense", "lifeMax",
        "knockBackResist", "scale", "value", "boss", "townNPC", "friendly", "noGravity", "noTileCollide", "catchItem",
        "npcSlots", "lavaImmune", "rarity", "behindTiles", "dontTakeDamage", "alpha", "color", "HitSound", "DeathSound", "banner" };
    static readonly string[] ProjFields = { "type", "aiStyle", "width", "height", "friendly", "hostile", "penetrate",
        "timeLeft", "tileCollide", "ignoreWater", "extraUpdates", "light", "scale", "alpha", "DamageType", "minion", "arrow",
        "magic", "ranged", "melee", "aiStyle", "usesLocalNPCImmunity", "netImportant", "ownerHitCheck", "hide", "trap" };
    static readonly string[] ItemFields = { "type", "netID", "useStyle", "holdStyle", "useTime", "useAnimation", "damage",
        "knockBack", "crit", "mana", "pick", "axe", "hammer", "tileBoost", "createTile", "placeStyle", "createWall", "shoot",
        "shootSpeed", "ammo", "useAmmo", "maxStack", "consumable", "accessory", "headSlot", "bodySlot", "legSlot",
        "rare", "value", "buffType", "buffTime", "healLife", "healMana", "potion", "material", "makeNPC", "fishingPole",
        "bait", "noMelee", "channel", "autoReuse", "DamageType", "width", "height", "defense", "vanity", "questItem", "notAmmo" };

    static Dictionary<string, object> Case(Dictionary<string, object> c)
    {
        var kind = (string)c["kind"];
        switch (kind)
        {
            case "counts":
            {
                var d = new Dictionary<string, object>();
                foreach (var t in new[] { "NPCID", "ProjectileID", "ItemID", "TileID", "WallID", "BuffID", "DustID", "GoreID", "ArmorIDs+Head" })
                {
                    try { d[t] = SF("Terraria.ID." + t, "Count").ToString(); } catch (Exception e) { d[t] = "!" + e.GetType().Name; }
                }
                var asm = Game.GetName(); d["assembly"] = asm.Name + " " + asm.Version;
                return d;
            }
            case "npc":
            {
                int id = I(c["id"]);
                var npc = New(T("Terraria.NPC"));
                var sd = T("Terraria.NPC").GetMethods(F).Where(m => m.Name == "SetDefaults").OrderBy(m => m.GetParameters().Length).First();
                var args = sd.GetParameters().Select((p, k) => k == 0 ? (object)id : (p.ParameterType.IsValueType ? Activator.CreateInstance(p.ParameterType) : null)).ToArray();
                // NPCSpawnParams default(struct) is what SetDefaults(int) passes too
                try { sd.Invoke(npc, args); }
                catch (TargetInvocationException e) { return new Dictionary<string, object> { ["throws"] = e.InnerException.GetType().FullName }; }
                var d = Pick(npc, NpcFields);
                Names(d, "NPCID", "NPCName", id);
                return d;
            }
            case "proj":
            {
                int id = I(c["id"]);
                var p = New(T("Terraria.Projectile"));
                Invoke1(p, "SetDefaults", id);
                var d = Pick(p, ProjFields);
                Names(d, "ProjectileID", "ProjectileName", id);
                return d;
            }
            case "item":
            {
                int id = I(c["id"]);
                var it = New(T("Terraria.Item"));
                Invoke1(it, "SetDefaults", id);
                var d = Pick(it, ItemFields);
                Names(d, "ItemID", "ItemName", id);
                return d;
            }
            case "methods":
            {
                var t = Game.GetType((string)c["type"], false);
                if (t == null) return new Dictionary<string, object> { ["missing"] = true };
                return new Dictionary<string, object> { ["methods"] = MethodList(t) };
            }
            case "aidispatch": return AiDispatch(T((string)c["type"]));
            case "subclasses":
            {
                var b = T((string)c["type"]); var d = new Dictionary<string, object>();
                foreach (var t in Game.GetTypes().Where(x => x != b && b.IsAssignableFrom(x)).OrderBy(x => x.FullName))
                    d[t.FullName] = MethodList(t);
                return d;
            }
            case "calls":
            {
                var t = T((string)c["type"]);
                var ms = t.GetMethods(F | BindingFlags.DeclaredOnly).Where(m => m.Name == (string)c["method"]).ToList();
                if (ms.Count == 0) return new Dictionary<string, object> { ["missing"] = true };
                var outl = new List<object>();
                foreach (var m in ms)
                {
                    var seen = new List<string>();
                    foreach (var ins in Decode(m))
                        if (ins.Arg is MethodBase mb) { var n = Name(mb); if (!seen.Contains(n)) seen.Add(n); }
                    outl.Add(new Dictionary<string, object> { ["sig"] = string.Join(",", m.GetParameters().Select(p => p.ParameterType.Name)), ["token"] = m.MetadataToken, ["callees"] = seen });
                }
                return new Dictionary<string, object> { ["overloads"] = outl };
            }
        }
        throw new ArgumentException(kind);
    }

    // shortest SetDefaults overload whose first parameter is int; remaining parameters get their declared defaults
    static void Invoke1(object o, string name, int id)
    {
        var m = o.GetType().GetMethods(F).Where(x => x.Name == name && x.GetParameters().Length > 0 && x.GetParameters()[0].ParameterType == typeof(int))
            .OrderBy(x => x.GetParameters().Length).First();
        var a = m.GetParameters().Select((p, k) => k == 0 ? (object)id : p.HasDefaultValue ? p.DefaultValue : (p.ParameterType.IsValueType ? Activator.CreateInstance(p.ParameterType) : null)).ToArray();
        m.Invoke(o, a);
    }
    static void Names(Dictionary<string, object> d, string idClass, string langPrefix, int id)
    {
        string key = null;
        try
        {
            var search = SF("Terraria.ID." + idClass, "Search");
            var gn = search.GetType().GetMethod("GetName", new[] { typeof(int) });
            key = (string)gn.Invoke(search, new object[] { id });
        }
        catch (Exception e) { d["internalName"] = "!" + (e.InnerException ?? e).GetType().Name; }
        if (key != null)
        {
            d["internalName"] = key;
            try
            {
                var lang = T("Terraria.Localization.Language");
                d["name"] = (string)lang.GetMethod("GetTextValue", new[] { typeof(string) }).Invoke(null, new object[] { langPrefix + "." + key });
            }
            catch (Exception e) { d["name"] = "!" + (e.InnerException ?? e).GetType().Name; }
        }
    }

    static List<object> MethodList(Type t)
    {
        var list = new List<object>();
        foreach (var m in t.GetMethods(F | BindingFlags.DeclaredOnly).Cast<MethodBase>().Concat(t.GetConstructors(F | BindingFlags.DeclaredOnly)))
        {
            byte[] il = null; try { il = m.GetMethodBody()?.GetILAsByteArray(); } catch { }
            var d = new Dictionary<string, object> {
                ["name"] = m.Name, ["token"] = m.MetadataToken, ["static"] = m.IsStatic,
                ["sig"] = string.Join(",", m.GetParameters().Select(p => p.ParameterType.Name)), ["ilBytes"] = il?.Length ?? 0 };
            if (il != null && il.Length > 0)
            {
                int instr = 0, floatOps = 0, mathCalls = 0, randCalls = 0, calls = 0;
                try
                {
                    foreach (var x in Decode(m))
                    {
                        instr++;
                        var n = x.Op.Name;
                        if (n == "ldc.r4" || n == "ldc.r8" || n.StartsWith("conv.r")) floatOps++;
                        if (x.Arg is FieldInfo fi && (fi.FieldType == typeof(float) || fi.FieldType == typeof(double))) floatOps++;
                        if (x.Arg is MethodBase mb)
                        {
                            calls++;
                            var dt = mb.DeclaringType?.Name ?? "";
                            if (dt == "Math" || dt == "MathF" || dt == "MathHelper" || dt == "Vector2" || dt == "Utils") mathCalls++;
                            if (dt == "UnifiedRandom") randCalls++;
                        }
                    }
                }
                catch { d["decodeError"] = true; }
                d["instructions"] = instr; d["floatOps"] = floatOps; d["mathCalls"] = mathCalls; d["randCalls"] = randCalls; d["calls"] = calls;
            }
            list.Add(d);
        }
        return list;
    }

    static string Name(MethodBase mb) => (mb.DeclaringType == null ? "" : mb.DeclaringType.FullName.Replace("Terraria.", "")) + "::" + mb.Name;

    struct Ins { public int Off; public OpCode Op; public object Arg; public int Next; }
    static Dictionary<short, OpCode> Ops;
    static List<Ins> Decode(MethodBase m)
    {
        if (Ops == null)
        {
            Ops = new Dictionary<short, OpCode>();
            foreach (var f in typeof(OpCodes).GetFields(BindingFlags.Public | BindingFlags.Static)) { var o = (OpCode)f.GetValue(null); Ops[o.Value] = o; }
        }
        var il = m.GetMethodBody()?.GetILAsByteArray() ?? new byte[0];
        var mod = m.Module; var res = new List<Ins>();
        int p = 0;
        while (p < il.Length)
        {
            int off = p; int v = il[p++]; if (v == 0xFE) v = 0xFE00 | il[p++];
            var op = Ops[unchecked((short)v)]; object arg = null;
            switch (op.OperandType)
            {
                case OperandType.InlineNone: break;
                case OperandType.ShortInlineBrTarget: arg = p + 1 + (sbyte)il[p]; p += 1; break;
                case OperandType.ShortInlineI: arg = op == OpCodes.Ldc_I4_S ? (int)(sbyte)il[p] : (int)il[p]; p += 1; break;
                case OperandType.ShortInlineVar: p += 1; break;
                case OperandType.InlineBrTarget: arg = p + 4 + BitConverter.ToInt32(il, p); p += 4; break;
                case OperandType.InlineI: arg = BitConverter.ToInt32(il, p); p += 4; break;
                case OperandType.InlineI8: case OperandType.InlineR: p += 8; break;
                case OperandType.ShortInlineR: p += 4; break;
                case OperandType.InlineVar: p += 2; break;
                case OperandType.InlineSwitch:
                {
                    int n = BitConverter.ToInt32(il, p); p += 4; int b = p + 4 * n; var t = new int[n];
                    for (int i = 0; i < n; i++) t[i] = b + BitConverter.ToInt32(il, p + 4 * i);
                    p = b; arg = t; break;
                }
                case OperandType.InlineMethod:
                {
                    int tok = BitConverter.ToInt32(il, p); p += 4;
                    try { arg = mod.ResolveMethod(tok); } catch { arg = tok; } break;
                }
                case OperandType.InlineField:
                {
                    int tok = BitConverter.ToInt32(il, p); p += 4;
                    try { arg = mod.ResolveField(tok); } catch { arg = tok; } break;
                }
                default: p += 4; break;
            }
            res.Add(new Ins { Off = off, Op = op, Arg = arg, Next = p });
        }
        return res;
    }
    static int? LdcValue(Ins i)
    {
        if (i.Op == OpCodes.Ldc_I4 || i.Op == OpCodes.Ldc_I4_S) return (int)i.Arg;
        var n = i.Op.Name; if (n.StartsWith("ldc.i4.") && n.Length == 8 && char.IsDigit(n[7])) return n[7] - '0';
        if (n == "ldc.i4.m1") return -1; return null;
    }

    // Heuristic: regions guarded by `ldfld aiStyle; ldc N; bne/beq` or `ldfld aiStyle; [ldc k; sub]; switch`.
    static Dictionary<string, object> AiDispatch(Type t)
    {
        var outl = new Dictionary<string, object>();
        foreach (var mname in new[] { "AI", "VanillaAI" })
        {
            var m = t.GetMethods(F | BindingFlags.DeclaredOnly).FirstOrDefault(x => x.Name == mname && x.GetParameters().Length == 0);
            if (m == null) continue;
            var ins = Decode(m);
            var starts = new List<Tuple<int, int, int>>(); // style, start, end(-1 = up to next start)
            for (int k = 0; k + 2 < ins.Count; k++)
            {
                if (!(ins[k].Arg is FieldInfo fi) || fi.Name != "aiStyle" || ins[k].Op != OpCodes.Ldfld) continue;
                var c1 = LdcValue(ins[k + 1]);
                if (c1.HasValue)
                {
                    var br = ins[k + 2]; var bn = br.Op.Name;
                    if (bn.StartsWith("bne")) starts.Add(Tuple.Create(c1.Value, br.Next, (int)br.Arg));
                    else if (bn.StartsWith("beq")) starts.Add(Tuple.Create(c1.Value, (int)br.Arg, -1));
                    else if (br.Op == OpCodes.Sub && k + 3 < ins.Count && ins[k + 3].Op == OpCodes.Switch)
                    { var tg = (int[])ins[k + 3].Arg; for (int s = 0; s < tg.Length; s++) starts.Add(Tuple.Create(c1.Value + s, tg[s], -1)); }
                }
                else if (ins[k + 1].Op == OpCodes.Switch)
                { var tg = (int[])ins[k + 1].Arg; for (int s = 0; s < tg.Length; s++) starts.Add(Tuple.Create(s, tg[s], -1)); }
            }
            var offs = starts.Select(s => s.Item2).Distinct().OrderBy(x => x).ToList();
            var styles = new Dictionary<string, object>();
            foreach (var s in starts)
            {
                int end = s.Item3;
                var nxt = offs.FirstOrDefault(o => o > s.Item2); if (nxt == 0) nxt = int.MaxValue;
                if (end < 0 || end > nxt) end = Math.Min(end < 0 ? int.MaxValue : end, nxt);
                var callees = new List<string>(); int inline = 0, floatOps = 0;
                foreach (var x in ins) if (x.Off >= s.Item2 && x.Off < end)
                {
                    inline++;
                    var on = x.Op.Name;
                    if (on == "ldc.r4" || on == "ldc.r8" || on.StartsWith("conv.r")) floatOps++;
                    if (x.Arg is FieldInfo ff && (ff.FieldType == typeof(float) || ff.FieldType == typeof(double))) floatOps++;
                    if (x.Arg is MethodBase mb && mb.DeclaringType == t) { var n = mb.Name; if (!callees.Contains(n)) callees.Add(n); }
                }
                var key = s.Item1.ToString();
                if (!styles.ContainsKey(key)) styles[key] = new Dictionary<string, object> { ["start"] = s.Item2, ["end"] = end == int.MaxValue ? -1 : end, ["instructions"] = inline, ["floatOps"] = floatOps, ["callees"] = callees };
            }
            outl[mname] = new Dictionary<string, object> { ["token"] = m.MetadataToken, ["styles"] = styles };
        }
        return outl;
    }
}
