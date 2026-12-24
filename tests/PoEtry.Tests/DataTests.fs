/// Tests against the exported game data (data/game). Expected values are read off
/// the raw data or worked out by hand, never taken from PoB's output.
module PoEtry.DataTests

open PoEtry

let private db =
    lazy
        (let dir = __SOURCE_DIRECTORY__ + "/../../data/game/"
         GameDb.load (fun f -> System.IO.File.ReadAllText(dir + f)))

let run (test: string -> (unit -> unit) -> unit) (near: float -> float -> unit) (equal: obj -> obj -> unit) =
    let parse line = StatText.parse db.Value.Text line

    test "text: increased / reduced resolve to signed stat values" (fun () ->
        equal (box (Some [ "attack_damage_+%", 12.0 ])) (box (parse "12% increased Attack Damage"))
        equal (box (Some [ "attack_damage_+%", -10.0 ])) (box (parse "10% reduced Attack Damage")))

    test "text: roll ranges read as their average, sign kept" (fun () ->
        equal (box (Some [ "base_fire_damage_resistance_%", 7.5 ])) (box (parse "+(5-10)% to Fire Resistance")))

    test "text: two-value lines" (fun () ->
        equal
            (box (Some [ "attack_minimum_added_physical_damage", 5.0; "attack_maximum_added_physical_damage", 10.0 ]))
            (box (parse "Adds 5 to 10 Physical Damage to Attacks")))

    test "meaning: scoped damage, more, conditions, minions" (fun () ->
        let mods id v = match StatMap.meaning id v with Mods ms -> ms | m -> failwithf "%s -> %A" id m
        equal (box [ Mod.inc (Damage AllDamage) 20.0 |> Mod.whenever (SkillIs Spell) ]) (box (mods "spell_damage_+%" 20.0))
        equal (box [ Mod.inc (Damage(OfType Fire)) 20.0 ]) (box (mods "fire_damage_+%" 20.0))
        equal (box [ Mod.more (Damage AllDamage) 25.0 |> Mod.whenever (SkillIs Spell) ]) (box (mods "support_controlled_destruction_spell_damage_+%_final" 25.0))
        equal (box [ Mod.inc (Damage AllDamage) 30.0 |> Mod.whenever (EnemyHas "Blinded") ]) (box (mods "damage_+%_vs_blinded_enemies" 30.0))
        equal (box [ { Mod.inc (Damage AllDamage) 40.0 with Stat = ForMinions(Damage AllDamage) } ]) (box (mods "minion_damage_+%" 40.0))
        equal (box [ Mod.base' (Penetration Cold) 15.0 ]) (box (mods "base_reduce_enemy_cold_resistance_%" 15.0)))

    test "meaning: unknown words are never guessed" (fun () ->
        equal (box Unmapped) (box (StatMap.meaning "damage_+%_per_frobnicated_widget" 10.0)))

    test "gem: Spark level 20 base damage, crit and cast time come from the gem data" (fun () ->
        match Gems.skill db.Value ModDb.empty None { Gem = "Spark"; Level = 20; Quality = 0; StatSet = 1; Supports = [] } with
        | Ok (s, _) ->
            near 11.0 s.BaseDamage.[Lightning].Min
            near 216.0 s.BaseDamage.[Lightning].Max
            near 9.0 s.BaseCrit
            near 0.7 s.BaseTime
        | Error e -> failwith e)

    test "gem: +levels from the character raise the gem level" (fun () ->
        let mods = ModDb.ofList [ Mod.base' (Named "GemLevel") 1.0 |> Mod.whenever (SkillIs Spell) ]
        match Gems.skill db.Value mods None { Gem = "Spark"; Level = 19; Quality = 0; StatSet = 1; Supports = [] } with
        | Ok (s, _) -> near 216.0 s.BaseDamage.[Lightning].Max
        | Error e -> failwith e)

    test "item: local damage, quality and attack speed apply to the weapon" (fun () ->
        let item =
            "Item Class: One Hand Maces\nRarity: Rare\nDoom Knuckle\nPlated Mace\n--------\nQuality: +20% (augmented)\n--------\n"
            + "Adds 10 to 20 Physical Damage\n40% increased Physical Damage\n15% increased Attack Speed\n30% increased Fire Damage\n"
        let p = Items.parse db.Value item
        let w = p.Weapon.Value
        // Plated Mace: 17-36 physical, 1.35 APS, 5% crit; quality multiplies the increased damage
        near ((17.0 + 10.0) * 1.4 * 1.2) w.Damage.[Physical].Min
        near ((36.0 + 20.0) * 1.4 * 1.2) w.Damage.[Physical].Max
        near (1.35 * 1.15) w.AttacksPerSecond
        equal (box [ Mod.inc (Damage(OfType Fire)) 30.0 ]) (box p.Mods))

    // ---- the character sheet ----
    let dir = __SOURCE_DIRECTORY__ + "/../../data/game/"
    let treeJson = System.IO.File.ReadAllText(dir + "tree.json")
    let tree = Tree.parseNodes treeJson
    let bases = Defence.classBases treeJson
    let blank : PobBuild =
        { Level = 1; ClassName = "Witch"; Ascendancy = ""; Items = []; TreeNodes = []; TreeNodesSet1 = []; TreeNodesSet2 = []
          Groups = []; MainGroup = 1; Config = Map.empty; TreeOverrides = Map.empty; ExtraLines = [] }
    let sheetOf (b: PobBuild) = Pob.character db.Value tree (Tree.jewelSlots treeJson) b
    let stats (b: PobBuild) = Defence.compute bases (sheetOf b)
    let item slot (lines: string list) = slot, String.concat "\n" ([ "Rarity: Rare"; "Test Item"; "--------" ] @ lines)
    let resist t (v: PlayerStats) = Map.find t v.Resist

    test "sheet: class bases, also under the ascendancy's name" (fun () ->
        // Witch: 7 / 7 / 15; life 16 + 12 per level + 2 per Strength; mana 30 + 4 per level + 2 per Intelligence
        let v = stats blank
        near 7.0 v.Str
        near 15.0 v.Int
        near (16.0 + 12.0 + 14.0) v.Life
        near (30.0 + 4.0 + 30.0) v.Mana
        near 15.0 (stats { blank with ClassName = "Infernalist" }).Int
        near 15.0 (stats { blank with ClassName = "Titan" }).Str)

    test "sheet: elemental resistances start at -60, chaos at 0; evasion at 7" (fun () ->
        let v = stats blank
        near -60.0 (resist Fire v)
        near 0.0 (resist Chaos v)
        near 7.0 v.Evasion)

    test "sheet: an armour piece's own armour lines are in the armour it shows" (fun () ->
        let body = item "Body Armour" [ "Armour: 500"; "--------"; "+100 to Armour"; "50% increased Armour"; "+30 to maximum Life" ]
        let v = stats { blank with Items = [ body ] }
        near 500.0 v.Armour
        near (42.0 + 30.0) v.Life)

    test "sheet: 'Armour: 300' is the item's armour, 'Armour: +18% ...' a rune line for armour pieces" (fun () ->
        let helmet = item "Helmet" [ "Armour: 300"; "--------"; "Armour: +18% to Fire Resistance"; "Martial Weapon: 20% increased Attack Speed" ]
        let v = stats { blank with Items = [ helmet ] }
        near 300.0 v.Armour
        near -42.0 (resist Fire v)
        equal (box 0) (box ((sheetOf { blank with Items = [ helmet ] }).Mods |> List.filter (fun m -> m.Stat = Speed) |> List.length)))

    test "sheet: 'per Socket filled' counts the item's runes" (fun () ->
        let body = item "Body Armour" [ "Energy Shield: 100"; "Sockets filled: 3"; "--------"; "+10% to all Elemental Resistances per Socket filled"; "+7 to all Attributes per Socket filled" ]
        let v = stats { blank with Items = [ body ] }
        near -30.0 (resist Cold v)
        near (7.0 + 21.0) v.Str)

    test "sheet: a ring that reflects the other ring is a copy of it" (fun () ->
        let ring = item "Ring 1" [ "+20 to Strength" ]
        let mirror = item "Ring 2" [ "Reflects opposite Ring" ]
        near (7.0 + 40.0) (stats { blank with Items = [ ring; mirror ] }).Str)

    test "sheet: increases for one slot add to the global ones, for that item only" (fun () ->
        let body = item "Body Armour" [ "Evasion Rating: 1000"; "--------" ]
        let boots = item "Boots" [ "Evasion Rating: 100"; "--------" ]
        let lines = [ "100% increased Evasion Rating"; "50% increased Evasion Rating from Equipped Body Armour" ]
        let v = stats { blank with Items = [ body; boots ]; ExtraLines = lines }
        near (1000.0 * 2.5 + 100.0 * 2.0 + 7.0 * 2.0) v.Evasion)

    test "sheet: Eldritch Battery turns item energy shield into base mana" (fun () ->
        let body = item "Body Armour" [ "Energy Shield: 200"; "--------" ]
        let eb = tree |> Map.pick (fun id n -> if n.IsKeystone && n.Name = "Eldritch Battery" then Some id else None)
        let lines = [ "50% increased maximum Energy Shield"; "10% increased maximum Mana" ]
        let without = stats { blank with Items = [ body ]; ExtraLines = lines }
        let withEb = stats { blank with Items = [ body ]; ExtraLines = lines; TreeNodes = [ eb ] }
        near 300.0 without.EnergyShield
        near 0.0 withEb.EnergyShield
        // 200 item energy shield becomes base mana: the mana increase applies, the energy shield increase doesn't
        near (without.Mana + 200.0 * 1.1) withEb.Mana
        // granted by a line that is just its name
        let jewel = item "Jewel 1" [ "Eldritch Battery" ]
        near withEb.Mana (stats { blank with Items = [ body; jewel ]; ExtraLines = lines }).Mana)

    test "sheet: weapon set passives only count for their set" (fun () ->
        let node = tree |> Map.pick (fun id n -> if n.Stats = [ "+8 to Strength" ] then Some id else None)
        near 15.0 (stats { blank with TreeNodesSet1 = [ node ] }).Str
        near 7.0 (stats { blank with TreeNodesSet2 = [ node ] }).Str
        // and a passive allocated on the tree and by an item counts once
        near 15.0 (stats { blank with TreeNodes = [ node; node ] }).Str)

    test "sheet: a weapon's own leech and crit bonus are for attacks with it" (fun () ->
        let mace = "Weapon 1", "Rarity: Rare\nDoom Knuckle\nPlated Mace\n--------\nLeeches 8% of Physical Damage as Life\n+25% to Critical Damage Bonus\n"
        let mods = (sheetOf { blank with Items = [ mace ] }).Mods
        let attack = { Ctx.empty with SkillTags = Set.ofList [ Attack ] }
        let spell = { Ctx.empty with SkillTags = Set.ofList [ Spell ] }
        let db' = ModDb.ofList mods
        near 25.0 (Mods.sumBase attack [ CritBonus ] db')
        near 0.0 (Mods.sumBase spell [ CritBonus ] db')
        near 8.0 (Mods.sumBase attack [ Named "LifeLeech" ] db'))

    test "attributes scale stats; fire resistance mirrored to cold and lightning" (fun () ->
        let helmet lines = item "Helmet" ([ "Energy Shield: 100"; "--------" ] @ lines)
        let stats lines = stats { blank with Items = [ helmet lines ] }
        let plain = stats []
        // "1% increased Energy Shield per 2 Strength": Strength 40 more than without -> at least 20% more of the 100
        let str = stats [ "+40 to Strength"; "1% increased Energy Shield per 2 Strength" ]
        near (floor ((plain.Str + 40.0) / 2.0)) ((str.EnergyShield / plain.EnergyShield - 1.0) * 100.0)
        // +50% fire resistance at 50% of its value: +25% cold and lightning; the cap moves with fire's
        let res t (v: PlayerStats) = v.Resist.[t]
        let mirrored = stats [ "+50% to Fire Resistance"; "+3% to Maximum Fire Resistance"
                               "Modifiers to Fire Resistance also grant Cold and Lightning Resistance at 50% of their value"
                               "Modifiers to Maximum Fire Resistance also grant Maximum Cold and Lightning Resistance"; "+150% to Cold Resistance" ]
        near (res Lightning plain + 25.0) (res Lightning mirrored)
        near 78.0 (res Cold mirrored))

    test "effect of small passives, of an item's bonuses; per armour on an item; a character's \"more Life\"" (fun () ->
        // Hulking Form (30115): 50% increased effect of Small Passive Skills. "+8 to Strength" (34202)
        // becomes +12; the "+5 to any Attribute" node (10100) stays +5
        let withNodes nodes = stats { blank with TreeNodes = nodes; TreeOverrides = Map.ofList [ 10100, [ "+5 to Strength" ] ] }
        let plain = stats blank
        near (plain.Str + 13.0) (withNodes [ 34202; 10100 ]).Str
        near (plain.Str + 17.0) (withNodes [ 34202; 10100; 30115 ]).Str
        // "+5 to Strength" at 50% more effect is +7: the game's stats are whole numbers
        let ring slot = item slot [ "+5 to Strength"; "+20 to Intelligence" ]
        let left = stats { blank with Items = [ ring "Ring 1"; ring "Ring 2" ]; ExtraLines = [ "50% increased bonuses gained from left Equipped Ring" ] }
        near (plain.Str + 7.0 + 5.0) left.Str
        near (plain.Int + 30.0 + 20.0) left.Int
        // a quiver is the item in the off hand with Quiver in its text
        let quiver = "Weapon 2", "Rarity: Rare\nTest Quiver\nBroadhead Quiver\n--------\n+10 to Dexterity"
        near (plain.Dex + 13.0) (stats { blank with Items = [ quiver ]; ExtraLines = [ "30% increased bonuses gained from Equipped Quiver" ] }).Dex
        // "+1 to maximum Life per 8 Item Armour on Equipped Helmet": 100 armour -> +12
        let helmet lines = item "Helmet" ([ "Armour: 100"; "--------" ] @ lines)
        let bare = stats { blank with Items = [ helmet [] ] }
        near (bare.Life + 12.0) (stats { blank with Items = [ helmet [ "+1 to maximum Life per 8 Armour on Equipped Helmet" ] ] }).Life
        // "15% more Maximum Life" is the Titan's stat here, not a monster rarity's
        near (plain.Life * 1.15) (stats { blank with ExtraLines = [ "15% more Maximum Life" ] }).Life)

    test "The Adorned, Grand Spectrum resistances, doubled evasion from helmet, gloves and boots" (fun () ->
        // a corrupted magic jewel counts for 100% more beside The Adorned; a rare or uncorrupted one does not
        let jewel n rarity corrupted = sprintf "Jewel %d" n, String.concat "\n" ([ "Rarity: " + rarity; "Test Ruby"; "--------" ] @ (if corrupted then [ "Corrupted" ] else []) @ [ "--------"; "+10 to Strength" ])
        let adorned = "Jewel 3", "Rarity: Unique\nThe Adorned\nDiamond\n--------\n100% increased Effect of Jewel Socket Passive Skills\ncontaining Corrupted Magic Jewels"
        let plain = stats blank
        near (plain.Str + 30.0) (stats { blank with Items = [ jewel 0 "Magic" true; jewel 1 "Rare" true; jewel 2 "Magic" false ] }).Str
        near (plain.Str + 40.0) (stats { blank with Items = [ jewel 0 "Magic" true; jewel 1 "Rare" true; jewel 2 "Magic" false; adorned ] }).Str
        // the Foulborn one: 100% for corrupted magic jewels and 50% for corrupted rare ones, each
        // for its own (they were added up for magic jewels, and rare ones had none)
        let foulborn = "Jewel 3", "Rarity: Unique\nThe Adorned\nDiamond\n--------\n100% increased Effect of Jewel Socket Passive Skills\ncontaining Corrupted Magic Jewels\n50% increased Effect of Jewel Socket Passive Skills\ncontaining Corrupted Rare Jewels"
        near (plain.Str + 10.0 + 20.0 + 15.0) (stats { blank with Items = [ jewel 0 "Magic" true; jewel 1 "Rare" true; jewel 2 "Magic" false; foulborn ] }).Str
        // a jewel socketed in an item is in no jewel socket of the tree: nothing more for it
        let inRing = "Jewel Ring 1", snd (jewel 0 "Magic" true)
        near (plain.Str + 10.0) (stats { blank with Items = [ inRing; foulborn ] }).Str
        equal (box ([]: string list)) (box (sheetOf { blank with Items = [ foulborn ] }).Coverage.UnknownText)
        // "+7% to all Elemental Resistances per socketed Grand Spectrum": two of them give 2 x 2 x 7
        let spectrum n = sprintf "Jewel %d" n, "Rarity: Unique\nGrand Spectrum\nSapphire\n--------\n+7% to all Elemental Resistances per socketed Grand Spectrum"
        let b = { blank with Items = [ spectrum 0; spectrum 1 ] }
        let c = Setup.loadWith db.Value treeJson b Options.defaults
        near (resist Cold plain + 28.0) (resist Cold c.Vitals)
        // evasion from helmet doubled, from body armour halved
        let helmet = item "Helmet" [ "Evasion Rating: 100" ]
        let body = item "Body Armour" [ "Evasion Rating: 100" ]
        let lines = [ "Evasion Rating from Equipped Helmet, Gloves and Boots is doubled"; "Evasion Rating from Equipped Body Armour is halved" ]
        let before = stats { blank with Items = [ helmet; body ] }
        let after = stats { blank with Items = [ helmet; body ]; ExtraLines = lines }
        near 50.0 (after.Evasion - before.Evasion))

    test "spirit: less Spirit, per empty charm slot, per life, at 200 of an attribute, per Spirit" (fun () ->
        let quest = [ "+100 to Spirit" ]
        let total b = (Setup.loadWith db.Value treeJson b Options.defaults).Spirit
        near 100.0 (total { blank with ExtraLines = quest })
        // Lord of the Wilds (61942): 50% less Spirit
        near 50.0 (total { blank with ExtraLines = quest; TreeNodes = [ 61942 ] })
        // a belt with 2 charm slots and the quest's third, one charm worn: 2 empty x 40
        let belt = item "Belt" [ "Has 2 Charm Slots" ]
        let charm = "Charm 1", "Rarity: Magic\nTest Charm\n--------\nFlask: Lasts 3 Seconds\nUsed when you become Frozen"
        let slots = quest @ [ "+1 Charm Slot"; "+40 to Spirit for each of your empty Charm slots" ]
        near 180.0 (total { blank with ExtraLines = slots; Items = [ belt; charm ] })
        // "+25 to Spirit while you have at least 200 Dexterity"
        let dex n = quest @ [ sprintf "+%d to Dexterity" n; "+25 to Spirit while you have at least 200 Dexterity" ]
        near 100.0 (total { blank with ExtraLines = dex 100 })
        near 125.0 (total { blank with ExtraLines = dex 200 })
        // "20% increased Spirit" on a body armour is global; "+2 to Armour per 1 Spirit"
        let body = item "Body Armour" [ "Armour: 100"; "--------"; "20% increased Spirit" ]
        near 120.0 (total { blank with ExtraLines = quest; Items = [ body ] })
        let armour b = (Setup.loadWith db.Value treeJson b Options.defaults).Vitals.Armour
        near 200.0 (armour { blank with ExtraLines = quest @ [ "+2 to Armour per 1 Spirit" ] } - armour { blank with ExtraLines = quest }))

    test "defences by slot: the shield's and the body armour's own; evasion gained as armour at base" (fun () ->
        let shield = "Weapon 2", "Rarity: Rare\nTest Shield\n--------\nArmour: 200"
        let body = item "Body Armour" [ "Armour: 300" ]
        let b = { blank with Items = [ shield; body ] }
        let plain = stats b
        near 500.0 plain.Armour
        // "100% increased Armour, Evasion and Energy Shield from Equipped Shield": the shield's 200 only
        near 700.0 (stats { b with ExtraLines = [ "100% increased Armour, Evasion and Energy Shield from Equipped Shield" ] }).Armour
        // "50% more Armour from Equipped Body Armour": the body armour's 300 only
        near 650.0 (stats { b with ExtraLines = [ "50% more Armour from Equipped Body Armour" ] }).Armour
        // "Gain 30% of Evasion Rating as extra Armour": 30% of the helmet's 1000 and the 7 everyone has,
        // increased by armour's 100%, not by evasion's 50%
        let helmet = item "Helmet" [ "Evasion Rating: 1000" ]
        let gain = stats { blank with Items = [ helmet ]; ExtraLines = [ "Gain 30% of Evasion Rating as extra Armour"; "100% increased Armour"; "50% increased Evasion Rating" ] }
        near (1007.0 * 0.3 * 2.0) gain.Armour
        near (1007.0 * 1.5) gain.Evasion)

    test "Smith of Kitava: what the body armour grants, armour per connected notable" (fun () ->
        // Smith's Masterwork (9988) with Kitavan Engraving (60913: "Body Armour grants 15% increased
        // maximum Life") and Tantalum Alloy (61039: "Body Armour grants +75% to Fire Resistance")
        let plain = stats blank
        let smith = stats { blank with TreeNodes = [ 9988; 60913; 61039 ] }
        near (plain.Life * 1.15) smith.Life
        // +200 armour for each of the two connected notables
        near (plain.Armour + 400.0) smith.Armour
        let fire (b: PobBuild) = Defence.uncappedResist Ctx.empty (ModDb.ofList (sheetOf b).Mods) Fire
        near (fire blank + 75.0) (fire { blank with TreeNodes = [ 9988; 60913; 61039 ] }))

    test "Poisonburst Arrow's burst only poisons; Flames of Chayula come as a periodic buff" (fun () ->
        let bow = (Items.parse db.Value "Rarity: Rare\nTest Bow\nWarmonger Bow\n--------\n").Weapon
        match Gems.skill db.Value ModDb.empty bow { Gem = "Poisonburst Arrow"; Level = 20; Quality = 0; StatSet = 1; Supports = [] } with
        | Ok (s, _) ->
            let burst = s.Parts |> List.find (fun p -> p.Name.EndsWith "Poison Burst")
            let pdb = ModDb.ofList burst.Mods
            // for the burst's own hits only
            let own = { Ctx.empty with SkillName = burst.Name }
            equal (box true) (box (Mods.flag own (Named "NoHitDamage") pdb))
            equal (box false) (box (Mods.flag Ctx.empty (Named "NoHitDamage") pdb))
            near 100.0 (Mods.sumBase own [ AilmentChance Poison ] pdb)
            // "Poison duration is 4 seconds"
            near 4.0 (Ailments.duration Ctx.empty pdb Poison)
            // the arrow itself is an ordinary hit
            equal (box false) (box (Mods.flag Ctx.empty (Named "NoHitDamage") (ModDb.ofList s.Mods)))
        | Error e -> failwith e
        let gem name = { Name = name; Level = 20; Quality = 0; Enabled = true; IsSupport = false; StatSet = 1; Minion = None; Count = None; Corrupted = false }
        let b = { blank with Groups = [ { Label = ""; Slot = ""; Enabled = true; Gems = [ gem "Into the Breach" ] } ] }
        let flames only = Behaviours.periodics db.Value (sheetOf { b with ExtraLines = only }) b 5.0 |> List.tryPick (fun p -> match p.Action with GainTimedBuff (n, chance, d, cap, mods) -> Some(p.Every, chance, d, cap, mods) | _ -> None)
        match flames [] with
        | Some (every, chance, d, cap, mods) ->
            // level 20: a flame every 1.21 s, one in three purple, 8 s each, ten at most
            near 1.21 every
            near (1.0 / 3.0) chance
            near 8.0 d
            equal (box 10) (box cap)
            // 7% of damage as extra chaos, more with the gem's own "increased effect" at level 20
            equal (box true) (box (mods |> List.exists (fun m -> m.Stat = GainAs(Physical, Chaos) && m.Value >= 7.0)))
        | None -> failwith "no flames")

    test "channelled skills cost mana per second; a barrage fires at one target" (fun () ->
        match Gems.skill db.Value ModDb.empty None { Gem = "Flameblast"; Level = 20; Quality = 0; StatSet = 1; Supports = [] } with
        | Ok (s, _) ->
            // level 20: 3450 mana per minute, nothing up front
            near (3450.0 / 60.0) s.CostPerSecond
            near 0.0 s.Cost
        | Error e -> failwith e
        match Gems.skill db.Value ModDb.empty None { Gem = "Spark"; Level = 20; Quality = 0; StatSet = 1; Supports = [] } with
        | Ok (s, _) -> near 0.0 s.CostPerSecond
        | Error e -> failwith e)

    test "a fight starts with the charges the build can generate; against a lone boss not with what needs kills" (fun () ->
        let gem name = { Name = name; Level = 20; Quality = 0; Enabled = true; IsSupport = false; StatSet = 1; Minion = None; Count = None; Corrupted = false }
        let group name = { Label = ""; Slot = ""; Enabled = true; Gems = [ gem name ] }
        let start (b: PobBuild) (enemies: EnemyDef list) =
            let c = Setup.loadWith db.Value treeJson b Options.defaults
            let f = Setup.fight c Options.defaults (Setup.player c Options.defaults [] None) enemies
            fun k -> f.Player.Resources |> List.tryPick (fun (r, n) -> if r = k then Some n else None) |> Option.defaultValue 0
        let boss = Encounter.boss 83 Rarity.defaults 30.0
        let pack = boss @ boss
        // nothing generates charges: none, anywhere
        equal (box 0) (box (start blank pack "PowerCharge"))
        // Combat Frenzy: a Frenzy Charge on freezing, electrocuting or pinning: there against a boss too
        let frenzy = { blank with Groups = [ group "Combat Frenzy" ] }
        equal (box 3) (box (start frenzy boss "FrenzyCharge"))
        equal (box 0) (box (start frenzy boss "PowerCharge"))
        // Killing Palm: Power Charges from kills: with other enemies around, not against a lone boss
        let palm = { blank with Groups = [ group "Killing Palm" ] }
        equal (box 3) (box (start palm pack "PowerCharge"))
        equal (box 0) (box (start palm boss "PowerCharge"))
        // rage is gone after a boss's introduction
        equal (box 0) (box (start blank boss "Rage")))

    test "a flask that applies constantly is recovery per second and keeps flask effects on; Mana Remnants" (fun () ->
        let flask = "Flask 1", "Rarity: Unique\nLavianga's Spirits\nGargantuan Mana Flask\n--------\nFlask: Recovers 64 Mana every 2 Seconds\nFlask: Consumes 10 of 75 Charges on use\n--------\nThis Flask cannot be Used but applies its Effect constantly"
        let plain = Setup.loadWith db.Value treeJson blank Options.defaults
        let c = Setup.loadWith db.Value treeJson { blank with Items = [ flask ] } Options.defaults
        // 64 mana every 2 seconds: 32 per second on top of regeneration, and nothing left to drink
        near (plain.Vitals.ManaRegen + 32.0) c.Vitals.ManaRegen
        equal (box true) (box c.Sheet.ManaFlask.IsNone)
        equal (box true) (box (c.Resources |> List.exists (fun (k, n) -> k = "ConstantManaFlask" && n = 1)))
        // "during any Flask effect" is a condition on the flask effect
        match StatMap.meaning "critical_strike_chance_+%_during_any_flask_effect" 20.0 with
        | Mods [ m ] -> equal (box [ WhileBuff "FlaskEffect" ]) (box m.Conds)
        | m -> failwithf "%A" m
        // Mana Remnants at level 20: 281 mana each, one per 2 s from crits on ailing enemies, 25% on such kills
        let gem name lvl = { Name = name; Level = lvl; Quality = 0; Enabled = true; IsSupport = false; StatSet = 1; Minion = None; Count = None; Corrupted = false }
        let b = { blank with Groups = [ { Label = ""; Slot = ""; Enabled = true; Gems = [ gem "Mana Remnants" 20 ] } ]; ExtraLines = [ "Recover 2% of Maximum Mana when you collect a Remnant" ] }
        match Behaviours.manaRemnants db.Value (sheetOf b) b 1.0 with
        | Some r ->
            near 281.0 r.ManaPerRemnant
            near 2.0 r.CritCooldown
            near 25.0 r.OnKillChance
            near 2.0 r.PercentOfMaxMana
        | None -> failwith "no mana remnants")

    test "a persistent skill that reserves life instead of spirit puts the character on low life" (fun () ->
        let gem name support = { Name = name; Level = 20; Quality = 0; Enabled = true; IsSupport = support; StatSet = 1; Minion = None; Count = None; Corrupted = false }
        let group gems = { Label = ""; Slot = ""; Enabled = true; Gems = gems }
        // Wind Dancer 30 Spirit, Vitality II 40, Direstrike I 20, Cannibalism I 15: 105 Spirit; Atziri's
        // Communion: 0.66% of life per point instead -> 69.3% of life
        let b = { blank with Groups = [ group [ gem "Wind Dancer" false; gem "Vitality II" true; gem "Direstrike I" true; gem "Cannibalism I" true; gem "Atziri's Communion" true ] ] }
        let uses = Behaviours.spiritUses db.Value (sheetOf b) b
        near 0.0 (uses |> List.sumBy (fun u -> u.Flat))
        near 69.3 (uses |> List.sumBy (fun u -> u.LifePercent))
        let c = Setup.loadWith db.Value treeJson b Options.defaults
        near 0.693 c.Vitals.LifeReserved
        near (1.0 - 0.693) c.Vitals.StartLife
        // without the support it costs Spirit and no life
        let plain = { blank with Groups = [ group [ gem "Wind Dancer" false; gem "Vitality II" true ] ] }
        near 70.0 (Behaviours.spiritUses db.Value (sheetOf plain) plain |> List.sumBy (fun u -> u.Flat))
        near 1.0 (Setup.loadWith db.Value treeJson plain Options.defaults).Vitals.StartLife)

    test "Ball Lightning: a discharge every 0.2 s of its flight, at what is within its radius" (fun () ->
        let setup = { Gem = "Ball Lightning"; Level = 20; Quality = 0; StatSet = 1; Supports = [] }
        match Gems.skill db.Value ModDb.empty None setup with
        | Ok (s, _) ->
            // 10 m of flight at 40 units per second: 2.5 s, a discharge every 0.2 s; each hits
            // what is within 18 units of where the ball is by then
            let pattern, _ = (Behaviours.sustained db.Value ModDb.empty setup s).Value
            equal 12 pattern.Length
            match s.Delivery with
            | Projectiles p -> equal (18.0, 40.0) (p.Passing, p.Speed)
            | d -> failwithf "%A" d
        | Error e -> failwith e)

    test "gain as extra counts the type itself; a gem's own conversion is the first step" (fun () ->
        // wiki: "Gain 20% of Damage as extra Fire Damage causes a base damage of 50 phys, 50 fire to become 50 phys, 70 fire"
        match StatMap.meaning "non_skill_base_all_damage_%_to_gain_as_fire" 20.0 with
        | Mods ms ->
            let r = Hit.gain Ctx.empty (ModDb.ofList ms) (Map.ofList [ Physical, Range.fixedAt 50.0; Fire, Range.fixedAt 50.0 ])
            equal (50.0, 70.0) (r.[Physical].Max, r.[Fire].Max)
        | m -> failwithf "%A" m
        let bow = (Items.parse db.Value "Rarity: Normal\nWarmonger Bow\n--------\n").Weapon
        match Gems.skill db.Value ModDb.empty bow { Gem = "Ice Shot"; Level = 20; Quality = 0; StatSet = 1; Supports = [] } with
        | Ok (s, _) ->
            equal true (s.Mods |> List.exists (fun m -> m.Stat = SkillConvert(Physical, Cold) && m.Value = 80.0))
            equal false (s.Mods |> List.exists (fun m -> match m.Stat with Convert _ -> true | _ -> false))
        | Error e -> failwith e)

    test "Twister: flown at 3 m a second for 3 s; an enemy inside it is hit at most every 1 s" (fun () ->
        let spear = (Items.parse db.Value "Rarity: Normal\nHardwood Spear\n--------\n").Weapon
        match Gems.skill db.Value ModDb.empty spear { Gem = "Twister"; Level = 20; Quality = 0; StatSet = 1; Supports = [] } with
        | Ok (s, _) ->
            match s.Delivery with
            | Projectiles p ->
                equal (30.0, 90.0, 5.0, 1.0, 15.0) (p.Speed, p.Range, p.Passing, p.HitInterval, p.SpreadPerProjectile)
                let at x size = { EnemyDef.atLevel 83 1e6 with Name = sprintf "e%.0f" x; Position = Vec.make x 0.0; Size = size }
                // straight through a small enemy 3 m away: it arrives after (30 - 5 - 4) / 30 s and is gone before 1 s is over
                let straight = { p with Wander = 0.0 }
                let hits = Geometry.dwellHits (Rng 1u) [] straight 100.0 1.0 (at 30.0 4.0) [ at 30.0 4.0 ]
                equal 1 hits.Length
                near 0.726 (fst hits.Head) // on the server tick (33 ms)
                // a large one keeps it inside for (2 x 25) / 30 s: two hits, 1 s apart (31 server ticks of 33 ms)
                let big = Geometry.dwellHits (Rng 1u) [] straight 100.0 1.0 (at 40.0 20.0) [ at 40.0 20.0 ]
                equal 2 big.Length
                near 1.023 (fst big.[1] - fst big.[0])
                // out of its 9 m reach: nothing
                equal 0 (Geometry.dwellHits (Rng 1u) [] straight 100.0 1.0 (at 120.0 4.0) [ at 120.0 4.0 ]).Length
            | d -> failwithf "%A" d
        | Error e -> failwith e)

    test "Death From Above: six volleys, the first as the use ends, 0.75 s apart" (fun () ->
        match Gems.minionSkill db.Value ModDb.empty None "DeathFromAboveDaemonMinion" 80.0 [] with
        | Ok (s, _) ->
            equal 6 s.Hits.Length
            near 1.0 (fst s.Hits.Head)
            near (0.75 / s.BaseTime) (fst s.Hits.[1] - fst s.Hits.[0])
        | Error e -> failwith e)

    test "minions: level from the gem level, damage from the minion column; a spectre has monster damage made up for" (fun () ->
        // MinionGemLevelScaling: a level 20 gem's minion is level 40; +3 to minion skills: 46
        equal 40 (Behaviours.minionLevel db.Value ModDb.empty [] "Skeletal Warrior" 20)
        equal 46 (Behaviours.minionLevel db.Value ModDb.empty [ Mod.base' (Named "GemLevel") 3.0 ] "Skeletal Warrior" 20)
        // DefaultMonsterStats MinionDamage at 40 is 204.04; a Skeletal Warrior has 0.7 of it, +-30%
        let warrior = db.Value.Minions.["RaisedSkeletonWarriors"]
        let w, fixup = Behaviours.minionWeapon warrior 40 false
        near (204.0 * 0.7 * 0.7) w.Damage.[Physical].Min
        near (204.0 * 0.7 * 1.3) w.Damage.[Physical].Max
        near 1.0 fixup
        // as a spectre: monster damage (90.02 at 40), brought up to a minion's and 25% more
        let s, fixup = Behaviours.minionWeapon warrior 40 true
        near (90.019996643066 * 0.7 * 0.7) s.Damage.[Physical].Min
        near (204.03999328613 / 90.019996643066 * 1.25) fixup)

    test "minions: body from the minion columns; the owner's minion mods; energy shield as a share of life" (fun () ->
        // checked against PoB on corpus 047: a level 62 Skeletal Frost Mage with 86% increased
        // minion life has 4760 life and 452 energy shield (MinionLife at 62 is 5682, x 0.53,
        // 15% of it as energy shield), 1692 armour and 619 evasion (a monster's of its level)
        let mage = db.Value.Minions.["RaisedSkeletonFrostMage"]
        let b = Behaviours.minionBody Ctx.empty mage 62 [ Mod.inc MaxLife 86.0; Mod.base' (Resist Fire) 90.0 ] (Some 12.0)
        near 4760.0 (floor b.Life)
        near 452.0 (round b.EnergyShield)
        near 1692.0 b.Armour
        near 619.0 b.Evasion
        equal false b.Melee
        // resistances are capped at 75%
        near 75.0 b.Resist.[Fire]
        near 0.53 b.Power
        // "Minions Revive 50% faster"
        near 8.0 (Behaviours.minionBody Ctx.empty mage 62 [ Mod.inc (Named "MinionReviveSpeed") 50.0 ] (Some 12.0)).Revive.Value
        // what the stats mean
        let mods id v = match StatMap.meaning id v with Mods ms -> ms | m -> failwithf "%s -> %A" id m
        equal (box [ { Mod.inc MaxLife 20.0 with Stat = ForMinions MaxLife } ]) (box (mods "minion_maximum_life_+%" 20.0))
        equal 3 (mods "minion_elemental_resistance_%" 10.0).Length)

    test "temporary minions: the gem's limit is the size of its pool" (fun () ->
        let raw gem = Gems.rawStats db.Value ModDb.empty { Gem = gem; Level = 20; Quality = 0; StatSet = 1; Supports = [] }
        equal (Some 10) (Behaviours.summonLimit (raw "Raging Spirits"))
        equal (Some 5) (Behaviours.summonLimit (raw "Ravenous Swarm"))
        equal (Some 8) (Behaviours.summonLimit (raw "Azmerian Swarms"))
        equal (Some 10) (Behaviours.summonLimit (raw "Raise Zombie"))
        equal None (Behaviours.summonLimit (raw "Skeletal Warrior")))

    test "Oil Barrage: with a power charge the Empowered barrage in place of the plain one, a charge per 1.5 s" (fun () ->
        match Gems.skill db.Value ModDb.empty None { Gem = "Oil Barrage"; Level = 20; Quality = 0; StatSet = 1; Supports = [] } with
        | Ok (s, _) ->
            let flag (x: Skill) name = x.Mods |> List.exists (fun m -> m.Stat = Named name)
            equal (Some "PowerCharge") s.Consumes
            equal true (flag s "NotWithCharge")
            let empowered = s.Parts |> List.find (fun p -> p.Name.EndsWith "Empowered")
            equal true (flag empowered "OnlyWithCharge")
            near 3.12 empowered.BaseMultiplier
            near 1500.0 (s.Mods |> List.sumBy (fun m -> if m.Stat = Named "ConsumeChargeEveryMs" then m.Value else 0.0))
        | Error e -> failwith e)

    test "report: JSON written is JSON read; a request that makes no sense answers with an error" (fun () ->
        let j = JObj(Map.ofList [ "name", JStr "a \"quoted\" line\nand a tab\t"; "n", JNum 1234567.0; "x", JNum 0.125; "list", JArr [ JBool true; JNull ]; "bad", JNum nan ])
        let back = Json.parse (Report.write j)
        equal (box (Json.strField "name" j)) (box (Json.strField "name" back))
        equal (box (Some 1234567.0)) (box (Json.numField "n" back))
        equal (box (Some 0.125)) (box (Json.numField "x" back))
        equal (box (Some JNull)) (box (Json.field "bad" back))
        let session = Session(fun f -> failwithf "no data wanted: %s" f)
        equal true ((session.Handle "{\"op\":\"dance\"}").Contains "error")
        equal true ((session.Handle "not json").Contains "error"))

    test "Frost Wall: a row of Ice Crystals; the cast itself hits nothing" (fun () ->
        match Gems.skill db.Value ModDb.empty None { Gem = "Frost Wall"; Level = 20; Quality = 0; StatSet = 1; Supports = [] } with
        | Ok (s, _) ->
            let value name = s.Mods |> List.sumBy (fun m -> if m.Stat = Named name then m.Value else 0.0)
            // 5.6 m long, each crystal withstanding 12714, exploding over 2 m
            equal (56.0, 12714.0) (value "WallLength", value "CrystalLife")
            equal true (s.Mods |> List.exists (fun m -> m.Stat = Named "Crystals"))
            equal true (s.Mods |> List.exists (fun m -> m.Stat = Named "DetonatedBy:CrystalBreak"))
            equal (box (AreaAtTarget 20.0)) (box s.Delivery)
        | Error e -> failwith e)

    test "Requiem: no ammunition; 12 s of shots once 100 anguish has built up at 200 a minute" (fun () ->
        let crossbow = (Items.parse db.Value "Rarity: Normal\nMakeshift Crossbow\n--------\n").Weapon
        match Gems.skill db.Value ModDb.empty crossbow { Gem = "Requiem"; Level = 20; Quality = 0; StatSet = 1; Supports = [] } with
        | Ok (s, _) ->
            let value name = s.Mods |> List.sumBy (fun m -> if m.Stat = Named name then m.Value else 0.0)
            equal (12.0, 30.0) (value "WindowSeconds", value "WindowRecharge")
            equal (0, 0.0) (s.Clip, s.ReloadTime)
            // each shot comes down within 2.4 m of the target and hits what is within 1.6 m of that
            match s.Delivery with
            | Projectiles p -> equal (Some(24.0, 16.0)) p.Rain
            | d -> failwithf "%A" d
        | Error e -> failwith e)

    test "Hailstorm Rounds: no clip; the bolts that have built up (50 at most) all rain down at once" (fun () ->
        let crossbow = (Items.parse db.Value "Rarity: Normal\nMakeshift Crossbow\n--------\n").Weapon
        match Gems.skill db.Value ModDb.empty crossbow { Gem = "Hailstorm Rounds"; Level = 20; Quality = 0; StatSet = 1; Supports = [] } with
        | Ok (s, _) ->
            let value name = s.Mods |> List.sumBy (fun m -> if m.Stat = Named name then m.Value else 0.0)
            equal 50.0 (value "StoredBoltsMax")
            equal crossbow.Value.ReloadTime (value "StoredBoltEvery")
            equal (0, Some "StoredBolts") (s.Clip, s.Consumes)
            match s.Delivery with
            | Projectiles p ->
                // one projectile per stored bolt, each landing within 4 m of the target with an impact of 1 m
                equal (0, Some("StoredBolts", 1), Some(40.0, 10.0)) (p.Count, p.PerCharge, p.Rain)
            | d -> failwithf "%A" d
        | Error e -> failwith e)

    test "Ice Shot: the shards spring from the enemy hit and cannot hit it" (fun () ->
        let bow = (Items.parse db.Value "Rarity: Normal\nWarmonger Bow\n--------\n").Weapon
        match Gems.skill db.Value ModDb.empty bow { Gem = "Ice Shot"; Level = 20; Quality = 0; StatSet = 1; Supports = [] } with
        | Ok (s, _) ->
            let shards = s.Parts |> List.find (fun p -> p.Name.EndsWith "Shards")
            match shards.Delivery with
            | Projectiles p ->
                equal (box true) (box (p.SkipPrimary && p.FromImpact))
                // 300 in the data is the wiki's 135 degrees; 210 units/s for 0.2 s, speed varying by half
                equal (135.0, 42.0, 0.5) (p.Spread, p.Range, p.RangeVariation)
                // a lone enemy is hit by the arrow only; one standing behind it gets shards
                let at x = { EnemyDef.atLevel 83 1e6 with Name = sprintf "e%.0f" x; Position = Vec.make x 0.0; Size = 4.0 }
                let hit alive = Geometry.targetsFrom (Rng 1u) [] 100.0 shards.Delivery 1.0 (at 30.0) alive
                equal 0 (hit [ at 30.0 ]).Length
                equal (box true) (box (hit [ at 30.0; at 45.0 ] |> List.forall ((=) "e45") && not (hit [ at 30.0; at 45.0 ]).IsEmpty))
            | _ -> failwith "shards are projectiles"
        | Error e -> failwith e)

    test "Volcano: one eruption; the sprays rain down within 30 units, each with a radius of 6" (fun () ->
        match Gems.skill db.Value ModDb.empty None { Gem = "Volcano"; Level = 20; Quality = 0; StatSet = 1; Supports = [] } with
        | Ok (s, _) ->
            equal true (s.Mods |> List.exists (fun m -> m.Stat = Named "OncePerUse"))
            match (s.Parts |> List.find (fun p -> p.Name.EndsWith "Projectiles")).Delivery with
            | Projectiles p -> equal (Some(30.0, 6.0)) p.Rain
            | _ -> failwith "the sprays are projectiles"
            // the eruption's own spray: 4 more projectiles for each of the 3 stages after the first, once
            let first = s.Parts |> List.find (fun p -> p.Name = "Volcano: Eruption Projectiles")
            equal true (first.Mods |> List.exists (fun m -> m.Stat = Named "OncePerUse"))
            match first.Delivery with
            | Projectiles p -> equal 12 p.Count
            | _ -> failwith "the eruption's spray is projectiles"
        | Error e -> failwith e)

    test "Charge Regulation's buffs hold while a charge of the kind is held; Arc's infused form" (fun () ->
        match StatMap.meaning "charge_mastery_skill_speed_+%_with_frenzy_charges" 25.0, StatMap.meaning "charge_mastery_crit_chance_+%_with_power_charges" 30.0 with
        | Mods [ speed ], Mods [ crit ] ->
            let withCharge name = { Ctx.empty with Buffs = Map.ofList [ name, 1 ] }
            near 1.25 (Mods.mult (withCharge "FrenzyCharge") [ Speed ] (ModDb.ofList [ speed ]))
            near 1.0 (Mods.mult Ctx.empty [ Speed ] (ModDb.ofList [ speed ]))
            // 1.0: "30% increased Critical Hit Chance while you have a Power Charge" (was 26% more)
            equal (box Inc) (box crit.Kind)
            near 1.3 (Mods.mult (withCharge "PowerCharge") [ CritChance ] (ModDb.ofList [ crit ]))
        | a -> failwithf "%A" a
        let setup = { Gem = "Arc"; Level = 20; Quality = 0; StatSet = 1; Supports = [] }
        match Gems.skill db.Value ModDb.empty None setup, Behaviours.infusedCopy db.Value ModDb.empty None setup with
        | Ok (plain, _), Some (element, infused) ->
            equal "LightningInfusion" element
            // "100% more damage when Lightning Infused" (200% before 1.0), "Chains 6 additional times"
            near 2.0 (Mods.mult Ctx.empty [ Damage AllDamage ] (ModDb.ofList infused.Mods) / Mods.mult Ctx.empty [ Damage AllDamage ] (ModDb.ofList plain.Mods))
            match plain.Delivery, infused.Delivery with
            | Projectiles a, Projectiles b -> equal (a.Chains + 6) b.Chains
            | _ -> failwith "Arc is a projectile"
        | a -> failwithf "%A" a)

    test "Flask charges per kill follow the monster's power: half of it for a normal one, all for a magic one, twice for a rare or unique one" (fun () ->
        near 0.5 (RarityCharges.flaskChargesPerKill Normal)
        near 2.0 (RarityCharges.flaskChargesPerKill Magic)
        near 10.0 (RarityCharges.flaskChargesPerKill Rare)
        near 40.0 (RarityCharges.flaskChargesPerKill Unique))

    test "Freeze and Electrocution can be consumed once more on a rare enemy and twice more on a unique one; other states and rarities not" (fun () ->
        equal 0 (Rarity.consumedAgain "Frozen" Normal)
        equal 0 (Rarity.consumedAgain "Frozen" Magic)
        equal 1 (Rarity.consumedAgain "Frozen" Rare)
        equal 2 (Rarity.consumedAgain "Electrocuted" Unique)
        equal 0 (Rarity.consumedAgain "Shocked" Unique))

    test "Slow Magnitude scales Chill: the same cold hit chills 20% more with 20% increased Slow Magnitude" (fun () ->
        // 800 cold against an ailment threshold of 2000: a chill between the least and the most
        let chillOf (mods: Mod list) =
            let foe : Defender = { Level = 83; Mods = ModDb.ofList [ Mod.more AilmentThreshold ((2000.0 / Constants.ailmentThreshold 83 - 1.0) * 100.0) ] }
            let hit : HitResult = { Unmitigated = Map.ofList [ Cold, 800.0 ]; Dealt = Map.ofList [ Cold, 800.0 ]; Crit = false }
            Ailments.fromHit (Rng 1u) Ctx.empty (ModDb.ofList mods) foe hit
            |> List.tryPick (fun a -> match a with Status (Chill, m, _) -> Some m | _ -> None)
        match chillOf [], chillOf [ Mod.inc (Named "SlowMagnitude") 20.0 ] with
        | Some plain, Some more -> near (plain * 1.2) more
        | a -> failwithf "%A" a)

    test "Hailstorm Rounds rains from the centre outward" (fun () ->
        let setup = { Gem = "Hailstorm Rounds"; Level = 20; Quality = 0; StatSet = 1; Supports = [] }
        match Gems.skill db.Value ModDb.empty None setup with
        | Ok ({ Delivery = Projectiles p }, _) -> equal true p.RainOutward
        | a -> failwithf "%A" a)

    test "Freezing Mark: a hit on the marked, frozen enemy gives 30% of damage as extra cold for 10 s" (fun () ->
        let setup = { Gem = "Freezing Mark"; Level = 20; Quality = 0; StatSet = 1; Supports = [] }
        match Gems.skill db.Value ModDb.empty None setup with
        | Ok (s, _) ->
            match Behaviours.markBuff db.Value ModDb.empty setup s with
            // (and the mark is consumed by it: "granting you a Buff ... and Consuming the Mark")
            | [ { Hook = OnHit; Reaction = IfEnemyHas ("Mark:Freezing Mark", IfEnemyHas ("Frozen", GrantBuff (_, seconds, 1, mods))) }
                { Hook = OnHit; Reaction = IfEnemyHas ("Mark:Freezing Mark", IfEnemyHas ("Frozen", RemoveDebuff "Mark:Freezing Mark")) } ] ->
                near 10.0 seconds
                near 30.0 (Mods.sumBase Ctx.empty [ GainAs(Physical, Cold) ] (ModDb.ofList mods))
            | r -> failwithf "%A" r
        | Error e -> failwith e)

    test "Spearfield: the spears' explosions are what hits; fresh spears deal 80% less" (fun () ->
        let spear = (Items.parse db.Value "Rarity: Normal\nHardwood Spear\n--------\n").Weapon
        match Gems.skill db.Value ModDb.empty spear { Gem = "Spearfield"; Level = 20; Quality = 0; StatSet = 1; Supports = [] } with
        | Ok (s, _) ->
            let boom = s.Parts |> List.find (fun p -> p.Name.EndsWith "Explosion")
            // "Creates 1 Spear per 0.2 metres of Radius": 34 over the 6.9 m, each going off (0.6 m)
            // only under an enemy that stands on it
            match boom.Delivery with
            | Projectiles p ->
                equal 34 p.Count
                equal (Some(69.0, 6.0)) p.Rain
                equal true p.TouchTriggered
                // a cone in front of the player: nothing comes up behind them
                let at x = { EnemyDef.atLevel 83 1e6 with Name = sprintf "e%.0f" x; Position = Vec.make x 0.0; Size = 10.0 }
                let hits = [ for seed in 1u .. 50u do yield! Geometry.targetsFrom (Rng seed) [] 100.0 boom.Delivery 1.0 (at 30.0) [ at 30.0; at -30.0 ] ]
                equal true (not hits.IsEmpty && hits |> List.forall ((=) "e30"))
            | d -> failwithf "%A" d
            equal true (boom.Mods |> List.exists (fun m -> m.Stat = Damage AllDamage && m.Kind = More && m.Value = -80.0))
        | Error e -> failwith e)

    test "parts with their conditions: beams for other enemies, an explosion per ailment, a spike for a warcry" (fun () ->
        let flag name (sk: Skill) = sk.Mods |> List.exists (fun m -> m.Stat = Named name)
        let part gem weaponText (label: string) =
            let weapon = weaponText |> Option.bind (fun t -> (Items.parse db.Value t).Weapon)
            match Gems.skill db.Value ModDb.empty weapon { Gem = gem; Level = 20; Quality = 0; StatSet = 1; Supports = [] } with
            | Ok (s, _) -> s.Parts |> List.find (fun p -> p.Name.EndsWith label)
            | Error e -> failwith e
        let bow, mace, spear = Some "Rarity: Normal\nWarmonger Bow\n--------\n", Some "Rarity: Normal\nAkoyan Club\n--------\n", Some "Rarity: Normal\nHardwood Spear\n--------\n"
        match (part "Lightning Arrow" bow "Beam").Delivery with
        | Projectiles p -> equal true p.SkipPrimary
        | d -> failwithf "%A" d
        equal true (flag "DetonatedBy:Warcry" (part "Earthshatter" mace "Explosion"))
        let cold = part "Elemental Sundering" spear "Cold"
        equal true (flag "OnlyVs:Frozen" cold && flag "ConsumesVs" cold)
        equal true (flag "OnlyInfused:FireInfusion" (part "Fireball" None "Firebolts")))

    test "Sniper's Mark: the next crit on the marked enemy takes the mark and gives a Frenzy Charge" (fun () ->
        let setup = { Gem = "Sniper's Mark"; Level = 20; Quality = 0; StatSet = 1; Supports = [] }
        match Gems.skill db.Value ModDb.empty None setup with
        | Ok (s, _) ->
            match Behaviours.markBuff db.Value ModDb.empty setup s with
            | [ { Hook = OnCrit; Reaction = IfEnemyHas ("Mark:Sniper's Mark", GainResource ("FrenzyCharge", 1)) }
                { Hook = OnCrit; Reaction = IfEnemyHas ("Mark:Sniper's Mark", RemoveDebuff "Mark:Sniper's Mark") } ] -> ()
            | r -> failwithf "%A" r
        | Error e -> failwith e)

    test "perfect timing: the perfect hit replaces the normal one; the release follows the channel" (fun () ->
        let flag name (sk: Skill) = Mods.flag { Ctx.empty with SkillName = sk.Name } (Named name) (ModDb.ofList sk.Mods)
        let mace = (Items.parse db.Value "Rarity: Normal\nAkoyan Club\n--------\n").Weapon
        match Gems.skill db.Value ModDb.empty mace { Gem = "Perfect Strike"; Level = 20; Quality = 0; StatSet = 1; Supports = [] } with
        | Ok (s, _) ->
            let perfect = s.Parts |> List.find (fun p -> p.Name.EndsWith ": Perfect Strike")
            equal (box true) (box (flag "NoHitDamage" s && not (flag "NoHitDamage" perfect)))
            // 30% of the weapon's attack speed for the channel, then 35% of that for the release
            near (1.0 / (mace.Value.AttacksPerSecond * 0.3) * 1.35) s.BaseTime
        | Error e -> failwith e
        let bow = (Items.parse db.Value "Rarity: Normal\nWarmonger Bow\n--------\n").Weapon
        match Gems.skill db.Value ModDb.empty bow { Gem = "Snipe"; Level = 20; Quality = 0; StatSet = 1; Supports = [] } with
        | Ok (s, _) ->
            // against a frozen enemy the Icy Blast takes the place of the explosion
            let part (n: string) = s.Parts |> List.find (fun p -> p.Name.EndsWith n)
            equal (box true) (box (flag "NotVs:Frozen" (part "Explosion") && flag "OnlyVs:Frozen" (part "Icy Blast")))
        | Error e -> failwith e)

    test "parts for one state of the enemy; how many charges a skill consumes" (fun () ->
        let crossbow = (Items.parse db.Value "Rarity: Normal\nAlloy Crossbow\n--------\n").Weapon
        let spear = (Items.parse db.Value "Rarity: Normal\nHardwood Spear\n--------\n").Weapon
        let flag name (sk: Skill) = Mods.flag { Ctx.empty with SkillName = sk.Name } (Named name) (ModDb.ofList sk.Mods)
        match Gems.skill db.Value ModDb.empty crossbow { Gem = "Fragmentation Rounds"; Level = 20; Quality = 0; StatSet = 1; Supports = [] } with
        | Ok (s, _) ->
            // the "Vs Frozen" explosion only happens against a frozen enemy, and takes the freeze
            let vs = s.Parts |> List.find (fun p -> p.Name.EndsWith "Vs Frozen")
            equal (box true) (box (flag "OnlyVs:Frozen" vs && flag "ConsumesVs" vs))
            equal (box false) (box (flag "OnlyVs:Frozen" s))
        | Error e -> failwith e
        let count gem weapon =
            match Gems.skill db.Value ModDb.empty weapon { Gem = gem; Level = 20; Quality = 0; StatSet = 1; Supports = [] } with
            | Ok (s, _) -> Mods.sumBase Ctx.empty [ Named "ConsumeChargeCount" ] (ModDb.ofList s.Mods), s.Consumes
            | Error e -> failwith e
        // "Consumes a Frenzy Charge if you have one": one; "Consumes your Power Charges": all (0)
        equal (box (1.0, Some "FrenzyCharge")) (box (count "Explosive Spear" spear))
        equal (box 0.0) (box (fst (count "Falling Thunder" None))))

    test "a radius jewel also counts passives bought with weapon-set points, while that set is in hand" (fun () ->
        // socket 21984 (the API's jewel 20); Touch of the Grave (7782) and Bone Armour (33229) are notables next to it
        let jewel = "Jewel 20", "Rarity: Rare\nTest Curio\nTime-Lost Sapphire\n--------\nRadius: Large\n--------\nNotable Passive Skills in Radius also grant +10 to Strength"
        let str b = (stats b).Str
        let plain = str blank
        let withMain = str { blank with Items = [ jewel ]; TreeNodes = [ 21984; 7782; 33229 ] }
        let withSetOne = str { blank with Items = [ jewel ]; TreeNodes = [ 21984 ]; TreeNodesSet1 = [ 7782; 33229 ] }
        let withSetTwo = str { blank with Items = [ jewel ]; TreeNodes = [ 21984 ]; TreeNodesSet2 = [ 7782; 33229 ] }
        near (plain + 20.0) withMain
        near (plain + 20.0) withSetOne
        // the sheet is weapon set one's: set two's passives are not in hand
        near plain withSetTwo)

    test "damage per block chance and per lowest attribute read the sheet; the sheet follows the stronger weapon set" (fun () ->
        let c = Setup.loadWith db.Value treeJson { blank with ExtraLines = [ "+30 to Strength"; "+20 to Dexterity"; "+40 to Intelligence" ] } Options.defaults
        let v = c.Vitals
        equal (box (int (min v.Str (min v.Dex v.Int)))) (box (c.Resources |> List.pick (fun (k, n) -> if k = "LowestAttribute" then Some n else None)))
        match StatMap.meaning "damage_+%_per_5_of_your_lowest_attribute" 2.0, StatMap.meaning "damage_+%_per_1%_block_chance" 1.0 with
        | Mods [ a ], Mods [ b ] ->
            equal (box [ PerStack("LowestAttribute", 5.0) ]) (box a.Conds)
            equal (box [ PerStack("BlockChance", 1.0) ]) (box b.Conds)
        | m -> failwithf "%A" m
        // a bare spear in set one and a much better one in set two: the sheet is set two's
        let weak = "Weapon 1", "Rarity: Normal\nHardwood Spear\n--------\n+10 to Strength"
        let strong = "Weapon 1 Swap", "Rarity: Rare\nTest Spear\nHardwood Spear\n--------\n300% increased Physical Damage\n+50 to Strength"
        let both = Setup.loadWith db.Value treeJson { blank with Items = [ weak; strong ] } Options.defaults
        let plain = Setup.loadWith db.Value treeJson blank Options.defaults
        near (plain.Vitals.Str + 50.0) both.Vitals.Str)

    test "a character that gains from moving moves, if its skill can be used on the move" (fun () ->
        let gem name = { Name = name; Level = 20; Quality = 0; Enabled = true; IsSupport = false; StatSet = 1; Minion = None; Count = None; Corrupted = false }
        let group name = { Label = ""; Slot = ""; Enabled = true; Gems = [ gem name ] }
        let bow = "Weapon 1", "Rarity: Normal\nCrude Bow\n--------\n"
        let moving lines name =
            let c = Setup.loadWith db.Value treeJson { blank with Items = [ bow ]; Groups = [ group name ]; ExtraLines = lines } Options.defaults
            (Setup.player c Options.defaults [ Spam name ] None).Resources |> List.exists (fun (k, n) -> k = "Moving" && n > 0)
        let bonus = [ "20% increased Attack Damage while moving" ]
        // Lightning Arrow can be used while moving; Comet cannot
        equal (box true) (box (moving bonus "Lightning Arrow"))
        equal (box false) (box (moving [] "Lightning Arrow"))
        equal (box false) (box (moving bonus "Comet")))

    test "parts of a skill that need something: a state of the enemy, a charge, an infusion, a detonator, a corpse" (fun () ->
        let built gem weapon =
            match Gems.skill db.Value ModDb.empty weapon { Gem = gem; Level = 20; Quality = 0; StatSet = 1; Supports = [] } with
            | Ok (s, _) -> s
            | Error e -> failwith e
        let has (sk: Skill) name = sk.Mods |> List.exists (fun m -> m.Stat = Named name)
        let part (sk: Skill) (label: string) = sk.Parts |> List.find (fun p -> p.Name.EndsWith label)
        let staff = (Items.parse db.Value "Rarity: Normal\nAegis Quarterstaff\n--------\n").Weapon
        let mace = (Items.parse db.Value "Rarity: Normal\nAnvil Maul\n--------\n").Weapon
        let crossbow = (Items.parse db.Value "Rarity: Normal\nAlloy Crossbow\n--------\n").Weapon
        let spear = (Items.parse db.Value "Rarity: Normal\nAkoyan Spear\n--------\n").Weapon
        // Siphoning Strike's shockwave needs a shocked enemy and takes the shock
        let siphon = part (built "Siphoning Strike" staff) "Shockwave"
        equal (box true) (box (has siphon "OnlyVs:Shocked" && has siphon "ConsumesVs"))
        // Boneshatter's shockwave needs the heavy stun
        equal (box true) (box (has (part (built "Boneshatter" mace) "Shockwave") "OnlyVs:HeavilyStunned"))
        // Stormblast Bolts wait for a detonator; Spear Throw's explosion needs a frenzy charge
        equal (box true) (box (has (part (built "Stormblast Bolts" crossbow) "Explosion") "DetonatedBy:Type:Detonator"))
        equal (box true) (box (has (part (built "Spear Throw" spear) "Explosion") "OnlyWithCharge"))
        // Firestorm's ice bolts need a cold infusion; Lightning Warp only does something in culling range
        equal (box true) (box (has (part (built "Firestorm" None) "Ice Bolts") "OnlyInfused:ColdInfusion"))
        equal (box true) (box (has (built "Lightning Warp" None) "OnlyVs:Cullable"))
        // in a fight against a lone boss: no shock, no charge, no corpse
        let gem name = { Name = name; Level = 20; Quality = 0; Enabled = true; IsSupport = false; StatSet = 1; Minion = None; Count = None; Corrupted = false }
        let run name items =
            let b = { blank with Items = items; Groups = [ { Label = ""; Slot = ""; Enabled = true; Gems = [ gem name ] } ]; ExtraLines = [ "+5000 to maximum Mana"; "+5000 to Accuracy Rating" ] }
            let o = { Options.defaults with MaxTime = 10.0; Immortal = true }
            let c = Setup.loadWith db.Value treeJson b o
            Sim.run (Setup.fight c o (Setup.player c o [ Spam name ] None) (Encounter.boss 83 Rarity.defaults 30.0 |> List.map (fun e -> { e with Life = 1e13 }))) 1u
        let boneshatter = run "Boneshatter" [ "Weapon 1", "Rarity: Normal\nAnvil Maul\n--------\n" ]
        equal (box true) (box (boneshatter.Counts.ContainsKey "hits:Boneshatter" && not (boneshatter.Counts.ContainsKey "hits:Boneshatter: Shockwave")))
        // Detonate Dead needs a corpse: none beside a living boss
        equal (box false) (box ((run "Detonate Dead" []).Counts.ContainsKey "uses:Detonate Dead")))

    test "low life only where the build keeps itself there; fewer enemies to be surrounded" (fun () ->
        let bonus = [ "30% increased Damage while on Low Life" ]
        let start b = (Setup.loadWith db.Value treeJson b Options.defaults).Vitals.StartLife
        let shield = item "Helmet" [ "Energy Shield: 100" ]
        // nothing recovers life and the build has a low-life bonus: starts there
        near 0.35 (start { blank with ExtraLines = bonus })
        // no bonus, or some recovery: full life
        near 1.0 (start blank)
        near 1.0 (start { blank with ExtraLines = bonus @ [ "5 Life Regeneration per second" ] })
        // "Your Life cannot change while you have Energy Shield" keeps it there despite regeneration
        near 0.35 (start { blank with Items = [ shield ]; ExtraLines = bonus @ [ "5 Life Regeneration per second"; "Your Life cannot change while you have Energy Shield" ] })
        near 0.35 (Setup.loadWith db.Value treeJson blank { Options.defaults with LowLife = true }).Vitals.StartLife
        equal (box 1) (box (Setup.loadWith db.Value treeJson { blank with ExtraLines = [ "Require 4 fewer enemies to be Surrounded" ] } Options.defaults).Vitals.SurroundedAt))

    test "the sheet of the second weapon set counts its weapons, not the first set's" (fun () ->
        let b = { blank with Items = [ item "Weapon 1" [ "+30 to Strength" ]; item "Weapon 1 Swap" [ "+10 to Strength" ]
                                       "Weapon 2", "Rarity: Rare\nTest Shield\n--------\nArmour: 200"
                                       "Weapon 2 Swap", "Rarity: Rare\nOther Shield\n--------\nArmour: 50" ] }
        let one = stats b
        let two = Defence.computeWith (Map.ofList [ "WeaponSetTwo", 1 ]) bases (sheetOf b)
        near 20.0 (one.Str - two.Str)
        near 4.0 (one.Armour / two.Armour))

    test "spell damage per 100 maximum mana counts the hundreds of mana" (fun () ->
        let ms = match StatMap.meaning "spell_damage_+%_per_100_maximum_mana" 3.0 with Mods ms -> ms | m -> failwithf "%A" m
        let db = ModDb.ofList ms
        let spell = { Ctx.empty with SkillTags = Set.ofList [ Spell ]; Buffs = Map.ofList [ "MaxMana100", 12 ] }
        // 1234 mana: 12 hundreds x 3%
        near 1.36 (Mods.inc spell [ Damage AllDamage ] db)
        near 1.0 (Mods.inc { spell with SkillTags = Set.ofList [ Attack ] } [ Damage AllDamage ] db))

    test "spirit: flat amounts, a sceptre's own value, the weapon set in hand; minions from what is left" (fun () ->
        let sceptre slot = slot, "Rarity: Rare\nTest Sceptre\n--------\nSpirit: 120\n--------\n30% increased Spirit\n"
        let helmet = item "Helmet" [ "Armour: 100"; "--------"; "+50 to Spirit" ]
        let quest = [ "+100 to Spirit" ]
        // the sceptre's own "30% increased Spirit" is already in the 120 it shows
        near 270.0 (let b = { blank with Items = [ sceptre "Weapon 2"; helmet ]; ExtraLines = quest } in Behaviours.spiritTotal (sheetOf b) b)
        // a sceptre in weapon set two counts only while that set is in hand
        near 150.0 (let b = { blank with Items = [ sceptre "Weapon 2 Swap"; helmet ]; ExtraLines = quest } in Behaviours.spiritTotal (sheetOf b) b)
        let setTwo (b: PobBuild) = let sh = sheetOf b in { sh with Mods = sh.Mods @ [ Mod.base' (Named "Sheet:SpiritSetTwo") 1.0 ] }
        near 270.0 (let b = { blank with Items = [ sceptre "Weapon 2 Swap"; helmet ]; ExtraLines = quest } in Behaviours.spiritTotal (setTwo b) b)
        near 150.0 (let b = { blank with Items = [ sceptre "Weapon 2"; helmet ]; ExtraLines = quest } in Behaviours.spiritTotal (setTwo b) b)
        // "-1 to Spirit per 2 Levels" at level 91: 45 less
        near 105.0 (let b = { blank with Level = 91; Items = [ helmet ]; ExtraLines = quest @ [ "-1 to Spirit per 2 Levels" ] } in Behaviours.spiritTotal (sheetOf b) b)
        // "Cannot gain Spirit from Equipment": neither the sceptre's 120 nor the helmet's 50
        near 100.0 (let b = { blank with Items = [ sceptre "Weapon 2"; helmet ]; ExtraLines = quest @ [ "Cannot gain Spirit from Equipment" ] } in Behaviours.spiritTotal (sheetOf b) b)
        // "+3 to Spirit per Idol socketed in your Equipment" with two idols in the helmet
        near 156.0 (let b = { blank with Items = [ item "Helmet" [ "Armour: 100"; "Idols socketed: 2"; "--------"; "+50 to Spirit" ] ]; ExtraLines = quest @ [ "+3 to Spirit per Idol socketed in your Equipment" ] } in Behaviours.spiritTotal (sheetOf b) b)
        near 150.0 (let b = { blank with Items = [ helmet ]; ExtraLines = quest } in Behaviours.spiritTotal (sheetOf b) b)
        // Skeletal Warriors: 20 Spirit each at level 20, the first two free; Herald of Thunder 30
        let gem name = { Name = name; Level = 20; Quality = 0; Enabled = true; IsSupport = false; StatSet = 1; Minion = None; Count = None; Corrupted = false }
        let group name = { Label = ""; Slot = ""; Enabled = true; Gems = [ gem name ] }
        let b = { blank with Items = [ helmet ]; ExtraLines = quest; Groups = [ group "Skeletal Warrior"; group "Herald of Thunder" ] }
        let uses = Behaviours.spiritUses db.Value (sheetOf b) b
        let counts = Behaviours.minionCounts 150.0 uses
        // 150 - 30 = 120 spare: 6 paid minions and 2 free
        equal (box 8) (box counts.["Skeletal Warrior"])
        // the player said 3 Warriors (one paid, 20): the Snipers share what is left, 100 at 30 each
        let said = { blank with Items = [ helmet ]; ExtraLines = quest; Groups = [ { Label = ""; Slot = ""; Enabled = true; Gems = [ { gem "Skeletal Warrior" with Count = Some 3 } ] }; group "Skeletal Sniper"; group "Herald of Thunder" ] }
        let counts = Behaviours.minionCounts 150.0 (Behaviours.spiritUses db.Value (sheetOf said) said)
        equal (box 3) (box counts.["Skeletal Warrior"])
        equal (box 3) (box counts.["Skeletal Sniper"])
        // and "count|group|gem|minions" says it
        let edited = Report.editGems db.Value "count|1|0|5" b
        equal (box 5) (box (Behaviours.minionCounts 150.0 (Behaviours.spiritUses db.Value (sheetOf edited) edited)).["Skeletal Warrior"])
        // "Minions have 25% increased Reservation": 25 Spirit each; 40% increased efficiency of non-Minion skills: the Herald 30 / 1.4
        let b = { b with ExtraLines = quest @ [ "Minions have 25% increased Reservation"; "40% increased Reservation Efficiency of non-Minion Skills" ] }
        let uses = Behaviours.spiritUses db.Value (sheetOf b) b
        near 25.0 (uses |> List.sumBy (fun u -> u.PerMinion))
        near (30.0 / 1.4) (uses |> List.sumBy (fun u -> u.Flat)))

    test "spirit reservation: granted skills are free, quality and tree efficiency, corrupted items" (fun () ->
        let gem name q = { Name = name; Level = 20; Quality = q; Enabled = true; IsSupport = false; StatSet = 1; Minion = None; Count = None; Corrupted = false }
        let group slot name q = { Label = ""; Slot = slot; Enabled = true; Gems = [ gem name q ] }
        let cost (b: PobBuild) name = Behaviours.spiritUses db.Value (sheetOf b) b |> List.filter (fun u -> u.Gem = name) |> List.sumBy (fun u -> u.Flat)
        // Cast on Critical: 100 Spirit; 0.5% reservation efficiency per quality
        near 100.0 (cost { blank with Groups = [ group "" "Cast on Critical" 0 ] } "Cast on Critical")
        // a companion and a spectre named by their monster reserve the monster's own Spirit
        // (Rabid Dog: 30 as a companion, 50 as a spectre; the variant with the most skills)
        let perMinion (b: PobBuild) name = Behaviours.spiritUses db.Value (sheetOf b) b |> List.filter (fun u -> u.Gem = name) |> List.sumBy (fun u -> u.PerMinion)
        let dog = db.Value.Minions |> Map.toList |> List.map snd |> List.filter (fun m -> m.Name = "Rabid Dog") |> List.sortByDescending (fun m -> m.SkillList.Length) |> List.head
        near dog.CompanionReservation (perMinion { blank with Groups = [ group "" "Companion: Rabid Dog" 0 ] } "Companion: Rabid Dog")
        near dog.SpectreReservation (perMinion { blank with Groups = [ group "" "Spectre: Rabid Dog" 0 ] } "Spectre: Rabid Dog")
        equal (box true) (box (Gems.data db.Value "Companion: Rabid Dog").IsSome)
        // a grenade's blast and Frost Bomb's detonation come when the fuse ends: 3 s for
        // Explosive Grenade, 4 s for Frost Bomb, 40% less with Short Fuse I
        let delay gem supports =
            match Gems.skill db.Value ModDb.empty None { Gem = gem; Level = 20; Quality = 0; StatSet = 1; Supports = supports } with
            | Ok (s, _) -> s.HitDelay
            | Error e -> failwith e
        near 3.0 (delay "Explosive Grenade" [])
        near 4.0 (delay "Frost Bomb" [])
        near 2.4 (delay "Frost Bomb" [ "Short Fuse I", 1 ])
        // "20% increased Grenade Detonation Time": a grenade's fuse only
        let later gem =
            match Gems.skill db.Value (ModDb.ofList [ Mod.inc (Named "GrenadeFuse") 20.0 ]) None { Gem = gem; Level = 20; Quality = 0; StatSet = 1; Supports = [] } with
            | Ok (s, _) -> s.HitDelay
            | Error e -> failwith e
        near 3.6 (later "Explosive Grenade")
        near 4.0 (later "Frost Bomb")
        equal (box ([]: string list)) (box (Gems.unmodelledTypes db.Value "Frost Bomb" |> List.filter ((=) "DetonatesAfterTime")))
        // (a lodged Explosive Spear: its explosion waits the detonation time, Behaviours.detonation)
        equal (box ([]: string list)) (box (Gems.unmodelledTypes db.Value "Explosive Spear" |> List.filter ((=) "DetonatesAfterTime")))
        // a skill with no gem of its own, by its name: Punch (the unarmed attack) is an attack
        match Gems.data db.Value "Punch" with
        | Some d -> equal (box true) (box (d.Types.Contains "Attack" && d.Types.Contains "Melee"))
        | None -> failwith "Punch not found"
        near (100.0 / 1.1) (cost { blank with Groups = [ group "" "Cast on Critical" 20 ] } "Cast on Critical")
        // a skill an item grants reserves nothing
        near 0.0 (cost { blank with Groups = [ group "granted" "Cast on Critical" 0 ] } "Cast on Critical")
        // "Meta Skills have 20% increased Reservation Efficiency" adds to the quality's 10%; a herald is not meta
        let tree = { blank with ExtraLines = [ "Meta Skills have 20% increased Reservation Efficiency"; "8% increased Reservation Efficiency of Herald Skills" ]
                                Groups = [ group "" "Cast on Critical" 20; group "" "Herald of Thunder" 0 ] }
        near (100.0 / 1.3) (cost tree "Cast on Critical")
        near (30.0 / 1.08) (cost tree "Herald of Thunder")
        // "Persistent Buffs have 50% less Reservation"
        near 15.0 (cost { blank with ExtraLines = [ "Persistent Buffs have 50% less Reservation" ]; Groups = [ group "" "Herald of Thunder" 0 ] } "Herald of Thunder")
        // supports: Clarity II adds 20 Spirit to a persistent buff; Heightened Curse's 140% is for
        // the curse socketed in a meta gem, not for the meta gem
        let sup name = { Name = name; Level = 1; Quality = 0; Enabled = true; IsSupport = true; StatSet = 1; Minion = None; Count = None; Corrupted = false }
        let withGems gems = { blank with Groups = [ { Label = ""; Slot = ""; Enabled = true; Gems = gems } ] }
        near 50.0 (cost (withGems [ gem "Herald of Thunder" 0; sup "Clarity II" ]) "Herald of Thunder")
        near 100.0 (cost (withGems [ gem "Cast on Critical" 0; gem "Enfeeble" 0; sup "Heightened Curse" ]) "Cast on Critical")
        // Dialla's Desire: 90% reservation
        near 27.0 (cost (withGems [ gem "Herald of Thunder" 0; sup "Dialla's Desire" ]) "Herald of Thunder")
        // "1% increased Spirit for each Corrupted Item Equipped"
        let corrupt slot = slot, "Rarity: Rare\nTest Helm\n--------\nArmour: 100\n--------\n+100 to Spirit\n1% increased Spirit for each Corrupted Item Equipped\n--------\nCorrupted\n"
        let b = { blank with Items = [ corrupt "Helmet" ] }
        near 101.0 (Behaviours.spiritTotal (sheetOf b) b))

    test "api: gem quality only when shown, weapon set passives" (fun () ->
        let json =
            """{"character":{"level":5,"class":"Witch","equipment":[],"jewels":[],
               "skills":[{"typeLine":"Spark","properties":[{"name":"Level","values":[["5",0]]}]},
                         {"typeLine":"Comet","properties":[{"name":"Level","values":[["7",0]]},{"name":"[Quality]","values":[["+12%",1]]}]}],
               "passives":{"hashes":[1,2],"specialisations":{"set1":[3],"set2":[4,5]}}}}"""
        let b, _ = Api.read json
        equal (box [ 0; 12 ]) (box (b.Groups |> List.map (fun g -> g.Gems.Head.Quality)))
        equal (box ([ 1; 2 ], [ 3 ], [ 4; 5 ])) (box (b.TreeNodes, b.TreeNodesSet1, b.TreeNodesSet2)))

    test "gem: a crossbow gem is its shot, loaded from its ammunition" (fun () ->
        let crossbow = (Items.parse db.Value "Rarity: Normal\nAlloy Crossbow\n--------\n").Weapon
        match Gems.skill db.Value ModDb.empty crossbow { Gem = "Glacial Bolt"; Level = 20; Quality = 0; StatSet = 1; Supports = [] } with
        | Ok (s, _) ->
            equal (box "Glacial Bolt") (box s.Name)
            equal (box 1) (box s.Clip)
            // Alloy Crossbow: reload 0.7 s; a shot costs 49 mana at level 20 (1.0: the shot's cost, paid with every shot); the shot deals 145% of weapon damage
            near 0.7 s.ReloadTime
            near 49.0 s.Cost
            near 1.45 s.BaseMultiplier
            equal (box true) (box (s.Tags.Contains Projectile))
        | Error e -> failwith e
        match Gems.skill db.Value ModDb.empty crossbow { Gem = "Rapid Shot"; Level = 20; Quality = 0; StatSet = 1; Supports = [] } with
        | Ok (s, _) -> equal (box 100) (box s.Clip)
        | Error e -> failwith e)

    test "Charged Staff: its shockwave is set off by quarterstaff attacks while the buff is up, with the gem's supports" (fun () ->
        let gem name support = { Name = name; Level = 20; Quality = 0; Enabled = true; IsSupport = support; StatSet = 1; Minion = None; Count = None; Corrupted = false }
        let group gems = { Label = ""; Slot = ""; Enabled = true; Gems = gems }
        let fight (staffGems: PobGem list) charges =
            let b =
                { blank with
                    Items = [ "Weapon 1", "Rarity: Normal\nAegis Quarterstaff\n--------\n" ]
                    Groups = (if staffGems.IsEmpty then [] else [ group staffGems ]) @ [ group [ gem "Falling Thunder" false ] ]
                    ExtraLines = [ "+400 to maximum Mana"; "+5000 to Accuracy Rating" ] }
            let o = { Options.defaults with MaxTime = 5.0; StartPowerCharges = Some charges }
            let c = Setup.loadWith db.Value treeJson b o
            let player = Setup.player c o [ KeepBuff "Charged Staff"; Spam "Falling Thunder" ] None
            player, Setup.fight c o player (Encounter.boss 83 Rarity.defaults 30.0 |> List.map (fun e -> { e with Life = 1e13; Attack = None }))
        let name = "Charged Staff: Charged Shockwave"
        let player, plain = fight [ gem "Charged Staff" false ] 3
        let wave = player.Skills |> List.find (fun s -> s.Name = name)
        // level 20: 66% of weapon damage (`ChargedStaffShockwavePlayer` baseMultiplier), a cone of 5 m
        // and 45 degrees, 1.5 m wide where it begins; 80% of physical converted to lightning.
        // Aegis Quarterstaff 63 to 104: x 0.66 = 41.58 to 68.64, a fifth of it physical
        near 0.66 wave.BaseMultiplier
        equal (box (Cone(50.0, 45.0, 15.0))) (box wave.Delivery)
        equal (box true) (box (wave.Tags.Contains Triggered && wave.Tags.Contains Attack && wave.Tags.Contains Quarterstaff))
        near 0.0 wave.Cost
        let ranges = Hit.ranges (Skill.ctx wave false Map.empty Map.empty) (ModDb.ofList wave.Mods) wave
        near 8.316 (Map.find Physical ranges).Min
        near 13.728 (Map.find Physical ranges).Max
        near 33.264 (Map.find Lightning ranges).Min
        near 54.912 (Map.find Lightning ranges).Max
        // the fight starts with the buff up (three charges, 18 s): one shockwave with every Falling
        // Thunder that lands (the last one's slam may come after the fight is over)
        let count (o: Outcome) k = Map.tryFind k o.Counts |> Option.defaultValue 0
        let o = Sim.run plain 1u
        equal (box true) (box (count o "uses:Falling Thunder" > 1))
        equal (box true) (box (count o ("uses:" + name) = count o "uses:Falling Thunder" || count o ("uses:" + name) = count o "uses:Falling Thunder" - 1))
        equal (box (count o ("uses:" + name))) (box (count o ("hits:" + name)))
        // it is set off when the attack lands: every shockwave strikes at the time of a slam's
        // strike, right after it, and none before the first slam
        let slams, waves = ResizeArray<float>(), ResizeArray<float>()
        let order = ResizeArray<string>()
        Sim.traced (fun t kind who what _ ->
            if kind = "Strike" && who = "Player" then
                if what = "Falling Thunder" then (slams.Add t; order.Add "slam")
                elif what = name then (waves.Add t; order.Add "wave")) plain 1u |> ignore
        equal (box true) (box (waves.Count > 1 && waves |> Seq.forall (fun t -> slams.Contains t)))
        equal (box "slam") (box order.[0])
        equal (box true) (box (order |> Seq.pairwise |> Seq.forall (fun (a, b) -> a <> b)))
        equal (box true) (box (o.DamageBy.ContainsKey(name + " (hit)")))
        near 0.0 (Map.tryFind "leech" o.ManaGained |> Option.defaultValue 0.0)
        // Mana Leech in the Charged Staff group is for the shockwave: its hits leech
        let _, leeching = fight [ gem "Charged Staff" false; gem "Mana Leech" true ] 3
        let l = Sim.run leeching 1u
        equal (box true) (box ((Map.tryFind "leech" l.ManaGained |> Option.defaultValue 0.0) > 0.0))
        // without the buff (no charges to make it of) no shockwave, and none without the gem
        equal (box 0) (box (count (Sim.run (snd (fight [ gem "Charged Staff" false ] 0)) 1u) ("uses:" + name)))
        equal (box 0) (box (count (Sim.run (snd (fight [] 3)) 1u) ("uses:" + name)))
        // the flat engine plays the same
        for f in [ plain; leeching ] do
            match Flat.compile f with
            | Ok p -> equal (box (sprintf "%A" (Sim.run f 2u))) (box (sprintf "%A" (Flat.run p 2u)))
            | Error e -> failwith e)

    test "a cone reaches from the player towards the target and widens" (fun () ->
        let foe name x y = { (Encounter.boss 83 Rarity.defaults 30.0).Head with Name = name; Position = Vec.make x y; Size = 5.0 }
        let primary = foe "ahead" 30.0 0.0
        // 5 m long, 45 degrees in all, 1.5 m wide at the player: at 40 units along it is
        // 7.5 + 40 tan 22.5 = 24.1 units to either side, and an enemy 5 units across reaches in
        let all =
            [ primary; foe "beside it" 40.0 25.0; foe "too far aside" 40.0 32.0; foe "at the side" 0.0 30.0
              foe "behind" -20.0 0.0; foe "at the end" 54.0 0.0; foe "beyond" 60.0 0.0 ]
        let hit = Geometry.targetsFrom (Rng 1u) [] 30.0 (Cone(50.0, 45.0, 15.0)) 1.0 primary all
        equal (box [ "ahead"; "beside it"; "at the end" ]) (box hit))

    test "gem: a staged channel is one use to full stages" (fun () ->
        match Gems.skill db.Value ModDb.empty None { Gem = "Flameblast"; Level = 20; Quality = 0; StatSet = 1; Supports = [] } with
        | Ok (s, _) ->
            // 10 stages of 0.25 s and a 0.6 s release; 75% more damage and 6 units of radius per stage
            near (10.0 * 0.25 + 0.6) s.BaseTime
            near 8.5 (Mods.mult { Ctx.empty with SkillTags = s.Tags } [ Damage AllDamage ] (ModDb.ofList s.Mods))
            equal (box (AreaAroundSelf 60.0)) (box s.Delivery)
        | Error e -> failwith e)

    test "Hollow Palm Technique: empty hands attack as with a quarterstaff, damage by skill level, speed per item evasion, crit per item energy shield" (fun () ->
        let lines =
            [ "Can Attack as though using a Quarterstaff while both of your hand slots are empty"
              "Unarmed Attacks that would use an Equipped Quarterstaff's damage have:"
              "Base Unarmed Physical damage replaced with damage based on their Skill Level"
              "1% more Attack Speed per 75 Item Evasion on Equipped Armour Items"
              "+0.1% to Critical Hit Chance per 10 Item Energy Shield on Equipped Armour Items" ]
        let body = item "Body Armour" [ "Evasion Rating: 310"; "Energy Shield: 105"; "--------" ]
        let sh = sheetOf { blank with Items = [ body ]; ExtraLines = lines }
        equal (box ([]: string list)) (box sh.Coverage.UnknownText)
        equal (box true) (box (sh.MainHand |> Option.exists (fun w -> List.contains (Tag "HollowPalm") w.Tags)))
        let sdb = ModDb.ofList sh.Mods
        let ctx = { Ctx.empty with SkillTags = Set.ofList [ Attack; Tag "HollowPalm" ] }
        // 310 evasion: 4 x 1% more attack speed; 105 energy shield: 10 x 0.1% critical hit chance
        near 1.04 (Mods.more ctx [ Speed ] sdb)
        near 1.0 (Mods.sumBase ctx [ CritChance ] sdb)
        near 1.0 (Mods.more { ctx with SkillTags = Set.ofList [ Attack ] } [ Speed ] sdb)
        // level 20: 180 to 270 physical before the skill's own multiplier (level 1: 11 to 17)
        let dmg level =
            match Gems.skill db.Value sdb sh.MainHand { Gem = "Quarterstaff Strike"; Level = level; Quality = 0; StatSet = 1; Supports = [] } with
            | Ok (s, _) -> s.BaseDamage.[Physical]
            | Error e -> failwith e
        near 180.0 (dmg 20).Min
        near 270.0 (dmg 20).Max
        near 11.0 (dmg 1).Min
        // a weapon in hand: no such weapon
        let armed = sheetOf { blank with Items = [ body; "Weapon 1", "Rarity: Rare\nTest Staff\nWrapped Quarterstaff\n--------\nPhysical Damage: 10-20\nAttacks per Second: 1.40\n" ]; ExtraLines = lines }
        equal (box false) (box (armed.MainHand |> Option.exists (fun w -> List.contains (Tag "HollowPalm") w.Tags))))

    test "Non-Unique Life Flasks apply their Effects constantly: so much life a second, never drunk" (fun () ->
        let flask rarity = "Flask 1", sprintf "Rarity: %s\nTest Flask\nUltimate Life Flask\n--------\nFlask: Recovers 900 Life over 3 Seconds\nFlask: Consumes 10 of 75 Charges on use\n" rarity
        let lines = [ "Non-Unique Life Flasks apply their Effects constantly"; "Recovery from Life Flasks cannot be Instant"; "Recovery from your Life Flasks cannot be applied to anything other than you" ]
        let sh = sheetOf { blank with Items = [ flask "Magic" ]; ExtraLines = lines }
        equal (box ([]: string list)) (box sh.Coverage.UnknownText)
        let named n (s: CharacterSheet) = Mods.sumBase Ctx.empty [ Named n ] (ModDb.ofList s.Mods)
        near 300.0 (named "ConstantLifeRecovery" sh)
        equal (box true) (box sh.LifeFlask.IsNone)
        // a unique flask, or no such line: a flask to drink
        let unique = sheetOf { blank with Items = [ flask "Unique" ]; ExtraLines = lines }
        near 0.0 (named "ConstantLifeRecovery" unique)
        equal (box true) (box unique.LifeFlask.IsSome)
        equal (box true) (box (sheetOf { blank with Items = [ flask "Magic" ] }).LifeFlask.IsSome))

    test "gem: shield attacks hit with the shield, scaled by its armour" (fun () ->
        let mods armour = ModDb.ofList [ Mod.base' (Named "ShieldArmour") armour ]
        let build armour =
            match Gems.skill db.Value (mods armour) None { Gem = "Resonating Shield"; Level = 20; Quality = 0; StatSet = 1; Supports = [] } with
            | Ok (s, _) -> s
            | Error e -> failwith e
        // level 20: 103-155 physical, +5 to 7 per 15 armour on the shield; 0.8 s attack time
        let bare, armoured = build 0.0, build 300.0
        near 103.0 bare.BaseDamage.[Physical].Min
        near 155.0 bare.BaseDamage.[Physical].Max
        near (103.0 + 5.0 * 20.0) armoured.BaseDamage.[Physical].Min
        near (155.0 + 7.0 * 20.0) armoured.BaseDamage.[Physical].Max
        near 0.8 bare.BaseTime)

    test "gem: a channelled skill with a cooldown is held for its minimum channel time" (fun () ->
        let mace = (Items.parse db.Value "Rarity: Normal\nPlated Mace\n--------\n").Weapon
        match Gems.skill db.Value ModDb.empty mace { Gem = "Flame Breath"; Level = 20; Quality = 0; StatSet = 1; Supports = [] } with
        | Ok (s, _) ->
            // 3 s minimum channel, hitting once per attack time throughout
            near 3.0 s.BaseTime
            if s.Hits.Length < 5 then failwithf "expected a hit per attack time, got %d" s.Hits.Length
            near 1.0 (fst (List.last s.Hits))
        | Error e -> failwith e)

    test "Blasphemy: socketed curses become auras at the gem's reduced effect" (fun () ->
        let gem name support = { Name = name; Level = 20; Quality = 0; Enabled = true; IsSupport = support; StatSet = 1; Minion = None; Count = None; Corrupted = false }
        let group = { Label = ""; Slot = ""; Enabled = true; Gems = [ gem "Blasphemy" false; gem "Despair" false ] }
        let b = { blank with Groups = [ group ] }
        let sheet = sheetOf b
        match Behaviours.curseAuras db.Value sheet b with
        | [ name, _, [ m ] ], _ ->
            equal (box "Curse:Despair") (box name)
            equal (box (Resist Chaos)) (box m.Stat)
            // Despair alone, for comparison: the aura has 41% less effect at level 20
            match Gems.skill db.Value ModDb.empty None { Gem = "Despair"; Level = 20; Quality = 0; StatSet = 1; Supports = [] } with
            | Ok (s, _) ->
                match Behaviours.curseOf db.Value ModDb.empty { Gem = "Despair"; Level = 20; Quality = 0; StatSet = 1; Supports = [] } s with
                | Some (_, _, [ full ], _) -> near (full.Value * 0.59) m.Value
                | other -> failwithf "unexpected curse %A" other
            | Error e -> failwith e
        | other -> failwithf "unexpected auras %A" other
        // and Blasphemy is not a trigger gem
        equal (box 0) (box (Behaviours.metas db.Value sheet b false).Length))

    test "curses land after their activation delay and are not cast again meanwhile" (fun () ->
        let setup = { Gem = "Despair"; Level = 20; Quality = 0; StatSet = 1; Supports = [] }
        match Gems.skill db.Value ModDb.empty None setup with
        | Ok (s, _) ->
            // curse_delay_duration_ms = 1500
            near 1.5 (Behaviours.curseDelay db.Value ModDb.empty setup s)
            near 1.2 (Behaviours.curseDelay db.Value (ModDb.ofList (match StatMap.meaning "curse_delay_+%" -20.0 with Mods ms -> ms | _ -> [])) setup s)
            near 0.0 (Behaviours.curseDelay db.Value (ModDb.ofList (match StatMap.meaning "unique_no_curse_delay" 1.0 with Mods ms -> ms | _ -> [])) setup s)
        | Error e -> failwith e
        let gem name = { Name = name; Level = 20; Quality = 0; Enabled = true; IsSupport = false; StatSet = 1; Minion = None; Count = None; Corrupted = false }
        let b = { blank with Groups = [ { Label = ""; Slot = ""; Enabled = true; Gems = [ gem "Despair" ] } ]; ExtraLines = [ "+5000 to maximum Mana" ] }
        let o = { Options.defaults with MaxTime = 3.0; Immortal = true }
        let c = Setup.loadWith db.Value treeJson b o
        let out = Sim.run (Setup.fight c o (Setup.player c o [ KeepCurse "Despair" ] None) (Encounter.boss 83 Rarity.defaults 30.0 |> List.map (fun e -> { e with Life = 1e13 }))) 1u
        // one cast (0.7 s) and 1.5 s later the curse is on; nothing is cast in between
        equal (box 1) (box out.Counts.["uses:Despair"])
        equal (box 1) (box out.Counts.["apply:Curse:Despair"]))

    test "Ghost Dance: a shroud is lost when hit and energy shield regenerates from evasion" (fun () ->
        let gem name = { Name = name; Level = 20; Quality = 0; Enabled = true; IsSupport = false; StatSet = 1; Minion = None; Count = None; Corrupted = false }
        let b = { blank with Groups = [ { Label = ""; Slot = ""; Enabled = true; Gems = [ gem "Ghost Dance" ] } ]; ExtraLines = [ "+1000 to Evasion Rating"; "+100 to Spirit" ] }
        let c = Setup.loadWith db.Value treeJson b Options.defaults
        // three shrouds at most, all there at the start; one every 10.1 s at level 20
        equal (box 3) (box c.MaxResources.["GhostShroud"])
        equal (box true) (box (c.Resources |> List.contains ("GhostShroud", 3)))
        near 10.1 (c.Periodics |> List.find (fun p -> p.Name = "Ghost Dance")).Every
        // 120% of evasion per minute = 2% per second, for 4 s after losing a shroud
        let player = Setup.player c Options.defaults [] None
        match player.Rules |> List.tryPick (fun r -> match r.Hook, r.Reaction with WhenHit, SpendStack ("GhostShroud", RegenES (rate, d)) -> Some(rate, d) | _ -> None) with
        | Some (rate, d) ->
            near (c.Vitals.Evasion * 0.02) rate
            near 4.0 d
        | None -> failwith "no Ghost Dance rule")

    test "Grim Pillars: the pillars stay as Ice Crystals and explode once enough damage is dealt beside them" (fun () ->
        let gem name = { Name = name; Level = 20; Quality = 0; Enabled = true; IsSupport = false; StatSet = 1; Minion = None; Count = None; Corrupted = false }
        let run lines =
            let b = { blank with Groups = [ { Label = ""; Slot = ""; Enabled = true; Gems = [ gem "Grim Pillars" ] } ]; ExtraLines = lines }
            let o = { Options.defaults with MaxTime = 10.0; Immortal = true }
            let c = Setup.loadWith db.Value treeJson b o
            Sim.run (Setup.fight c o (Setup.player c o [ Spam "Grim Pillars" ] None) (Encounter.boss 83 Rarity.defaults 30.0 |> List.map (fun e -> { e with Life = 1e13 }))) 1u
        let count (out: Outcome) k = Map.tryFind k out.Counts |> Option.defaultValue 0
        // a crystal withstands 9536 damage (level 20): a bare character never breaks one in its 10 s
        let weak = run []
        equal (box 0) (box (count weak "hits:Grim Pillars: Explosion"))
        if count weak "crystals:Grim Pillars: Explosion" = 0 then failwith "no crystals"
        // 8 pillars at random within 4 m of the caster, explosions of 2 m, the boss (1 m wide) 3 m
        // away: each pillar reaches it or not, by where it stands
        let strong = run [ "20000% increased Spell Damage" ]
        let shattered, hits = count strong "shattered:Grim Pillars: Explosion", count strong "hits:Grim Pillars: Explosion"
        if shattered = 0 then failwith "nothing shattered"
        let perUse = float hits / float (count strong "uses:Grim Pillars")
        if perUse < 1.0 || perUse > 6.0 then failwithf "%.1f explosions per use" perUse)

    test "Shattering Spite: spear hits pile up Bloodstone Lances, thirty are shattered at once" (fun () ->
        let gem name = { Name = name; Level = 20; Quality = 0; Enabled = true; IsSupport = false; StatSet = 1; Minion = None; Count = None; Corrupted = false }
        let run lines =
            let b = { blank with
                        Items = [ "Weapon 1", "Rarity: Normal\nHardwood Spear\n--------\n" ]
                        Groups = [ { Label = ""; Slot = ""; Enabled = true; Gems = [ gem "Shattering Spite" ] }; { Label = ""; Slot = ""; Enabled = true; Gems = [ gem "Spear Stab" ] } ]
                        ExtraLines = [ "+5000 to Accuracy Rating" ] @ lines }
            let o = { Options.defaults with MaxTime = 30.0; Immortal = true }
            let c = Setup.loadWith db.Value treeJson b o
            Sim.run (Setup.fight c o (Setup.player c o [ OnCooldown "Shattering Spite"; Spam "Spear Stab" ] None) (Encounter.boss 83 Rarity.defaults 30.0 |> List.map (fun e -> { e with Life = 1e13 }))) 1u
        let count (out: Outcome) k = Map.tryFind k out.Counts |> Option.defaultValue 0
        // without the lances there is nothing to shatter: it is never used
        equal (box 0) (box (count (run []) "uses:Shattering Spite"))
        let out = run [ "Spear Skills inflict a Bloodstone Lance on Hit, up to a maximum of 30 on each target" ]
        let spite, stabs = count out "uses:Shattering Spite", count out "hits:Spear Stab"
        if spite = 0 then failwith "never used"
        // thirty stabs for every use, and the lances are gone after it
        equal (box spite) (box (count out "consumed:BloodstoneLance"))
        equal (box spite) (box (stabs / 30))
        // "20% more Damage per Bloodstone Lance" on the explosion
        match Gems.skill db.Value ModDb.empty (Items.parse db.Value "Rarity: Normal\nHardwood Spear\n--------\n").Weapon { Gem = "Shattering Spite"; Level = 20; Quality = 0; StatSet = 1; Supports = [] } with
        | Ok (s, _) ->
            match s.Mods |> List.tryFind (fun m -> m.Conds |> List.contains (PerEnemyStack("BloodstoneLance", 1.0))) with
            | Some m -> near 20.0 m.Value
            | None -> failwith "no damage per lance"
            // so with thirty it is far above a stab (x4.53 x 7 against the stab's multiplier)
            let perSpite = out.DamageBy.["Shattering Spite (hit)"] / float spite
            let perStab = out.DamageBy.["Spear Stab (hit)"] / float stabs
            if perSpite < perStab * 4.53 * 7.0 * 0.5 then failwithf "Spite %.0f, stab %.0f" perSpite perStab
        | Error e -> failwith e)

    test "Righteous Descent: a Fragment of Divinity empowers it and saves its cooldown" (fun () ->
        let gem name = { Name = name; Level = 20; Quality = 0; Enabled = true; IsSupport = false; StatSet = 1; Minion = None; Count = None; Corrupted = false }
        let run lines =
            let b = { blank with
                        Items = [ "Weapon 1", "Rarity: Normal\nHardwood Spear\n--------\n" ]
                        Groups = [ { Label = ""; Slot = ""; Enabled = true; Gems = [ gem "Righteous Descent" ] } ]
                        ExtraLines = [ "+5000 to Accuracy Rating" ] @ lines }
            let o = { Options.defaults with MaxTime = 21.0; Immortal = true }
            let c = Setup.loadWith db.Value treeJson b o
            Sim.run (Setup.fight c o (Setup.player c o [ OnCooldown "Righteous Descent" ] None) (Encounter.boss 83 Rarity.defaults 30.0 |> List.map (fun e -> { e with Life = 1e13 }))) 1u
        let count (out: Outcome) k = Map.tryFind k out.Counts |> Option.defaultValue 0
        // without fragments: the plain leap on its 10 s cooldown (at 0, 10 and 20 s)
        let plain = run []
        equal (box 3) (box (count plain "uses:Righteous Descent"))
        equal (box 0) (box (count plain "hits:Righteous Descent: Empowered"))
        // a fragment every 4 s (one lying ready): only the empowered leap, never the plain one
        let out = run [ "Create a Fragment of Divinity in your Presence every 4 seconds" ]
        let uses = count out "uses:Righteous Descent"
        if uses < 5 || uses > 7 then failwithf "%d uses %A" uses out.Counts
        equal (box uses) (box (count out "hits:Righteous Descent: Empowered" + (if count out "hits:Righteous Descent: Empowered" < uses then 1 else 0)))
        equal (box 0) (box (count out "hits:Righteous Descent")))
