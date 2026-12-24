namespace PoEtry

/// Named game constants. Each one says where it comes from; see RULES.md for
/// how confident we are in the mechanic that uses it.
module Constants =
    let private gc key = Map.find key Tables.gameConstants
    let private mc key = Map.find key Tables.monsterConstants

    let private byLevel (table: float[]) level =
        table.[(max 1 (min level table.Length)) - 1]

    /// Surrounded: enemies within 3 m (PoB SurroundedRadiusBase), in tenths of a metre.
    let surroundedRadius = 30.0
    /// "Recently": the past 4 seconds (game keyword text).
    let recentlySeconds = 4.0
    /// Ancestral Bond: "Totems reserve 75 Spirit each".
    let ancestralBondSpirit = 75.0

    /// Hollow Palm Technique: the physical damage of an unarmed attack by its skill's level
    /// (poe2db, "Unarmed Flat Damage"), levels 1 to 40.
    let hollowPalmDamage : (float * float)[] =
        [| 11, 17; 18, 27; 27, 41; 37, 55; 47, 70; 57, 86; 67, 100; 78, 117; 88, 132; 99, 148
           109, 164; 114, 171; 118, 177; 128, 192; 138, 207; 146, 219; 155, 233; 164, 245; 172, 258; 180, 270
           187, 281; 194, 291; 200, 300; 207, 310; 213, 320; 219, 329; 226, 339; 232, 348; 239, 358; 245, 367
           251, 377; 258, 387; 264, 396; 270, 405; 276, 415; 283, 424; 289, 434; 295, 443; 302, 452; 308, 462 |]
        |> Array.map (fun (a, b) -> float a, float b)
    /// Unarmed attacks per second: "Base unarmed attack time is now 1.65 attacks per second
    /// (previously 1.4)" (patch notes of 0.4.0, on poe2db's Hollow Palm Technique page; nothing
    /// later changes it).
    let unarmedAttacksPerSecond = 1.65
    /// The base critical hit chance of bare hands: PoE1's number. A guess.
    let unarmedCritChance = 0.0
    /// How fast a character runs, game units a second (10 = 1 m): the game's
    /// Metadata/Characters/Character.ot, base_speed = 37. (Sprinting is 50% more: not walked here.)
    let playerBaseSpeed = 37.0
    /// Onslaught: 20% increased skill speed (game keyword text).
    let onslaughtSpeed = 20.0
    /// Arcane Surge: 20% more mana regeneration rate (game keyword text; wiki Arcane Surge).
    let arcaneSurgeRegen = 20.0
    /// "Regenerate X% of maximum Life over 1 second when Stunned": over this many seconds.
    let stunRegenSeconds = 1.0

    // ---- crit ----
    /// Rage is lost at this rate per second once none has been gained for the delay
    /// (GameConstants BaseRageLossPerMinute, BaseRageLossDelayMs).
    let rageLossPerSecond = Map.find "BaseRageLossPerMinute" Tables.gameConstants / 60.0
    let rageLossDelay = Map.find "BaseRageLossDelayMs" Tables.gameConstants / 1000.0
    /// Culling Strike: enemies at or below this share of life (%) are killed, checked before
    /// the hit's damage (GameConstants CullingStrike<Rarity>Threshold; keyword text).
    let cullingThreshold (rarity: string) =
        match rarity with
        | "magic" -> gc "CullingStrikeMagicThreshold"
        | "rare" -> gc "CullingStrikeRareThreshold"
        | "unique" -> gc "CullingStrikeUniqueThreshold"
        | _ -> gc "CullingStrikeNormalThreshold"
    /// Armour Break (game keyword text): armour at zero is Fully Broken for 15 seconds, and the
    /// enemy takes 25% increased physical damage from hits (GameConstants BaseBrokenArmourDurationMs).
    /// A leech instance is recovered over this many seconds (keyword text).
    let leechSeconds = 1.0
    /// Player hits: physical damage and melee damage each cause 50% more Heavy Stun buildup,
    /// multiplicative with each other (keyword text).
    let playerPhysicalStunMore = 50.0
    let playerMeleeStunMore = 50.0
    let armourBreakDuration = gc "BaseBrokenArmourDurationMs" / 1000.0
    let fullyBrokenArmourTaken = 25.0
    /// Critical Weakness (keyword text): "+1% to Total Critical Hit Chance" per stack, "up to 10
    /// times", "each stack lasts for 8 seconds" (GameConstants CriticalWeakness...).
    let criticalWeaknessChance = gc "CriticalWeaknessTotalCriticalStrikeChance" / 100.0
    let criticalWeaknessStacks = 10
    let criticalWeaknessSeconds = gc "CriticalWeaknessBaseDurationMs" / 1000.0
    /// How far the explosion of a killed enemy reaches ("Enemies you Kill Explode"): the data
    /// has no radius for it; 2 m is our guess.
    let explodeOnKillRadius = 20.0
    /// Dodge roll: distance in game units and seconds it takes (game files, skill
    /// DodgeRollPlayer: dodge_roll_base_travel_distance 46, cast time 750 ms, not modifiable).
    let dodgeRollDistance = 46.0
    let dodgeRollSeconds = 0.75
    /// Mirage Archer: "Mirages deal 30% less Damage" (game files, SupportMirageArcherPlayer:
    /// support_lingering_mirage_damage_+%_final -30), and the skill that makes the Mirage.
    let mirageArcherLess = 30.0
    let mirageArcherSpawn = "MirageArcherSpawnPlayer"
    /// How many Mirages stand at once at most (user: "i keep two mirages as long as possible";
    /// the data names no limit, the roll's cooldown allows no third).
    let mirageArcherMost = 2
    /// Elemental resistances are lowered by 10% per act of the campaign: -60% in the endgame
    /// (PoB CalcSetup resistancePenalty "Endgame (-60%)"; shown in game on the character sheet).
    let endgameResistPenalty = -60.0
    /// Character.ot base_critical_hit_damage_bonus
    let playerBaseCritBonus = 100.0
    let monsterBaseCritBonus = mc "base_critical_hit_damage_bonus"
    /// Monster.ot poise_decay_delay_ms, poise_decay_%_per_second: a monster's Heavy Stun bar
    /// drains by so much of the bar per second once it has gone so long without any buildup.
    let stunDecayDelay = mc "poise_decay_delay_ms" / 1000.0
    let stunDecayPerSecond = mc "poise_decay_%_per_second"

    /// Order of "gain as extra" and conversion: gain first, then convert everything.
    let gainBeforeConversion = true

    // ---- mitigation ----
    /// PoB data.misc.ArmourRatio: reduction = A / (A + ratio * damage)
    let armourRatio = 10.0
    let enemyMaxPhysReduction = mc "maximum_physical_damage_reduction_%"
    let enemyBaseMaxResist = mc "base_maximum_all_resistances_%"
    let resistFloor = -200.0
    let resistCeiling = 90.0

    // ---- damaging ailments: % of the hit dealt per second, base duration ----
    let bleedPercentPerSecond = gc "BleedingHitDamagePercentPerMinute" / 60.0
    let ignitePercentPerSecond = gc "IgniteHitDamagePercentPerMinute" / 60.0
    let poisonPercentPerSecond = gc "PoisonHitDamagePercentPerMinute" / 60.0
    let bleedDuration = gc "BaseBleedingDuration"
    let igniteDuration = gc "BaseIgniteDuration"
    let poisonDuration = gc "BasePoisonDuration"
    let bleedMovingMultiplier = gc "BloodstainedMultiplierWhenMovingOrBleedingAggravated"

    // ---- threshold ailments ----
    let igniteChanceMultiplier = gc "IgniteChanceMultiplier"
    let flammabilityDuration = gc "BaseFlammabilityDuration"
    let shockChanceMultiplier = gc "ShockChanceMultiplier"
    let baseShockMagnitude = gc "BaseShockMagnitude"
    let shockDuration = gc "BaseShockDuration"
    let chillDuration = gc "BaseChillDuration"
    let chillEffectMultiplier = gc "ChillEffectMultiplier"
    let chillMaxEffect = gc "ChillMaxEffect"

    // ---- buildup (poise) ailments ----
    let buildupScale a =
        match a with
        | Freeze -> gc "FreezeDamageScale"
        | Electrocute -> gc "ElectrocuteDamageScale"
        | HeavyStun -> gc "HeavyStunDamageScale"
        | Pin -> gc "PinDamageScale"
        | _ -> 0.0

    /// Seconds the target stays frozen / electrocuted / stunned / pinned.
    let buildupDuration a =
        match a with
        | Freeze -> gc "FreezeDuration"
        | Electrocute -> gc "ElectrocuteDuration" / 1000.0
        // Monster.ot base_heavy_stun_duration_ms
        | HeavyStun -> Map.find "base_heavy_stun_duration_ms" Tables.monsterConstants / 1000.0
        | Pin -> gc "PinDuration"
        | _ -> 0.0

    // ---- monster tables ----
    let monsterLife level = byLevel Tables.monsterLife level
    let monsterArmour level = byLevel Tables.monsterArmour level
    let monsterEvasion level = byLevel Tables.monsterEvasion level
    let ailmentThreshold level = byLevel Tables.monsterAilmentThreshold level
    let poiseThreshold level = byLevel Tables.monsterPoiseThreshold level
    let monsterAccuracy level = byLevel Tables.monsterAccuracy level
    /// DefaultMonsterStats damage column.
    let monsterDamage level = byLevel Tables.monsterDamage level
    /// DefaultMonsterStats MinionLife / MinionDamage: what a player's minion of that level has.
    let allyLife level = byLevel Tables.allyLife level
    let allyDamage level = byLevel Tables.allyDamage level
    /// MinionGemLevelScaling.dat: the level of a minion from a gem of that level.
    let minionLevel gemLevel = int (byLevel Tables.minionLevel gemLevel)
    /// Spectres and companions are real monsters: their damage comes from the monster column,
    /// brought up to a minion's and then 25% more ("server side mod added in 0.3", PoB
    /// SpectreBeastDamageFixup; not in the data).
    let spectreDamageFixup = 1.25
    /// A melee minion without room at the enemy looks again after this long. A guess.
    let crowdedWait = 0.25
    /// Seconds until killed minions are revived when the gem does not say: Character.ot
    /// global_resummon_time_ms = 7500 (PoB Misc.lua characterConstants; the 7.5 s of the
    /// 0.2.0e patch notes). Before 1.0 the minion gems carried their own minion_base_resummon_time_ms
    /// (12000 on every one that had it), which took its place; 1.0 has no such stat on any gem.
    let minionReviveSeconds = 7.5

    // ---- charges and rage ----
    /// GameConstants BaseMaximumRage; Character.ot max_*_charges.
    let baseMaxRage = gc "BaseMaximumRage"
    let baseMaxCharges = 3.0
    /// Character.ot attack_damage_final_permyriad_per_rage = 100: 1% more attack damage per Rage.
    let moreAttackDamagePerRage = 1.0

    // ---- player recovery ----
    /// GameConstants EffectiveMaxDamageForLeech: a hit leeches as if it dealt at most this much.
    let effectiveMaxDamageForLeech = Map.find "EffectiveMaxDamageForLeech" Tables.gameConstants
    /// Seconds without being hit before energy shield recharges (PoB EnergyShieldRechargeDelay).
    let energyShieldRechargeDelay = 4.0
    /// Energy shield recharged per second, percent of the maximum (as the player's, Defence).
    let energyShieldRechargePercent = 12.5

    // ---- ailments and stuns on the player (GameConstants "...Player") ----
    let playerChillDuration = gc "BaseChillDurationPlayer"
    let playerShockDuration = gc "BaseShockDurationPlayer"
    let playerFreezeScale = gc "FreezeDamageScalePlayer"
    let playerFreezeDuration = gc "FreezeDurationPlayer"
    /// A hit can light-stun only if its chance is at least this (LightStunMinimumChancePlayer).
    let playerLightStunMinimum = gc "LightStunMinimumChancePlayer"
    /// Monster hits: more stun from melee and from physical damage (monster object stats).
    let monsterMeleeStunMore = mc "melee_hit_damage_stun_multiplier_+%_final_from_ot"
    let monsterPhysicalStunMore = mc "physical_hit_damage_stun_multiplier_+%_final_from_ot"
    /// After a monster has been frozen, electrocuted, heavily stunned or pinned, its threshold
    /// for that is higher for a while (GameConstants <X>ThresholdModifier, <X>ModifierDuration).
    let afterBuildup a =
        match a with
        | Freeze -> gc "FreezeThresholdModifier", gc "FreezeModifierDuration"
        | Electrocute -> gc "ElectrocuteThresholdModifier", gc "ElectrocuteModifierDuration"
        | HeavyStun -> gc "HeavyStunThresholdModifier", gc "HeavyStunModifierDuration"
        | Pin -> gc "PinThresholdModifier", gc "PinModifierDuration"
        | _ -> 0.0, 0.0
    /// Trinity: an element's Affinity not gained for this long drains at this rate (the gem's
    /// trinity_resonance_decay_delay_ms and trinity_resonance_loss_per_second; keyword text Affinity).
    let trinityDecayDelay = 8.0
    let trinityDecayPerSecond = 10.0
    /// A light stun stops a monster for this long (Monster.ot stun_base_duration_override_ms).
    let monsterLightStunDuration = mc "stun_base_duration_override_ms" / 1000.0
    /// "Chances lower than 15% are treated as 0%" (GameConstants LightStunMinimumChance).
    let lightStunMinimum = gc "LightStunMinimumChance"
    /// "Consuming a Debuff on an enemy causes the enemy to be immune to that Debuff for 1
    /// seconds" (keyword text, Effect Consumption).
    let consumedImmunity = 1.0
    /// "Monsters cannot be slowed below 25% of their base speed" (keyword text, Slow).
    let slowFloor = 0.25
    /// "Players have 50% more Light Stun Threshold per time they were Light Stunned in the past
    /// 4 seconds" (wiki, Stun).
    let lightStunThresholdMore = 50.0
    /// A chill is at least this strong; a weaker one is discarded ("Chills smaller than 30% will
    /// be ignored", keyword text; PoB ailmentData.Chill.min).
    let chillMinEffect = 30.0
    /// "Low" Life, Mana, Energy Shield: at most this share of the maximum (GameConstants
    /// DefaultLowStatusThresholdPercent).
    let lowStatusShare = gc "DefaultLowStatusThresholdPercent" / 100.0
    /// Seconds a light stun interrupts the player ("Light Stun lasts 0.53 seconds", wiki Stun;
    /// no constant in the data).
    let playerLightStunDuration = 0.53

    /// "Being Blinded causes 20% less Accuracy Rating and Evasion Rating" (wiki, Blind; the
    /// buff in BuffDefinitions carries no base value).
    let blindAccuracyLess = 20.0

    /// Maim: maim_movement_speed_+%_final -30 (BuffTemplates LabyrinthTrapMaim; base value not in data).
    let maimSlow = 30.0
    /// Maim also gives 15% reduced Evasion Rating (wiki, Maim).
    let maimEvasionReduced = 15.0
    /// "Hinder is a Debuff that Slows movement speed by 30% unless otherwise specified" (wiki,
    /// Hinder; no value in the data).
    let hinderSlow = 30.0

    /// "if Energy Shield Recharge has started in the past 2 seconds" (stat description).
    let esRechargeStartedRecently = 2.0

    /// Meta gem trigger cost: fixed added cast time (`total_cast_time_+_ms`, Comet +1 s)
    /// counts this many times. Comet = 1 s + 2 x 1 s = 300 energy (forum bug reports
    /// 3623092 / 3860952, user recollection); the tooltip formula would give 200.
    let addedCastTimeEnergyWeight = 2.0

    /// Server tick, PoB data.misc.ServerTickTime.
    let serverTick = 0.033

    /// Inevitable Critical Hits: "50% less Critical Damage Bonus for each time Critical Hit chance was re-rolled" (keyword text).
    let inevitableCritLessPerReroll = 0.5

    /// Revealing Weaknesses: "occupy a total of 45% of their maximum Life" (keyword text).
    let revealedWeaknessLifeShare = 0.45

    /// Slow projectiles that hit from a distance as they pass (game table Projectiles,
    /// ProjectileSpeed): Ball Lightning 400. In tenths of a unit per second: Spark's 1000 is the
    /// "10 metres per second" poe2db shows for it.
    let passingProjectileSpeed = Map.ofList [ "Ball Lightning", 40.0 ]

    /// "Skills take 5% longer to perform for each time they Repeat" (keyword text, Repeating Skills).
    let longerPerRepeat = 0.05

    /// A triggered skill whose cause died of the triggering hit lands where the cause was: it
    /// still finds whoever is this near to there (units; a guess at what a spell landing on the
    /// corpse would reach), and nobody otherwise.
    let triggerStray = 20.0
    /// Falling Thunder's slam: degrees its cone is wide in all (a guess; the data has only its length).
    let fallingThunderCone = 45.0

    /// How far from the player a triggered skill finds its target on a map (units; a guess:
    /// the game does not say, and what causes a trigger can be a screen away).
    let triggerReach = 80.0

    /// Flicker Strike: "Teleports and Strikes N additional times per Power Charge, with 185% more
    /// Attack Speed" (the gem's `flicker_strike_repeat_attack_speed_+%_final`; the 285% of older
    /// texts was a description bug, patch notes of 1.0.0).
    let flickerMoreSpeed = 185.0

    /// "The chance to not remove Charges on use for Flicker Strike now has a maximum chance of 75%"
    /// (0.5.0b Hotfix 12; neither in the tooltip nor in the data).
    let flickerKeepCap = 75.0

    /// Seconds between the pulses of a Frost Bomb (its exposure grows with each): not in the
    /// data; 0.25 s lets one bomb reach its cap just as it detonates. A guess.
    let orbPulseInterval = 0.25

    /// Speed (units per second) of projectiles whose reach is their speed times their lifetime
    /// (game table Projectiles, ProjectileSpeed in tenths of a unit per second, see
    /// `passingProjectileSpeed`): Spark 1000.
    let erraticProjectileSpeed = Map.ofList [ "Spark", 100.0 ]

    /// Projectiles that live for a fixed time: speed (units per second, game table Projectiles:
    /// IceShotShard 2100 tenths) and lifetime in seconds ("Shards last 200ms", wiki Ice Shot).
    let timedProjectiles = Map.ofList [ "Ice Shot", (210.0, 0.2) ]

    /// Degrees per unit of `total_projectile_spread_angle_override`: Ice Shot's shards have 300
    /// and spray "within a roughly 135 degree cone" (wiki); the patch that raised the cone
    /// "by approximately 50%" started from "a 90 Degree Cone", so 200 was 90 degrees.
    let spreadOverrideDegrees = 0.45

    /// Width (units) of one Ice Crystal of a wall: a wall has one per so much of its length
    /// (Frost Wall, 5.6 m: seven). Not in the data. A guess.
    let iceCrystalWidth = 8.0

    /// "80% less damage if destroyed within 0.5 seconds by something other than you" (Frost
    /// Wall, wiki Ice Crystal): a crystal that comes up inside a large monster is broken by it.
    let freshCrystalDamage = 0.2

    /// How far (units) a twister strays to either side of its line ("moves forward
    /// erratically"): not in the data. A guess: twice its own radius.
    let twisterWander = 10.0

    /// Spearfield: "Spears emerge within a 6.9 metre length cone" in front of the player. The
    /// length is the skill's radius; the angle is in neither the data nor the wiki. A guess.
    let spearfieldCone = 90.0

    /// Degrees between neighbouring erratic projectiles (Spark's spray widens with every
    /// spark; the angle is not in the data). A guess.
    let erraticFanStep = 15.0

    /// Fork: the two projectiles of a fork fly "away from each other at a 120º angle" (the
    /// community wiki for the first game, quoted by poedb's Fork Support page): 60 degrees off
    /// the line each. Not in the data of this game. A guess.
    let forkAngle = 60.0

    /// Life loss from hits that is prevented and then lost "over 4 seconds" (stat descriptions).
    let deferredLossSeconds = 4.0

    /// "Enemies covered in Oil ... have 200% more Magnitude of Flammability inflicted on them" (keyword text, poe2db).
    let oilFlammabilityMore = 200.0

    /// "Shocked Ground ... lasts 6 seconds by default" (keyword text, poe2db).
    let shockedGroundSeconds = 6.0

    /// Combo: what was built "in the last 8 seconds" (keyword text, poe2db).
    let comboWindow = gc "BaseComboStacksDecayDelayMs" / 1000.0

    /// The player's Presence: "By default this has a 4 metre radius" (keyword text, poe2db).
    let presenceRadius = 40.0

    /// "Intimidate is a Debuff that inflicts 10% increased damage taken and 10% reduced damage
    /// dealt" (poe2db Keywords).
    let intimidateTaken = 10.0
    let intimidateDealt = 10.0
    /// "Debilitate inflicts 20% reduced movement speed and 10% reduced damage dealt" (poe2db Keywords).
    let debilitateSlow = 20.0
    let debilitateDealt = 10.0
    /// "Each Fear Incarnate grants 10% increased Culling Strike Threshold and lasts 10 seconds",
    /// "You can have up to a maximum of 20 Fear Incarnate" (poe2db Keywords).
    let fearIncarnateThreshold = 10.0
    let fearIncarnateSeconds = 10.0
    let fearIncarnateStacks = 20
    /// "Maximum of 10 Jade stacks" (poe2db Keywords).
    let jadeStacks = 10

    /// "The base radius of Splash damage is 1.5 metres" (poe2db, Splash Damage), game units.
    let splashRadius = 15.0

    /// Exposure where nothing names its size: "By default it lowers Resistances by -30%"
    /// (keyword text, poe2db).
    let exposureMagnitude = 30.0

    /// Knockback: a skill's "base_knockback_distance" is read as hundredths of a metre (Rapid
    /// Shot 30, Explosive Shot 400, Shield Charge 900): so many of them to a game unit. A
    /// guess: the numbers fit nothing else. And how far a hit pushes where the skill names no
    /// distance (Ice Nova, a passive's "Knocks Back Enemies"): a metre. A guess.
    let knockbackUnitsPerDistance = 10.0
    let knockbackDefault = 10.0

    /// Frostbolt's bolt: 30 units a second (game table Projectiles, FrostBolt 300 tenths, read
    /// as Spark's and Ice Shot's), for the skill's duration (its `base_skill_effect_duration`,
    /// 4 s; this where a skill has none).
    let frostboltSpeed = 30.0
    let frostboltLife = 4.0
