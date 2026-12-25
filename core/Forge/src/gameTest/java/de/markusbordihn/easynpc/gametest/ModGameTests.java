/*
 * Copyright 2026 Markus Bordihn
 *
 * Permission is hereby granted, free of charge, to any person obtaining a copy of this software and
 * associated documentation files (the "Software"), to deal in the Software without restriction,
 * including without limitation the rights to use, copy, modify, merge, publish, distribute,
 * sublicense, and/or sell copies of the Software, and to permit persons to whom the Software is
 * furnished to do so, subject to the following conditions:
 *
 * The above copyright notice and this permission notice shall be included in all copies or
 * substantial portions of the Software.
 *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR IMPLIED, INCLUDING BUT
 * NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND
 * NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM,
 * DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
 * OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.
 */

package de.markusbordihn.easynpc.gametest;

import de.markusbordihn.easynpc.Constants;
import java.util.function.Consumer;
import net.minecraft.core.registries.Registries;
import net.minecraft.gametest.framework.GameTestHelper;
import net.minecraftforge.fml.common.Mod;
import net.minecraftforge.fml.javafmlmod.FMLJavaModLoadingContext;
import net.minecraftforge.registries.DeferredRegister;

/**
 * Registers the game test functions of this mod.
 *
 * <p>Forge ships the {@code @GameTest} annotation but never scans for it, so every test method is
 * registered here and paired with a {@code data/<mod id>/test_instance} entry.
 */
@Mod(ModGameTests.GAME_TEST_MOD_ID)
public final class ModGameTests {

  static final String GAME_TEST_MOD_ID = Constants.MOD_ID + "_gametest";

  private static final DeferredRegister<Consumer<GameTestHelper>> TEST_FUNCTIONS =
      DeferredRegister.create(Registries.TEST_FUNCTION, Constants.MOD_ID);

  static {
    TEST_FUNCTIONS.register(
        "idle_objectives_pause_in_combat",
        () -> OutOfCombatGoalTest::testIdleObjectivesPauseInCombat);
    TEST_FUNCTIONS.register(
        "out_of_combat_goal_waits_for_combat_cooldown",
        () -> OutOfCombatGoalTest::testOutOfCombatGoalWaitsForCombatCooldown);
    TEST_FUNCTIONS.register(
        "look_at_target_goal_faces_target",
        () -> OutOfCombatGoalTest::testLookAtTargetGoalFacesTarget);
    TEST_FUNCTIONS.register(
        "move_back_to_home_goal_waits_for_idle_time",
        () -> OutOfCombatGoalTest::testMoveBackToHomeGoalWaitsForIdleTime);
    TEST_FUNCTIONS.register(
        "follow_goal_waits_between_stop_and_resume_distance",
        () -> OutOfCombatGoalTest::testFollowGoalWaitsBetweenStopAndResumeDistance);
    TEST_FUNCTIONS.register(
        "follow_goal_waits_while_target_is_unreachable",
        () -> OutOfCombatGoalTest::testFollowGoalWaitsWhileTargetIsUnreachable);
    TEST_FUNCTIONS.register(
        "follower_climbs_step_after_jump_is_enabled_again",
        () -> OutOfCombatGoalTest::testFollowerClimbsStepAfterJumpIsEnabledAgain);
    TEST_FUNCTIONS.register(
        "move_back_to_home_ignores_height_only_with_hover_height",
        () -> OutOfCombatGoalTest::testMoveBackToHomeIgnoresHeightOnlyWithHoverHeight);
    TEST_FUNCTIONS.register(
        "walking_move_control_turns_in_small_steps",
        () -> OutOfCombatGoalTest::testWalkingMoveControlTurnsInSmallSteps);
    TEST_FUNCTIONS.register(
        "follow_goal_ends_when_another_target_is_closer",
        () -> OutOfCombatGoalTest::testFollowGoalEndsWhenAnotherTargetIsCloser);
    TEST_FUNCTIONS.register(
        "jumping_npc_keeps_jumping_towards_its_target",
        () -> OutOfCombatGoalTest::testJumpingNPCKeepsJumpingTowardsItsTarget);
    TEST_FUNCTIONS.register(
        "jump_move_control_follows_wanted_position",
        () -> OutOfCombatGoalTest::testJumpMoveControlFollowsWantedPosition);
    TEST_FUNCTIONS.register(
        "item_quantity_conditions", () -> ConditionEvaluationTest::testItemQuantityConditions);
    TEST_FUNCTIONS.register(
        "health_target_conditions", () -> ConditionEvaluationTest::testHealthTargetConditions);
    TEST_FUNCTIONS.register(
        "button_execution_limit_enforced",
        () -> ConditionEvaluationTest::testButtonExecutionLimitEnforced);
    TEST_FUNCTIONS.register(
        "short_execution_limit_intervals_enforced",
        () -> ConditionEvaluationTest::testShortExecutionLimitIntervalsEnforced);
    TEST_FUNCTIONS.register(
        "conditional_dialog_open_respects_conditions",
        () -> ConditionEvaluationTest::testConditionalDialogOpenRespectsConditions);
    TEST_FUNCTIONS.register(
        "default_dialog_execution_limit_enforced",
        () -> ConditionEvaluationTest::testDefaultDialogExecutionLimitEnforced);

    TEST_FUNCTIONS.register("open_dialog", () -> DialogScreenTest::testOpenDialog);
    TEST_FUNCTIONS.register("open_basic_dialog", () -> DialogScreenTest::testOpenBasicDialog);
    TEST_FUNCTIONS.register("open_yes_no_dialog", () -> DialogScreenTest::testOpenYesNoDialog);

    TEST_FUNCTIONS.register(
        "no_gravity_is_applied_on_preset_import",
        () -> EnvironmentalAttributeTest::testNoGravityIsAppliedOnPresetImport);
    TEST_FUNCTIONS.register(
        "no_gravity_is_cleared_on_preset_import",
        () -> EnvironmentalAttributeTest::testNoGravityIsClearedOnPresetImport);
    TEST_FUNCTIONS.register(
        "floating_npc_stays_calm_at_the_surface",
        () -> EnvironmentalAttributeTest::testFloatingNPCStaysCalmAtTheSurface);
    TEST_FUNCTIONS.register(
        "npc_without_float_stays_calm_at_the_surface",
        () -> EnvironmentalAttributeTest::testNPCWithoutFloatStaysCalmAtTheSurface);
    TEST_FUNCTIONS.register(
        "floating_aquatic_npc_stays_calm_at_the_surface",
        () -> EnvironmentalAttributeTest::testFloatingAquaticNPCStaysCalmAtTheSurface);
    TEST_FUNCTIONS.register(
        "floating_npc_reaches_the_shore",
        () -> EnvironmentalAttributeTest::testFloatingNPCReachesTheShore);
    TEST_FUNCTIONS.register(
        "npc_without_float_reaches_the_shore",
        () -> EnvironmentalAttributeTest::testNPCWithoutFloatReachesTheShore);
    TEST_FUNCTIONS.register(
        "floating_aquatic_npc_follows_through_water",
        () -> EnvironmentalAttributeTest::testFloatingAquaticNPCFollowsThroughWater);
    TEST_FUNCTIONS.register(
        "floating_aquatic_npc_stays_off_lily_pads",
        () -> EnvironmentalAttributeTest::testFloatingAquaticNPCStaysOffLilyPads);
    TEST_FUNCTIONS.register(
        "aquatic_npc_above_float_level_sinks_and_finds_path",
        () -> EnvironmentalAttributeTest::testAquaticNPCAboveFloatLevelSinksAndFindsPath);

    TEST_FUNCTIONS.register(
        "normal_player_teleport_with_gamemaster_allow_list",
        () -> ExecuteAsUserCommandTest::testNormalPlayerTeleportWithGamemasterAllowList);

    TEST_FUNCTIONS.register(
        "faction_defense_targets_outside_attacker",
        () -> FactionDefenseTest::testFactionDefenseTargetsOutsideAttacker);
    TEST_FUNCTIONS.register(
        "faction_defense_ignores_internal_dispute",
        () -> FactionDefenseTest::testFactionDefenseIgnoresInternalDispute);
    TEST_FUNCTIONS.register(
        "faction_defense_defends_faction_player",
        () -> FactionDefenseTest::testFactionDefenseDefendsFactionPlayer);
    TEST_FUNCTIONS.register(
        "faction_defense_requires_faction",
        () -> FactionDefenseTest::testFactionDefenseRequiresFaction);
    TEST_FUNCTIONS.register(
        "defend_self_does_not_alert_others",
        () -> FactionDefenseTest::testDefendSelfDoesNotAlertOthers);

    TEST_FUNCTIONS.register(
        "monster_targets_attackable_npc",
        () -> MonsterTargetingTest::testMonsterTargetsAttackableNPC);
    TEST_FUNCTIONS.register(
        "monster_ignores_not_attackable_npc",
        () -> MonsterTargetingTest::testMonsterIgnoresNotAttackableNPC);
    TEST_FUNCTIONS.register(
        "monster_keeps_targeting_invulnerable_npc",
        () -> MonsterTargetingTest::testMonsterKeepsTargetingInvulnerableNPC);

    TEST_FUNCTIONS.register(
        "creeper_npc_does_not_explode", () -> ServerMixinTest::testCreeperNPCDoesNotExplode);
    TEST_FUNCTIONS.register(
        "piglin_npc_skips_vanilla_activity_update",
        () -> ServerMixinTest::testPiglinNPCSkipsVanillaActivityUpdate);
    TEST_FUNCTIONS.register(
        "piglin_brute_npc_skips_vanilla_activity_update",
        () -> ServerMixinTest::testPiglinBruteNPCSkipsVanillaActivityUpdate);
    TEST_FUNCTIONS.register(
        "fox_npc_gets_no_vanilla_target_goals",
        () -> ServerMixinTest::testFoxNPCGetsNoVanillaTargetGoals);
    TEST_FUNCTIONS.register(
        "witch_npc_drinks_no_potions", () -> ServerMixinTest::testWitchNPCDrinksNoPotions);
    TEST_FUNCTIONS.register(
        "villager_npc_keeps_its_trading_player",
        () -> ServerMixinTest::testVillagerNPCKeepsItsTradingPlayer);
    TEST_FUNCTIONS.register(
        "slime_npc_keeps_its_size_on_finalize_spawn",
        () -> ServerMixinTest::testSlimeNPCKeepsItsSizeOnFinalizeSpawn);
    TEST_FUNCTIONS.register(
        "walk_animation_copy_takes_every_value",
        () -> ServerMixinTest::testWalkAnimationCopyTakesEveryValue);
    TEST_FUNCTIONS.register(
        "swing_state_copy_takes_every_value",
        () -> ServerMixinTest::testSwingStateCopyTakesEveryValue);
    TEST_FUNCTIONS.register(
        "spawner_data_matches_every_spawner_type",
        () -> ServerMixinTest::testSpawnerDataMatchesEverySpawnerType);
    TEST_FUNCTIONS.register(
        "zombie_npc_is_not_replaced_by_vanilla_conversion",
        () -> ServerMixinTest::testZombieNPCIsNotReplacedByVanillaConversion);
    TEST_FUNCTIONS.register(
        "skeleton_npc_is_not_replaced_by_vanilla_conversion",
        () -> ServerMixinTest::testSkeletonNPCIsNotReplacedByVanillaConversion);
    TEST_FUNCTIONS.register(
        "zombie_npc_gets_no_random_spawn_extras",
        () -> ServerMixinTest::testZombieNPCGetsNoRandomSpawnExtras);
    TEST_FUNCTIONS.register(
        "husk_npc_gets_no_random_spawn_extras",
        () -> ServerMixinTest::testHuskNPCGetsNoRandomSpawnExtras);
    TEST_FUNCTIONS.register(
        "drowned_npc_gets_no_random_spawn_extras",
        () -> ServerMixinTest::testDrownedNPCGetsNoRandomSpawnExtras);
    TEST_FUNCTIONS.register(
        "zombie_villager_npc_gets_no_random_spawn_extras",
        () -> ServerMixinTest::testZombieVillagerNPCGetsNoRandomSpawnExtras);
    TEST_FUNCTIONS.register(
        "zombified_piglin_npc_keeps_its_weapon_on_finalize_spawn",
        () -> ServerMixinTest::testZombifiedPiglinNPCKeepsItsWeaponOnFinalizeSpawn);
    TEST_FUNCTIONS.register(
        "skeleton_npc_gets_the_vanilla_bow_only_without_equipment",
        () -> ServerMixinTest::testSkeletonNPCGetsTheVanillaBowOnlyWithoutEquipment);
    TEST_FUNCTIONS.register(
        "skeleton_npc_gets_no_vanilla_weapon_goal",
        () -> ServerMixinTest::testSkeletonNPCGetsNoVanillaWeaponGoal);
    TEST_FUNCTIONS.register(
        "stray_npc_gets_no_vanilla_weapon_goal",
        () -> ServerMixinTest::testStrayNPCGetsNoVanillaWeaponGoal);
    TEST_FUNCTIONS.register(
        "wither_skeleton_npc_gets_no_vanilla_weapon_goal",
        () -> ServerMixinTest::testWitherSkeletonNPCGetsNoVanillaWeaponGoal);
    TEST_FUNCTIONS.register(
        "bogged_npc_gets_no_vanilla_weapon_goal",
        () -> ServerMixinTest::testBoggedNPCGetsNoVanillaWeaponGoal);
    TEST_FUNCTIONS.register(
        "villager_npc_picks_up_loot_only_into_its_inventory",
        () -> ServerMixinTest::testVillagerNPCPicksUpLootOnlyIntoItsInventory);

    TEST_FUNCTIONS.register(
        "villager_npc_survives_lightning",
        () -> VanillaMobQuirkTest::testVillagerNPCSurvivesLightning);
    TEST_FUNCTIONS.register(
        "pig_npc_survives_lightning", () -> VanillaMobQuirkTest::testPigNPCSurvivesLightning);
    TEST_FUNCTIONS.register(
        "slime_npc_does_not_split_on_death",
        () -> VanillaMobQuirkTest::testSlimeNPCDoesNotSplitOnDeath);
    TEST_FUNCTIONS.register(
        "slime_npc_deals_no_touch_damage",
        () -> VanillaMobQuirkTest::testSlimeNPCDealsNoTouchDamage);
    TEST_FUNCTIONS.register(
        "chicken_npc_lays_no_eggs", () -> VanillaMobQuirkTest::testChickenNPCLaysNoEggs);
    TEST_FUNCTIONS.register(
        "fox_npc_keeps_food_in_its_mouth",
        () -> VanillaMobQuirkTest::testFoxNPCKeepsFoodInItsMouth);
    TEST_FUNCTIONS.register(
        "fox_npc_gets_no_random_item_on_spawn",
        () -> VanillaMobQuirkTest::testFoxNPCGetsNoRandomItemOnSpawn);
    TEST_FUNCTIONS.register(
        "cat_npc_keeps_its_vanilla_pose", () -> VanillaMobQuirkTest::testCatNPCKeepsItsVanillaPose);

    TEST_FUNCTIONS.register(
        "piglin_npc_spawns_without_random_baby_or_equipment",
        () -> SpawnRandomnessTest::testPiglinNPCSpawnsWithoutRandomBabyOrEquipment);
    TEST_FUNCTIONS.register(
        "piglin_npc_keeps_configured_age_and_equipment_on_spawn",
        () -> SpawnRandomnessTest::testPiglinNPCKeepsConfiguredAgeAndEquipmentOnSpawn);
    TEST_FUNCTIONS.register(
        "spider_npc_spawns_without_jockey_or_effect",
        () -> SpawnRandomnessTest::testSpiderNPCSpawnsWithoutJockeyOrEffect);
    TEST_FUNCTIONS.register(
        "pillager_npc_never_becomes_patrol_leader",
        () -> SpawnRandomnessTest::testPillagerNPCNeverBecomesPatrolLeader);
    TEST_FUNCTIONS.register(
        "vindicator_npc_never_becomes_patrol_leader",
        () -> SpawnRandomnessTest::testVindicatorNPCNeverBecomesPatrolLeader);
    TEST_FUNCTIONS.register(
        "evoker_npc_never_becomes_patrol_leader",
        () -> SpawnRandomnessTest::testEvokerNPCNeverBecomesPatrolLeader);
    TEST_FUNCTIONS.register(
        "illusioner_npc_never_becomes_patrol_leader",
        () -> SpawnRandomnessTest::testIllusionerNPCNeverBecomesPatrolLeader);
    TEST_FUNCTIONS.register(
        "creeper_npc_stays_uncharged_by_lightning",
        () -> SpawnRandomnessTest::testCreeperNPCStaysUnchargedByLightning);
    TEST_FUNCTIONS.register(
        "ghast_npc_survives_reflected_fireball",
        () -> SpawnRandomnessTest::testGhastNPCSurvivesReflectedFireball);

    TEST_FUNCTIONS.register(
        "faction_scoreboard_membership",
        () -> FactionObjectiveTest::testFactionScoreboardMembership);
    TEST_FUNCTIONS.register(
        "directed_hostile_faction_targeting",
        () -> FactionObjectiveTest::testDirectedHostileFactionTargeting);
    TEST_FUNCTIONS.register(
        "hostile_faction_combat_bypass",
        () -> FactionObjectiveTest::testHostileFactionCombatBypass);
    TEST_FUNCTIONS.register(
        "player_faction_combat_bypass", () -> FactionObjectiveTest::testPlayerFactionCombatBypass);
    TEST_FUNCTIONS.register(
        "faction_survives_preset_round_trip",
        () -> FactionObjectiveTest::testFactionSurvivesPresetRoundTrip);

    TEST_FUNCTIONS.register(
        "evoker_crossed_arms_variant_drives_arm_pose",
        () -> IllagerCrossedArmsTest::testEvokerCrossedArmsVariantDrivesArmPose);
    TEST_FUNCTIONS.register(
        "illusioner_crossed_arms_variant_drives_arm_pose",
        () -> IllagerCrossedArmsTest::testIllusionerCrossedArmsVariantDrivesArmPose);
    TEST_FUNCTIONS.register(
        "vindicator_crossed_arms_variant_drives_arm_pose",
        () -> IllagerCrossedArmsTest::testVindicatorCrossedArmsVariantDrivesArmPose);

    TEST_FUNCTIONS.register(
        "zombie_does_not_burn_in_daylight", () -> SunBurnTest::testZombieDoesNotBurnInDaylight);
    TEST_FUNCTIONS.register(
        "drowned_does_not_burn_in_daylight", () -> SunBurnTest::testDrownedDoesNotBurnInDaylight);
    TEST_FUNCTIONS.register(
        "zombie_villager_does_not_burn_in_daylight",
        () -> SunBurnTest::testZombieVillagerDoesNotBurnInDaylight);
    TEST_FUNCTIONS.register(
        "zombified_piglin_does_not_burn_in_daylight",
        () -> SunBurnTest::testZombifiedPiglinDoesNotBurnInDaylight);
    TEST_FUNCTIONS.register(
        "skeleton_does_not_burn_in_daylight", () -> SunBurnTest::testSkeletonDoesNotBurnInDaylight);
    TEST_FUNCTIONS.register(
        "stray_does_not_burn_in_daylight", () -> SunBurnTest::testStrayDoesNotBurnInDaylight);
    TEST_FUNCTIONS.register(
        "bogged_does_not_burn_in_daylight", () -> SunBurnTest::testBoggedDoesNotBurnInDaylight);

    TEST_FUNCTIONS.register("all_spawn_egg_items", () -> ModSpawnEggItemTest::useAllSpawnEggItems);

    TEST_FUNCTIONS.register(
        "server_registry_isolation", () -> NPCDataIsolationTest::testServerRegistryIsolation);
    TEST_FUNCTIONS.register("pose_isolation", () -> NPCDataIsolationTest::testPoseIsolation);
    TEST_FUNCTIONS.register(
        "pose_name_isolation", () -> NPCDataIsolationTest::testPoseNameIsolation);
    TEST_FUNCTIONS.register(
        "rotation_isolation", () -> NPCDataIsolationTest::testRotationIsolation);
    TEST_FUNCTIONS.register(
        "animation_isolation", () -> NPCDataIsolationTest::testAnimationIsolation);
    TEST_FUNCTIONS.register("scale_isolation", () -> NPCDataIsolationTest::testScaleIsolation);
    TEST_FUNCTIONS.register(
        "root_data_isolation", () -> NPCDataIsolationTest::testRootDataIsolation);
    TEST_FUNCTIONS.register("name_update", () -> NPCDataIsolationTest::testNameUpdate);
    TEST_FUNCTIONS.register("skin_update", () -> NPCDataIsolationTest::testSkinUpdate);
    TEST_FUNCTIONS.register(
        "scale_updates_dimensions", () -> NPCDataIsolationTest::testScaleUpdatesDimensions);
    TEST_FUNCTIONS.register(
        "scale_updates_render_entity_dimensions",
        () -> NPCDataIsolationTest::testScaleUpdatesRenderEntityDimensions);
    TEST_FUNCTIONS.register(
        "position_isolation", () -> NPCDataIsolationTest::testPositionIsolation);
    TEST_FUNCTIONS.register(
        "visibility_isolation", () -> NPCDataIsolationTest::testVisibilityIsolation);

    TEST_FUNCTIONS.register(
        "n_p_c_entity_data_initialized",
        () -> NPCEntityLifecycleTest::testNPCEntityDataInitialized);
    TEST_FUNCTIONS.register(
        "n_p_c_is_indexed_on_spawn", () -> NPCEntityLifecycleTest::testNPCIsIndexedOnSpawn);
    TEST_FUNCTIONS.register(
        "repeated_owner_update_is_idempotent",
        () -> NPCEntityLifecycleTest::testRepeatedOwnerUpdateIsIdempotent);
    TEST_FUNCTIONS.register(
        "follow_owner_without_target_is_registered",
        () -> NPCEntityLifecycleTest::testFollowOwnerWithoutTargetIsRegistered);
    TEST_FUNCTIONS.register(
        "custom_identifier_is_queryable",
        () -> NPCEntityLifecycleTest::testCustomIdentifierIsQueryable);
    TEST_FUNCTIONS.register(
        "respawn_keeps_owner", () -> NPCEntityLifecycleTest::testRespawnKeepsOwner);
    TEST_FUNCTIONS.register(
        "malformed_u_u_i_d_tags_keep_n_p_c_loadable",
        () -> NPCEntityLifecycleTest::testMalformedUUIDTagsKeepNPCLoadable);
    TEST_FUNCTIONS.register(
        "removal_reason_is_reset_on_respawn",
        () -> NPCEntityLifecycleTest::testRemovalReasonIsResetOnRespawn);
    TEST_FUNCTIONS.register(
        "deleted_n_p_c_is_not_restorable_for_owner",
        () -> NPCEntityLifecycleTest::testDeletedNPCIsNotRestorableForOwner);
    TEST_FUNCTIONS.register(
        "respawn_keeps_index_entry", () -> NPCEntityLifecycleTest::testRespawnKeepsIndexEntry);
    TEST_FUNCTIONS.register(
        "loaded_n_p_c_stays_persistent",
        () -> NPCEntityLifecycleTest::testLoadedNPCStaysPersistent);
    TEST_FUNCTIONS.register(
        "constructed_n_p_c_is_persistent",
        () -> NPCEntityLifecycleTest::testConstructedNPCIsPersistent);
    TEST_FUNCTIONS.register(
        "construction_tolerates_persistence_hook",
        () -> NPCEntityLifecycleTest::testConstructionToleratesPersistenceHook);
    TEST_FUNCTIONS.register(
        "addon_display_attribute_override_keeps_visibility_data",
        () -> NPCEntityLifecycleTest::testAddonDisplayAttributeOverrideKeepsVisibilityData);
    TEST_FUNCTIONS.register(
        "non_persistent_n_p_c_is_not_stored_on_join_and_unload",
        () -> NPCEntityLifecycleTest::testNonPersistentNPCIsNotStoredOnJoinAndUnload);
    TEST_FUNCTIONS.register(
        "non_persistent_n_p_c_is_stored_on_explicit_despawn",
        () -> NPCEntityLifecycleTest::testNonPersistentNPCIsStoredOnExplicitDespawn);
    TEST_FUNCTIONS.register(
        "ensure_initialized_keeps_n_p_c_index",
        () -> NPCEntityLifecycleTest::testEnsureInitializedKeepsNPCIndex);
    TEST_FUNCTIONS.register(
        "deleted_n_p_c_is_discarded_on_load",
        () -> NPCEntityLifecycleTest::testDeletedNPCIsDiscardedOnLoad);
    TEST_FUNCTIONS.register(
        "killed_n_p_c_requires_forced_spawn",
        () -> NPCEntityLifecycleTest::testKilledNPCRequiresForcedSpawn);
    TEST_FUNCTIONS.register(
        "loaded_n_p_c_is_not_spawned_twice",
        () -> NPCEntityLifecycleTest::testLoadedNPCIsNotSpawnedTwice);
    TEST_FUNCTIONS.register(
        "action_groups_are_removed_on_leave",
        () -> NPCEntityLifecycleTest::testActionGroupsAreRemovedOnLeave);
    TEST_FUNCTIONS.register(
        "easy_n_p_c_entity_types_are_recognized",
        () -> NPCEntityLifecycleTest::testEasyNPCEntityTypesAreRecognized);

    TEST_FUNCTIONS.register(
        "backup_is_spread_over_ticks", () -> BackupTest::testBackupIsSpreadOverTicks);
    TEST_FUNCTIONS.register(
        "backup_restores_deleted_n_p_cs", () -> BackupTest::testBackupRestoresDeletedNPCs);
    TEST_FUNCTIONS.register("backup_matches_export", () -> BackupTest::testBackupMatchesExport);
    TEST_FUNCTIONS.register(
        "unchanged_n_p_c_is_linked_into_next_day",
        () -> BackupTest::testUnchangedNPCIsLinkedIntoNextDay);
    TEST_FUNCTIONS.register(
        "changed_n_p_c_is_saved_and_exported", () -> BackupTest::testChangedNPCIsSavedAndExported);
    TEST_FUNCTIONS.register(
        "backup_restores_over_changed_n_p_c", () -> BackupTest::testBackupRestoresOverChangedNPC);
    TEST_FUNCTIONS.register(
        "backup_restores_full_configuration",
        () -> BackupTest::testBackupRestoresFullConfiguration);

    TEST_FUNCTIONS.register("idle_n_p_c_skips_travel", () -> IdleNPCTest::testIdleNPCSkipsTravel);
    TEST_FUNCTIONS.register(
        "periodic_tick_runs_travel", () -> IdleNPCTest::testPeriodicTickRunsTravel);
    TEST_FUNCTIONS.register("moving_n_p_c_runs_travel", () -> IdleNPCTest::testMovingNPCRunsTravel);
    TEST_FUNCTIONS.register(
        "airborne_or_hurt_n_p_c_runs_travel", () -> IdleNPCTest::testAirborneOrHurtNPCRunsTravel);
    TEST_FUNCTIONS.register(
        "nearby_player_keeps_travel", () -> IdleNPCTest::testNearbyPlayerKeepsTravel);
    TEST_FUNCTIONS.register("spectator_is_ignored", () -> IdleNPCTest::testSpectatorIsIgnored);
    TEST_FUNCTIONS.register(
        "look_goal_waits_after_failed_search",
        () -> IdleNPCTest::testLookGoalWaitsAfterFailedSearch);
    TEST_FUNCTIONS.register(
        "near_player_goal_waits_for_player",
        () -> PacedGoalTest::testNearPlayerGoalWaitsForPlayer);
    TEST_FUNCTIONS.register(
        "look_at_mob_goal_waits_after_failed_search",
        () -> PacedGoalTest::testLookAtMobGoalWaitsAfterFailedSearch);
    TEST_FUNCTIONS.register(
        "move_through_village_goal_pauses_after_walk",
        () -> PacedGoalTest::testMoveThroughVillageGoalPausesAfterWalk);
    TEST_FUNCTIONS.register(
        "stroll_objectives_wait_for_player",
        () -> PacedGoalTest::testStrollObjectivesWaitForPlayer);
    TEST_FUNCTIONS.register(
        "stroll_starts_with_distant_player",
        () -> PacedGoalTest::testStrollStartsWithDistantPlayer);
    TEST_FUNCTIONS.register(
        "change_is_saved_after_minimum_age",
        () -> NPCSaveSchedulerTest::testChangeIsSavedAfterMinimumAge);
    TEST_FUNCTIONS.register(
        "unchanged_n_p_c_is_not_saved", () -> NPCSaveSchedulerTest::testUnchangedNPCIsNotSaved);
    TEST_FUNCTIONS.register(
        "batch_size_limits_saves_per_run",
        () -> NPCSaveSchedulerTest::testBatchSizeLimitsSavesPerRun);
    TEST_FUNCTIONS.register(
        "unload_during_pending_write_keeps_newest_data",
        () -> NPCSaveSchedulerTest::testUnloadDuringPendingWriteKeepsNewestData);
    TEST_FUNCTIONS.register(
        "autosave_writes_changed_n_p_c_file",
        () -> NPCSaveSchedulerTest::testAutosaveWritesChangedNPCFile);
    TEST_FUNCTIONS.register(
        "disabled_interval_keeps_change_until_unload",
        () -> NPCSaveSchedulerTest::testDisabledIntervalKeepsChangeUntilUnload);
    TEST_FUNCTIONS.register(
        "missing_index_hash_is_adopted_without_write",
        () -> NPCSaveSchedulerTest::testMissingIndexHashIsAdoptedWithoutWrite);
    TEST_FUNCTIONS.register(
        "fired_spawn_action_is_saved", () -> NPCSaveSchedulerTest::testFiredSpawnActionIsSaved);

    TEST_FUNCTIONS.register(
        "mass_spawn_stays_responsive", () -> NPCMassLifecycleTest::testMassSpawnStaysResponsive);
    TEST_FUNCTIONS.register(
        "mass_player_leave_stays_responsive",
        () -> NPCMassLifecycleTest::testMassPlayerLeaveStaysResponsive);
    TEST_FUNCTIONS.register(
        "mass_removal_stays_responsive",
        () -> NPCMassLifecycleTest::testMassRemovalStaysResponsive);

    TEST_FUNCTIONS.register(
        "spawned_n_p_c_has_home_position",
        () -> NavigationHomePositionTest::testSpawnedNPCHasHomePosition);
    TEST_FUNCTIONS.register(
        "home_position_is_synched", () -> NavigationHomePositionTest::testHomePositionIsSynched);
    TEST_FUNCTIONS.register(
        "home_position_survives_save_and_load",
        () -> NavigationHomePositionTest::testHomePositionSurvivesSaveAndLoad);

    TEST_FUNCTIONS.register(
        "every_command_argument_can_be_synchronized",
        () -> CommandArgumentTypeTest::testEveryCommandArgumentCanBeSynchronized);

    TEST_FUNCTIONS.register(
        "equal_button_labels_lock_per_dialog",
        () -> DialogButtonIdentityTest::testEqualButtonLabelsLockPerDialog);
    TEST_FUNCTIONS.register(
        "equal_button_labels_reach_execution_limit_per_dialog",
        () -> DialogButtonIdentityTest::testEqualButtonLabelsReachExecutionLimitPerDialog);
    TEST_FUNCTIONS.register(
        "equal_actions_reach_execution_limit_per_button",
        () -> DialogButtonIdentityTest::testEqualActionsReachExecutionLimitPerButton);
    TEST_FUNCTIONS.register(
        "bank_teller_locks_withdrawals_by_balance",
        () -> DialogButtonIdentityTest::testBankTellerLocksWithdrawalsByBalance);

    TEST_FUNCTIONS.register(
        "distance_actions_trigger_per_range",
        () -> DistanceActionTest::testDistanceActionsTriggerPerRange);
    TEST_FUNCTIONS.register(
        "distance_actions_run_once_per_player",
        () -> DistanceActionTest::testDistanceActionsRunOncePerPlayer);
    TEST_FUNCTIONS.register(
        "distance_actions_trigger_again_after_leaving",
        () -> DistanceActionTest::testDistanceActionsTriggerAgainAfterLeaving);
    TEST_FUNCTIONS.register(
        "distance_actions_trigger_again_while_others_stay",
        () -> DistanceActionTest::testDistanceActionsTriggerAgainWhileOthersStay);
    TEST_FUNCTIONS.register(
        "owner_is_greeted_again_after_login",
        () -> DistanceActionTest::testOwnerIsGreetedAgainAfterLogin);

    TEST_FUNCTIONS.register(
        "navigation_type_changes_the_navigation",
        () -> NavigationTypeTest::testNavigationTypeChangesTheNavigation);
    TEST_FUNCTIONS.register(
        "navigation_is_only_refreshed_on_change",
        () -> NavigationTypeTest::testNavigationIsOnlyRefreshedOnChange);
    TEST_FUNCTIONS.register(
        "home_command_keeps_negative_block_position",
        () -> NavigationTypeTest::testHomeCommandKeepsNegativeBlockPosition);
    TEST_FUNCTIONS.register(
        "gravity_is_restored_after_flying",
        () -> NavigationTypeTest::testGravityIsRestoredAfterFlying);
    TEST_FUNCTIONS.register(
        "render_entity_type_selects_the_navigation",
        () -> NavigationTypeTest::testRenderEntityTypeSelectsTheNavigation);
    TEST_FUNCTIONS.register(
        "navigation_type_survives_preset_import",
        () -> NavigationTypeTest::testNavigationTypeSurvivesPresetImport);
    TEST_FUNCTIONS.register(
        "hover_heights_are_set_independently",
        () -> NavigationTypeTest::testHoverHeightsAreSetIndependently);

    TEST_FUNCTIONS.register(
        "bat_is_available_as_render_entity",
        () -> RenderEntityTypeTest::testBatIsAvailableAsRenderEntity);
    TEST_FUNCTIONS.register(
        "pathfinder_mob_lookup_stays_type_safe",
        () -> RenderEntityTypeTest::testPathfinderMobLookupStaysTypeSafe);
    TEST_FUNCTIONS.register(
        "render_entity_is_reused_per_entity_type",
        () -> RenderEntityTypeTest::testRenderEntityIsReusedPerEntityType);

    TEST_FUNCTIONS.register(
        "state_action_applies_every_operation",
        () -> NpcStateTest::testStateActionAppliesEveryOperation);
    TEST_FUNCTIONS.register(
        "invalid_state_action_is_ignored", () -> NpcStateTest::testInvalidStateActionIsIgnored);
    TEST_FUNCTIONS.register(
        "debug_action_still_writes_the_state",
        () -> NpcStateTest::testDebugActionStillWritesTheState);
    TEST_FUNCTIONS.register(
        "state_condition_locks_dialog_button",
        () -> NpcStateTest::testStateConditionLocksDialogButton);
    TEST_FUNCTIONS.register(
        "state_is_reset_on_preset_import", () -> NpcStateTest::testStateIsResetOnPresetImport);
    TEST_FUNCTIONS.register(
        "state_change_notifies_listener", () -> NpcStateTest::testStateChangeNotifiesListener);
    TEST_FUNCTIONS.register(
        "forge_keeper_preset_uses_states", () -> NpcStateTest::testForgeKeeperPresetUsesStates);

    TEST_FUNCTIONS.register(
        "every_objective_type_creates_its_goal",
        () -> ObjectiveGoalCreationTest::testEveryObjectiveTypeCreatesItsGoal);
    TEST_FUNCTIONS.register(
        "every_objective_type_survives_ticking",
        () -> ObjectiveGoalCreationTest::testEveryObjectiveTypeSurvivesTicking);

    TEST_FUNCTIONS.register(
        "objective_values_from_preset_are_clamped",
        () -> ObjectivePresetTest::testObjectiveValuesFromPresetAreClamped);
    TEST_FUNCTIONS.register(
        "player_target_objective_is_registered_on_join",
        () -> ObjectivePresetTest::testPlayerTargetObjectiveIsRegisteredOnJoin);
    TEST_FUNCTIONS.register(
        "entity_target_objective_is_released_on_leave",
        () -> ObjectivePresetTest::testEntityTargetObjectiveIsReleasedOnLeave);

    TEST_FUNCTIONS.register(
        "command_block_preset_import",
        () -> PresetCommandSecurityTest::testCommandBlockPresetImport);
    TEST_FUNCTIONS.register(
        "player_preset_import", () -> PresetCommandSecurityTest::testPlayerPresetImport);
    TEST_FUNCTIONS.register(
        "console_preset_import", () -> PresetCommandSecurityTest::testConsolePresetImport);
    TEST_FUNCTIONS.register(
        "console_preset_import_with_owner",
        () -> PresetCommandSecurityTest::testConsolePresetImportWithOwner);

    TEST_FUNCTIONS.register("mod_registered", () -> SmokeTest::testModRegistered);

    TEST_FUNCTIONS.register(
        "trade_use_persistence_after_nbt_round_trip",
        () -> TradingPersistenceTest::testTradeUsePersistenceAfterNbtRoundTrip);
    TEST_FUNCTIONS.register(
        "advanced_max_uses_preserves_current_uses",
        () -> TradingPersistenceTest::testAdvancedMaxUsesPreservesCurrentUses);
    TEST_FUNCTIONS.register(
        "basic_trading_offers_update_applies_correct_fields",
        () -> TradingPersistenceTest::testBasicTradingOffersUpdateAppliesCorrectFields);
    TEST_FUNCTIONS.register(
        "timed_trading_reset_restores_uses",
        () -> TradingPersistenceTest::testTimedTradingResetRestoresUses);

    TEST_FUNCTIONS.register(
        "villager_variant_resolves_profession_and_type",
        () -> VillagerVariantTest::testVillagerVariantResolvesProfessionAndType);

    TEST_FUNCTIONS.register(
        "night_visibility_is_respected",
        () -> VisibilityAttributeTest::testNightVisibilityIsRespected);
    TEST_FUNCTIONS.register(
        "owner_does_not_override_night_visibility",
        () -> VisibilityAttributeTest::testOwnerDoesNotOverrideNightVisibility);
    TEST_FUNCTIONS.register(
        "owner_visibility_is_respected",
        () -> VisibilityAttributeTest::testOwnerVisibilityIsRespected);
    TEST_FUNCTIONS.register(
        "game_mode_visibility_is_respected",
        () -> VisibilityAttributeTest::testGameModeVisibilityIsRespected);
    TEST_FUNCTIONS.register(
        "preview_resolves_simulated_day_time",
        () -> VisibilityAttributeTest::testPreviewResolvesSimulatedDayTime);
    TEST_FUNCTIONS.register(
        "main_visibility_is_respected",
        () -> VisibilityAttributeTest::testMainVisibilityIsRespected);
    TEST_FUNCTIONS.register(
        "visibility_conditions_are_evaluated_per_player",
        () -> VisibilityAttributeTest::testVisibilityConditionsAreEvaluatedPerPlayer);
    TEST_FUNCTIONS.register(
        "empty_visibility_conditions_keep_n_p_c_visible",
        () -> VisibilityAttributeTest::testEmptyVisibilityConditionsKeepNPCVisible);
    TEST_FUNCTIONS.register(
        "unsupported_visibility_conditions_are_ignored",
        () -> VisibilityAttributeTest::testUnsupportedVisibilityConditionsAreIgnored);
    TEST_FUNCTIONS.register(
        "visibility_conditions_survive_save_and_load",
        () -> VisibilityAttributeTest::testVisibilityConditionsSurviveSaveAndLoad);
    TEST_FUNCTIONS.register(
        "stop_seen_by_player_drops_cached_visibility",
        () -> VisibilityAttributeTest::testStopSeenByPlayerDropsCachedVisibility);
    TEST_FUNCTIONS.register(
        "invalid_name_visibility_is_reported_once",
        () -> VisibilityAttributeTest::testInvalidNameVisibilityIsReportedOnce);

    TEST_FUNCTIONS.register(
        "base_preset_exists_for_every_spawn_egg",
        () -> BasePresetTest::testBasePresetExistsForEverySpawnEgg);
    TEST_FUNCTIONS.register(
        "base_presets_are_written", () -> BasePresetTest::testBasePresetsAreWritten);
    TEST_FUNCTIONS.register(
        "shipped_base_presets_are_up_to_date",
        () -> BasePresetTest::testShippedBasePresetsAreUpToDate);
    TEST_FUNCTIONS.register(
        "base_preset_is_usable_as_parent", () -> BasePresetTest::testBasePresetIsUsableAsParent);

    TEST_FUNCTIONS.register(
        "default_presets_are_valid", () -> DefaultPresetRoundTripTest::testDefaultPresetsAreValid);
    TEST_FUNCTIONS.register(
        "default_presets_survive_regeneration",
        () -> DefaultPresetRoundTripTest::testDefaultPresetsSurviveRegeneration);
    TEST_FUNCTIONS.register(
        "default_presets_spawn_and_keep_running",
        () -> DefaultPresetRoundTripTest::testDefaultPresetsSpawnAndKeepRunning);

    TEST_FUNCTIONS.register(
        "audience_contains_every_player_in_range",
        () -> IntervalActionAudienceTest::testAudienceContainsEveryPlayerInRange);
    TEST_FUNCTIONS.register(
        "owner_is_preferred_as_initiator",
        () -> IntervalActionAudienceTest::testOwnerIsPreferredAsInitiator);
    TEST_FUNCTIONS.register(
        "owner_condition_limits_the_event",
        () -> IntervalActionAudienceTest::testOwnerConditionLimitsTheEvent);
    TEST_FUNCTIONS.register(
        "nothing_fires_without_the_owner",
        () -> IntervalActionAudienceTest::testNothingFiresWithoutTheOwner);

    TEST_FUNCTIONS.register(
        "missing_objective_data_keeps_default_objectives",
        () -> PresetDefaultBaselineTest::testMissingObjectiveDataKeepsDefaultObjectives);
    TEST_FUNCTIONS.register(
        "empty_objective_data_removes_all_objectives",
        () -> PresetDefaultBaselineTest::testEmptyObjectiveDataRemovesAllObjectives);
    TEST_FUNCTIONS.register(
        "custom_objective_data_replaces_default_objectives",
        () -> PresetDefaultBaselineTest::testCustomObjectiveDataReplacesDefaultObjectives);

    TEST_FUNCTIONS.register(
        "export_keeps_identity", () -> PresetIdentityTest::testExportKeepsIdentity);
    TEST_FUNCTIONS.register(
        "import_restores_deleted_n_p_c", () -> PresetIdentityTest::testImportRestoresDeletedNPC);
    TEST_FUNCTIONS.register(
        "import_new_creates_new_identity",
        () -> PresetIdentityTest::testImportNewCreatesNewIdentity);
    TEST_FUNCTIONS.register(
        "import_keeps_target_position", () -> PresetIdentityTest::testImportKeepsTargetPosition);
    TEST_FUNCTIONS.register(
        "export_exposes_identity", () -> PresetIdentityTest::testExportExposesIdentity);
    TEST_FUNCTIONS.register(
        "import_reports_created_entity", () -> PresetIdentityTest::testImportReportsCreatedEntity);
    TEST_FUNCTIONS.register(
        "import_reports_updated_entity", () -> PresetIdentityTest::testImportReportsUpdatedEntity);
    TEST_FUNCTIONS.register(
        "import_reports_replaced_entity",
        () -> PresetIdentityTest::testImportReportsReplacedEntity);
    TEST_FUNCTIONS.register(
        "preset_item_drops_identity", () -> PresetIdentityTest::testPresetItemDropsIdentity);
    TEST_FUNCTIONS.register(
        "import_with_malformed_u_u_i_d_creates_new_n_p_c",
        () -> PresetIdentityTest::testImportWithMalformedUUIDCreatesNewNPC);
    TEST_FUNCTIONS.register(
        "preset_item_with_malformed_preset_u_u_i_d_spawns",
        () -> PresetIdentityTest::testPresetItemWithMalformedPresetUUIDSpawns);

    TEST_FUNCTIONS.register(
        "preset_survives_round_trip", () -> PresetRoundTripTest::testPresetSurvivesRoundTrip);
    TEST_FUNCTIONS.register(
        "preset_survives_round_trip_for_villager",
        () -> PresetRoundTripTest::testPresetSurvivesRoundTripForVillager);
    TEST_FUNCTIONS.register(
        "configuration_survives_round_trip",
        () -> PresetRoundTripTest::testConfigurationSurvivesRoundTrip);
    TEST_FUNCTIONS.register("export_is_compact", () -> PresetRoundTripTest::testExportIsCompact);
    TEST_FUNCTIONS.register(
        "export_is_compact_for_villager",
        () -> PresetRoundTripTest::testExportIsCompactForVillager);

    TEST_FUNCTIONS.register(
        "preset_item_spawns_configured_n_p_c",
        () -> PresetSpawnTest::testPresetItemSpawnsConfiguredNPC);
    TEST_FUNCTIONS.register(
        "preset_item_spawns_configured_villager",
        () -> PresetSpawnTest::testPresetItemSpawnsConfiguredVillager);
    TEST_FUNCTIONS.register(
        "spawner_spawns_configured_n_p_c", () -> PresetSpawnTest::testSpawnerSpawnsConfiguredNPC);
    TEST_FUNCTIONS.register(
        "preset_import_sets_home", () -> PresetSpawnTest::testPresetImportSetsHome);
    TEST_FUNCTIONS.register(
        "preset_handler_creates_preset_item",
        () -> PresetSpawnTest::testPresetHandlerCreatesPresetItem);
    TEST_FUNCTIONS.register(
        "preset_item_is_consumed_on_spawn", () -> PresetSpawnTest::testPresetItemIsConsumedOnSpawn);

    TEST_FUNCTIONS.register(
        "malformed_u_u_i_d_tags_keep_spawner_loadable",
        () -> SpawnerBlockEntityTest::testMalformedUUIDTagsKeepSpawnerLoadable);

    TEST_FUNCTIONS.register(
        "npc_without_stored_sounds_still_has_sounds",
        () -> StoredDataTest::testNPCWithoutStoredSoundsStillHasSounds);
    TEST_FUNCTIONS.register(
        "villager_without_stored_sounds_still_has_sounds",
        () -> StoredDataTest::testVillagerWithoutStoredSoundsStillHasSounds);
    TEST_FUNCTIONS.register(
        "objectives_survive_without_target_flags",
        () -> StoredDataTest::testObjectivesSurviveWithoutTargetFlags);
    TEST_FUNCTIONS.register(
        "unchanged_npc_stores_no_boilerplate",
        () -> StoredDataTest::testUnchangedNPCStoresNoBoilerplate);
    TEST_FUNCTIONS.register(
        "stored_npc_data_is_deterministic", () -> StoredDataTest::testStoredNPCDataIsDeterministic);

    TEST_FUNCTIONS.register(
        "water_state_is_writable", () -> WaterStateAccessTest::testWaterStateIsWritable);

    TEST_FUNCTIONS.register(
        "fallback_stays_out_when_a_regular_action_fired",
        () -> FallbackActionTest::testFallbackStaysOutWhenARegularActionFired);
    TEST_FUNCTIONS.register(
        "fallback_runs_without_a_wait", () -> FallbackActionTest::testFallbackRunsWithoutAWait);
    TEST_FUNCTIONS.register(
        "fallback_runs_only_once", () -> FallbackActionTest::testFallbackRunsOnlyOnce);
    TEST_FUNCTIONS.register(
        "screen_action_without_a_player_is_skipped",
        () -> FallbackActionTest::testScreenActionWithoutAPlayerIsSkipped);

    TEST_FUNCTIONS.register(
        "unmet_conditional_dialog_falls_through_to_the_next_one",
        () -> ConditionalDialogActionTest::testUnmetConditionalDialogFallsThroughToTheNextOne);
    TEST_FUNCTIONS.register(
        "met_conditional_dialog_blocks_later_screen_actions",
        () -> ConditionalDialogActionTest::testMetConditionalDialogBlocksLaterScreenActions);
    TEST_FUNCTIONS.register(
        "fallback_runs_when_no_conditional_dialog_matches",
        () -> ConditionalDialogActionTest::testFallbackRunsWhenNoConditionalDialogMatches);
    TEST_FUNCTIONS.register(
        "action_conditions_select_the_dialog",
        () -> ConditionalDialogActionTest::testActionConditionsSelectTheDialog);
    TEST_FUNCTIONS.register(
        "action_chance_is_rolled_once",
        () -> ConditionalDialogActionTest::testActionChanceIsRolledOnce);
    TEST_FUNCTIONS.register(
        "dialog_chance_is_rolled_once",
        () -> ConditionalDialogActionTest::testDialogChanceIsRolledOnce);

    TEST_FUNCTIONS.register(
        "immovable_n_p_c_is_not_pushed", () -> ImmovableAttributeTest::testImmovableNPCIsNotPushed);
    TEST_FUNCTIONS.register(
        "immovable_n_p_c_loses_its_movement_objectives",
        () -> ImmovableAttributeTest::testImmovableNPCLosesItsMovementObjectives);

    TEST_FUNCTIONS.register(
        "move_keeps_the_chain_running", () -> MoveActionTest::testMoveKeepsTheChainRunning);
    TEST_FUNCTIONS.register(
        "move_and_wait_parks_the_chain", () -> MoveActionTest::testMoveAndWaitParksTheChain);
    TEST_FUNCTIONS.register(
        "arrival_resumes_the_chain", () -> MoveActionTest::testArrivalResumesTheChain);
    TEST_FUNCTIONS.register(
        "timeout_resumes_the_chain", () -> MoveActionTest::testTimeoutResumesTheChain);
    TEST_FUNCTIONS.register(
        "immovable_n_p_c_does_not_block_the_chain",
        () -> MoveActionTest::testImmovableNPCDoesNotBlockTheChain);
    TEST_FUNCTIONS.register(
        "second_move_replaces_the_first_goal",
        () -> MoveActionTest::testSecondMoveReplacesTheFirstGoal);
    TEST_FUNCTIONS.register(
        "move_without_target_is_skipped", () -> MoveActionTest::testMoveWithoutTargetIsSkipped);

    TEST_FUNCTIONS.register(
        "new_n_p_c_is_fully_opaque", () -> OpacityAttributeTest::testNewNPCIsFullyOpaque);
    TEST_FUNCTIONS.register(
        "opacity_action_changes_the_attribute",
        () -> OpacityAttributeTest::testOpacityActionChangesTheAttribute);
    TEST_FUNCTIONS.register(
        "opacity_is_exported_with_the_preset",
        () -> OpacityAttributeTest::testOpacityIsExportedWithThePreset);
    TEST_FUNCTIONS.register(
        "opacity_is_clamped_to_the_allowed_range",
        () -> OpacityAttributeTest::testOpacityIsClampedToTheAllowedRange);

    TEST_FUNCTIONS.register(
        "pause_and_resume_of_a_single_n_p_c", () -> PauseTest::testPauseAndResumeOfASingleNPC);
    TEST_FUNCTIONS.register(
        "paused_n_p_c_skips_its_base_tick", () -> PauseTest::testPausedNPCSkipsItsBaseTick);
    TEST_FUNCTIONS.register(
        "pause_survives_save_and_load", () -> PauseTest::testPauseSurvivesSaveAndLoad);
    TEST_FUNCTIONS.register(
        "global_pause_covers_every_n_p_c", () -> PauseTest::testGlobalPauseCoversEveryNPC);
    TEST_FUNCTIONS.register(
        "global_resume_keeps_individual_pause",
        () -> PauseTest::testGlobalResumeKeepsIndividualPause);
    TEST_FUNCTIONS.register(
        "global_pause_ends_with_the_server", () -> PauseTest::testGlobalPauseEndsWithTheServer);
    TEST_FUNCTIONS.register("paused_state_is_synched", () -> PauseTest::testPausedStateIsSynched);

    TEST_FUNCTIONS.register(
        "idle_time_grows_while_the_player_stands_still",
        () -> PlayerIdleTest::testIdleTimeGrowsWhileThePlayerStandsStill);
    TEST_FUNCTIONS.register(
        "movement_resets_the_idle_time", () -> PlayerIdleTest::testMovementResetsTheIdleTime);
    TEST_FUNCTIONS.register(
        "idle_time_of_an_unknown_player_is_zero",
        () -> PlayerIdleTest::testIdleTimeOfAnUnknownPlayerIsZero);

    TEST_FUNCTIONS.register(
        "sound_action_plays_a_known_sound", () -> SoundActionTest::testSoundActionPlaysAKnownSound);
    TEST_FUNCTIONS.register(
        "sound_action_keeps_its_source_volume_and_pitch",
        () -> SoundActionTest::testSoundActionKeepsItsSourceVolumeAndPitch);
    TEST_FUNCTIONS.register(
        "sound_action_without_a_valid_sound_is_skipped",
        () -> SoundActionTest::testSoundActionWithoutAValidSoundIsSkipped);

    TEST_FUNCTIONS.register(
        "lever_is_pulled_with_and_without_held_item",
        () -> InteractBlockActionTest::testLeverIsPulledWithAndWithoutHeldItem);

    TEST_FUNCTIONS.register(
        "trade_actions_trigger_for_humanoid",
        () -> TradingActionTest::testTradeActionsTriggerForHumanoid);
    TEST_FUNCTIONS.register(
        "trade_actions_trigger_for_villager",
        () -> TradingActionTest::testTradeActionsTriggerForVillager);
    TEST_FUNCTIONS.register(
        "trade_actions_trigger_for_wandering_trader",
        () -> TradingActionTest::testTradeActionsTriggerForWanderingTrader);
    TEST_FUNCTIONS.register(
        "menu_trade_counts_once_for_humanoid",
        () -> TradingActionTest::testMenuTradeCountsOnceForHumanoid);
    TEST_FUNCTIONS.register(
        "menu_trade_counts_once_for_villager",
        () -> TradingActionTest::testMenuTradeCountsOnceForVillager);
    TEST_FUNCTIONS.register(
        "menu_trade_counts_once_for_wandering_trader",
        () -> TradingActionTest::testMenuTradeCountsOnceForWanderingTrader);

    TEST_FUNCTIONS.register(
        "wait_delays_the_following_actions",
        () -> WaitActionTest::testWaitDelaysTheFollowingActions);
    TEST_FUNCTIONS.register(
        "remaining_wait_survives_save_and_load",
        () -> WaitActionTest::testRemainingWaitSurvivesSaveAndLoad);
    TEST_FUNCTIONS.register(
        "second_trigger_is_discarded", () -> WaitActionTest::testSecondTriggerIsDiscarded);
    TEST_FUNCTIONS.register(
        "different_events_run_in_parallel", () -> WaitActionTest::testDifferentEventsRunInParallel);
    TEST_FUNCTIONS.register(
        "interval_set_with_wait_runs_in_order",
        () -> WaitActionTest::testIntervalSetWithWaitRunsInOrder);
    TEST_FUNCTIONS.register(
        "interval_set_without_wait_picks_one_entry",
        () -> WaitActionTest::testIntervalSetWithoutWaitPicksOneEntry);
    TEST_FUNCTIONS.register(
        "screen_action_is_kept_over_the_wait",
        () -> WaitActionTest::testScreenActionIsKeptOverTheWait);
    TEST_FUNCTIONS.register(
        "fallback_runs_once_after_the_wait",
        () -> WaitActionTest::testFallbackRunsOnceAfterTheWait);
    TEST_FUNCTIONS.register(
        "preset_import_cancels_the_chain", () -> WaitActionTest::testPresetImportCancelsTheChain);
    TEST_FUNCTIONS.register(
        "death_cancels_the_chain", () -> WaitActionTest::testDeathCancelsTheChain);

    TEST_FUNCTIONS.register("owner_moves_n_p_c", () -> MoveEasyNPCItemTest::testOwnerMovesNPC);
    TEST_FUNCTIONS.register(
        "creative_player_moves_n_p_c", () -> MoveEasyNPCItemTest::testCreativePlayerMovesNPC);
    TEST_FUNCTIONS.register(
        "stranger_cannot_move_n_p_c", () -> MoveEasyNPCItemTest::testStrangerCannotMoveNPC);

    TEST_FUNCTIONS.register(
        "owner_set_changes_owner", () -> OwnerCommandTest::testOwnerSetChangesOwner);
    TEST_FUNCTIONS.register(
        "owner_remove_clears_owner", () -> OwnerCommandTest::testOwnerRemoveClearsOwner);
    TEST_FUNCTIONS.register(
        "owner_set_requires_gamemaster", () -> OwnerCommandTest::testOwnerSetRequiresGamemaster);
    TEST_FUNCTIONS.register(
        "owner_change_updates_owner_index",
        () -> OwnerCommandTest::testOwnerChangeUpdatesOwnerIndex);
    TEST_FUNCTIONS.register(
        "same_owner_fires_one_event", () -> OwnerCommandTest::testSameOwnerFiresOneEvent);
    TEST_FUNCTIONS.register(
        "owner_set_before_spawn_fires_one_event",
        () -> OwnerCommandTest::testOwnerSetBeforeSpawnFiresOneEvent);

    TEST_FUNCTIONS.register(
        "assist_owner_targets_what_the_owner_attacks",
        () -> AssistOwnerTest::testAssistOwnerTargetsWhatTheOwnerAttacks);
    TEST_FUNCTIONS.register(
        "assist_owner_requires_owner", () -> AssistOwnerTest::testAssistOwnerRequiresOwner);
    TEST_FUNCTIONS.register(
        "owner_goals_ignore_allies", () -> AssistOwnerTest::testOwnerGoalsIgnoreAllies);

    TEST_FUNCTIONS.register(
        "boss_bar_is_hidden_by_default", () -> BossBarTest::testBossBarIsHiddenByDefault);
    TEST_FUNCTIONS.register(
        "boss_bar_is_shown_to_player_in_range",
        () -> BossBarTest::testBossBarIsShownToPlayerInRange);
    TEST_FUNCTIONS.register(
        "boss_bar_is_hidden_from_player_out_of_range",
        () -> BossBarTest::testBossBarIsHiddenFromPlayerOutOfRange);
    TEST_FUNCTIONS.register(
        "boss_bar_is_removed_after_death", () -> BossBarTest::testBossBarIsRemovedAfterDeath);
    TEST_FUNCTIONS.register(
        "invalid_boss_bar_values_are_rejected",
        () -> BossBarTest::testInvalidBossBarValuesAreRejected);
    TEST_FUNCTIONS.register(
        "boss_bar_settings_are_exported_with_the_preset",
        () -> BossBarTest::testBossBarSettingsAreExportedWithThePreset);
    TEST_FUNCTIONS.register(
        "boss_bar_is_removed_when_player_stops_seeing_n_p_c",
        () -> BossBarTest::testBossBarIsRemovedWhenPlayerStopsSeeingNPC);
    TEST_FUNCTIONS.register(
        "boss_bar_is_auto_hidden_and_shown_again_when_fighting",
        () -> BossBarTest::testBossBarIsAutoHiddenAndShownAgainWhenFighting);
    TEST_FUNCTIONS.register(
        "boss_bar_command_changes_settings", () -> BossBarTest::testBossBarCommandChangesSettings);
    TEST_FUNCTIONS.register(
        "boss_bar_command_rejects_out_of_range_values",
        () -> BossBarTest::testBossBarCommandRejectsOutOfRangeValues);
    TEST_FUNCTIONS.register(
        "boss_bar_settings_are_saved_and_loaded",
        () -> BossBarTest::testBossBarSettingsAreSavedAndLoaded);
    TEST_FUNCTIONS.register(
        "boss_bar_auto_hide_is_reset_when_player_comes_back",
        () -> BossBarTest::testBossBarAutoHideIsResetWhenPlayerComesBack);

    TEST_FUNCTIONS.register(
        "integration_lists_example_profiles",
        () -> EasyModelEntitiesTest::testIntegrationListsExampleProfiles);
    TEST_FUNCTIONS.register(
        "example_profiles_cover_every_body_type",
        () -> EasyModelEntitiesTest::testExampleProfilesCoverEveryBodyType);
    TEST_FUNCTIONS.register(
        "spawn_egg_has_its_own_name",
        () -> EasyModelEntitiesTest::testSpawnEggHasItsOwnName);
    TEST_FUNCTIONS.register(
        "default_profile_defines_the_n_p_c",
        () -> EasyModelEntitiesTest::testDefaultProfileDefinesTheNPC);
    TEST_FUNCTIONS.register(
        "floating_profile_flies", () -> EasyModelEntitiesTest::testFloatingProfileFlies);
    TEST_FUNCTIONS.register(
        "aquatic_profile_swims", () -> EasyModelEntitiesTest::testAquaticProfileSwims);
    TEST_FUNCTIONS.register(
        "profile_survives_preset_import",
        () -> EasyModelEntitiesTest::testProfileSurvivesPresetImport);

    TEST_FUNCTIONS.register(
        "interaction_action_consumes_the_click",
        () -> InteractionResultTest::testInteractionActionConsumesTheClick);
    TEST_FUNCTIONS.register(
        "interaction_without_action_passes",
        () -> InteractionResultTest::testInteractionWithoutActionPasses);
    TEST_FUNCTIONS.register(
        "interaction_with_tool_item_passes",
        () -> InteractionResultTest::testInteractionWithToolItemPasses);
    TEST_FUNCTIONS.register(
        "pass_interaction_tag_contains_weapons",
        () -> InteractionResultTest::testPassInteractionTagContainsWeapons);
    TEST_FUNCTIONS.register(
        "pass_interaction_item_without_action_passes",
        () -> InteractionResultTest::testPassInteractionItemWithoutActionPasses);
    TEST_FUNCTIONS.register(
        "interaction_action_takes_precedence_over_pass_interaction_item",
        () -> InteractionResultTest::testInteractionActionTakesPrecedenceOverPassInteractionItem);

    TEST_FUNCTIONS.register(
        "spears_are_in_pass_interaction_tag",
        () -> SpearAttackTest::testSpearsAreInPassInteractionTag);
    TEST_FUNCTIONS.register(
        "attackable_n_p_c_can_be_hit_by_spear",
        () -> SpearAttackTest::testAttackableNPCCanBeHitBySpear);
    TEST_FUNCTIONS.register(
        "invulnerable_n_p_c_cannot_be_hit_by_spear",
        () -> SpearAttackTest::testInvulnerableNPCCannotBeHitBySpear);

    TEST_FUNCTIONS.register(
        "items_are_picked_up_into_inventory",
        () -> InventoryTest::testItemsArePickedUpIntoInventory);
    TEST_FUNCTIONS.register(
        "nothing_is_picked_up_by_default", () -> InventoryTest::testNothingIsPickedUpByDefault);
    TEST_FUNCTIONS.register(
        "full_inventory_rejects_items", () -> InventoryTest::testFullInventoryRejectsItems);
    TEST_FUNCTIONS.register(
        "inventory_is_dropped_on_death_when_enabled",
        () -> InventoryTest::testInventoryIsDroppedOnDeathWhenEnabled);
    TEST_FUNCTIONS.register(
        "inventory_is_not_dropped_on_death_by_default",
        () -> InventoryTest::testInventoryIsNotDroppedOnDeathByDefault);
    TEST_FUNCTIONS.register(
        "inventory_is_exported_with_the_preset",
        () -> InventoryTest::testInventoryIsExportedWithThePreset);
    TEST_FUNCTIONS.register(
        "preset_item_drops_inventory_contents",
        () -> InventoryTest::testPresetItemDropsInventoryContents);
    TEST_FUNCTIONS.register(
        "inventory_action_opens_player_slots",
        () -> InventoryTest::testInventoryActionOpensPlayerSlots);
    TEST_FUNCTIONS.register(
        "inventory_menu_moves_items_only_into_player_slots",
        () -> InventoryTest::testInventoryMenuMovesItemsOnlyIntoPlayerSlots);
    TEST_FUNCTIONS.register(
        "inventory_menu_closes_out_of_reach_or_without_n_p_c",
        () -> InventoryTest::testInventoryMenuClosesOutOfReachOrWithoutNPC);
    TEST_FUNCTIONS.register(
        "inventory_menu_does_not_duplicate_items_on_death",
        () -> InventoryTest::testInventoryMenuDoesNotDuplicateItemsOnDeath);
    TEST_FUNCTIONS.register(
        "spectator_cannot_open_inventory", () -> InventoryTest::testSpectatorCannotOpenInventory);

    TEST_FUNCTIONS.register(
        "owner_objective_without_owner_can_be_removed",
        () -> ObjectiveApiTest::testOwnerObjectiveWithoutOwnerCanBeRemoved);
    TEST_FUNCTIONS.register(
        "follow_owner_is_added_and_removed_once",
        () -> ObjectiveApiTest::testFollowOwnerIsAddedAndRemovedOnce);
    TEST_FUNCTIONS.register(
        "follow_nearest_player_is_added_and_removed_once",
        () -> ObjectiveApiTest::testFollowNearestPlayerIsAddedAndRemovedOnce);
    TEST_FUNCTIONS.register(
        "objective_events_fire_once_per_change",
        () -> ObjectiveApiTest::testObjectiveEventsFireOncePerChange);

    TEST_FUNCTIONS.register(
        "sit_on_shoulder_stores_n_p_c", () -> ShoulderTest::testSitOnShoulderStoresNPC);
    TEST_FUNCTIONS.register(
        "second_n_p_c_uses_right_shoulder", () -> ShoulderTest::testSecondNPCUsesRightShoulder);
    TEST_FUNCTIONS.register("dismount_respawns_n_p_c", () -> ShoulderTest::testDismountRespawnsNPC);
    TEST_FUNCTIONS.register("shoulder_size_limit", () -> ShoulderTest::testShoulderSizeLimit);
    TEST_FUNCTIONS.register(
        "attribute_toggles_objective", () -> ShoulderTest::testAttributeTogglesObjective);

    TEST_FUNCTIONS.register(
        "dismount_keeps_n_p_c_when_u_u_i_d_taken",
        () -> ShoulderTest::testDismountKeepsNPCWhenUUIDTaken);
    TEST_FUNCTIONS.register(
        "dismount_keeps_n_p_c_when_blocked", () -> ShoulderTest::testDismountKeepsNPCWhenBlocked);
    TEST_FUNCTIONS.register(
        "dismount_falls_back_to_player_position",
        () -> ShoulderTest::testDismountFallsBackToPlayerPosition);
    TEST_FUNCTIONS.register(
        "vanilla_shoulder_release_respawns_n_p_c",
        () -> ShoulderTest::testVanillaShoulderReleaseRespawnsNPC);
    TEST_FUNCTIONS.register(
        "vanilla_shoulder_release_keeps_blocked_n_p_c",
        () -> ShoulderTest::testVanillaShoulderReleaseKeepsBlockedNPC);
    TEST_FUNCTIONS.register(
        "player_death_puts_n_p_c_down", () -> ShoulderTest::testPlayerDeathPutsNPCDown);
    TEST_FUNCTIONS.register(
        "blocked_n_p_c_stays_on_shoulder_after_respawn",
        () -> ShoulderTest::testBlockedNPCStaysOnShoulderAfterRespawn);
    TEST_FUNCTIONS.register(
        "owner_dismount_blocks_remount", () -> ShoulderTest::testOwnerDismountBlocksRemount);
    TEST_FUNCTIONS.register(
        "remount_cooldown_survives_reload", () -> ShoulderTest::testRemountCooldownSurvivesReload);
    TEST_FUNCTIONS.register(
        "shoulder_cooldown_from_objective", () -> ShoulderTest::testShoulderCooldownFromObjective);
    TEST_FUNCTIONS.register(
        "shoulder_goal_respects_max_distance",
        () -> ShoulderTest::testShoulderGoalRespectsMaxDistance);
    TEST_FUNCTIONS.register(
        "shoulder_goal_stops_without_progress",
        () -> ShoulderTest::testShoulderGoalStopsWithoutProgress);
    TEST_FUNCTIONS.register(
        "shoulder_goal_waits_out_of_combat", () -> ShoulderTest::testShoulderGoalWaitsOutOfCombat);
    TEST_FUNCTIONS.register(
        "revive_rejects_n_p_c_on_shoulder", () -> ShoulderTest::testReviveRejectsNPCOnShoulder);
    TEST_FUNCTIONS.register(
        "sit_on_shoulder_rejects_unavailable_n_p_c",
        () -> ShoulderTest::testSitOnShoulderRejectsUnavailableNPC);
    TEST_FUNCTIONS.register(
        "shoulder_data_sent_to_clients_without_server_data",
        () -> ShoulderTest::testShoulderDataSentToClientsWithoutServerData);

    TEST_FUNCTIONS.register(
        "light_level_command_sets_light_level",
        () -> AttributeCommandTest::testLightLevelCommandSetsLightLevel);
    TEST_FUNCTIONS.register(
        "light_level_out_of_range_is_rejected",
        () -> AttributeCommandTest::testLightLevelOutOfRangeIsRejected);
    TEST_FUNCTIONS.register(
        "max_health_command_sets_max_health_and_health",
        () -> AttributeCommandTest::testMaxHealthCommandSetsMaxHealthAndHealth);
    TEST_FUNCTIONS.register(
        "max_health_out_of_range_is_rejected",
        () -> AttributeCommandTest::testMaxHealthOutOfRangeIsRejected);

    TEST_FUNCTIONS.register(
        "scale_command_accepts_root", () -> ModelRootCommandTest::testScaleCommandAcceptsRoot);
    TEST_FUNCTIONS.register(
        "rotate_command_accepts_root", () -> ModelRootCommandTest::testRotateCommandAcceptsRoot);
    TEST_FUNCTIONS.register(
        "position_command_accepts_root",
        () -> ModelRootCommandTest::testPositionCommandAcceptsRoot);
    TEST_FUNCTIONS.register(
        "scale_command_on_model_part_sets_custom_pose",
        () -> ModelRootCommandTest::testScaleCommandOnModelPartSetsCustomPose);

    TEST_FUNCTIONS.register("name_clear_hides_name", () -> NameCommandTest::testNameClearHidesName);
    TEST_FUNCTIONS.register(
        "name_color_keeps_visibility",
        () -> NameCommandTest::testNameColorKeepsVisibility);
    TEST_FUNCTIONS.register(
        "name_color_replaces_invalid_visibility",
        () -> NameCommandTest::testNameColorReplacesInvalidVisibility);

    TEST_FUNCTIONS.register(
        "unchanged_reload_writes_no_file",
        () -> NPCStorageWriteTest::testUnchangedReloadWritesNoFile);
    TEST_FUNCTIONS.register(
        "unchanged_reload_with_objectives_writes_no_file",
        () -> NPCStorageWriteTest::testUnchangedReloadWithObjectivesWritesNoFile);
    TEST_FUNCTIONS.register(
        "unchanged_reload_with_trading_writes_no_file",
        () -> NPCStorageWriteTest::testUnchangedReloadWithTradingWritesNoFile);
    TEST_FUNCTIONS.register(
        "equipment_change_is_saved", () -> NPCStorageWriteTest::testEquipmentChangeIsSaved);
    TEST_FUNCTIONS.register(
        "custom_name_change_is_saved", () -> NPCStorageWriteTest::testCustomNameChangeIsSaved);
    TEST_FUNCTIONS.register(
        "custom_name_removal_is_saved", () -> NPCStorageWriteTest::testCustomNameRemovalIsSaved);
    TEST_FUNCTIONS.register(
        "inventory_change_is_saved", () -> NPCStorageWriteTest::testInventoryChangeIsSaved);
    TEST_FUNCTIONS.register(
        "item_pickup_is_saved", () -> NPCStorageWriteTest::testItemPickupIsSaved);
    TEST_FUNCTIONS.register(
        "preset_import_is_saved", () -> NPCStorageWriteTest::testPresetImportIsSaved);
    TEST_FUNCTIONS.register(
        "preset_import_with_type_change_is_saved",
        () -> NPCStorageWriteTest::testPresetImportWithTypeChangeIsSaved);
    TEST_FUNCTIONS.register(
        "load_on_running_n_p_c_is_saved", () -> NPCStorageWriteTest::testLoadOnRunningNPCIsSaved);
    TEST_FUNCTIONS.register(
        "killed_n_p_c_is_still_saved", () -> NPCStorageWriteTest::testKilledNPCIsStillSaved);
    TEST_FUNCTIONS.register(
        "unload_with_player_is_still_saved",
        () -> NPCStorageWriteTest::testUnloadWithPlayerIsStillSaved);
    TEST_FUNCTIONS.register(
        "dimension_change_is_still_saved",
        () -> NPCStorageWriteTest::testDimensionChangeIsStillSaved);
    TEST_FUNCTIONS.register(
        "backup_run_skips_unchanged_n_p_c",
        () -> NPCStorageWriteTest::testBackupRunSkipsUnchangedNPC);
    TEST_FUNCTIONS.register(
        "backup_run_exports_changed_n_p_c",
        () -> NPCStorageWriteTest::testBackupRunExportsChangedNPC);
    TEST_FUNCTIONS.register(
        "list_command_reads_no_n_p_c_file",
        () -> NPCStorageWriteTest::testListCommandReadsNoNPCFile);
    TEST_FUNCTIONS.register(
        "repeated_save_keeps_index_clean",
        () -> NPCStorageWriteTest::testRepeatedSaveKeepsIndexClean);
    TEST_FUNCTIONS.register(
        "unchanged_pause_state_keeps_n_p_c_clean",
        () -> NPCStorageWriteTest::testUnchangedPauseStateKeepsNPCClean);
    TEST_FUNCTIONS.register(
        "shoulder_round_trip_writes_no_unchanged_file",
        () -> NPCStorageWriteTest::testShoulderRoundTripWritesNoUnchangedFile);
    TEST_FUNCTIONS.register(
        "shoulder_round_trips_keep_latest_changes",
        () -> NPCStorageWriteTest::testShoulderRoundTripsKeepLatestChanges);
    TEST_FUNCTIONS.register(
        "dialog_change_is_saved", () -> NPCStorageWriteTest::testDialogChangeIsSaved);
    TEST_FUNCTIONS.register(
        "dialog_removal_is_saved", () -> NPCStorageWriteTest::testDialogRemovalIsSaved);
    TEST_FUNCTIONS.register(
        "objective_change_is_saved", () -> NPCStorageWriteTest::testObjectiveChangeIsSaved);
    TEST_FUNCTIONS.register(
        "objective_removal_is_saved", () -> NPCStorageWriteTest::testObjectiveRemovalIsSaved);
    TEST_FUNCTIONS.register(
        "objective_refresh_keeps_n_p_c_clean",
        () -> NPCStorageWriteTest::testObjectiveRefreshKeepsNPCClean);
    TEST_FUNCTIONS.register(
        "hourly_flush_keeps_unchanged_n_p_c_clean",
        () -> NPCStorageWriteTest::testHourlyFlushKeepsUnchangedNPCClean);
    TEST_FUNCTIONS.register(
        "hourly_flush_saves_unmarked_change",
        () -> NPCStorageWriteTest::testHourlyFlushSavesUnmarkedChange);
    TEST_FUNCTIONS.register(
        "backup_run_exports_unmarked_change",
        () -> NPCStorageWriteTest::testBackupRunExportsUnmarkedChange);
    TEST_FUNCTIONS.register(
        "file_storage_stats_command_runs",
        () -> NPCStorageWriteTest::testFileStorageStatsCommandRuns);
    TEST_FUNCTIONS.register(
        "mass_reload_writes_no_unchanged_n_p_c_file",
        () -> NPCStorageWriteTest::testMassReloadWritesNoUnchangedNPCFile);

    TEST_FUNCTIONS.register(
        "killed_n_p_c_can_be_revived", () -> NPCEntityLifecycleTest::testKilledNPCCanBeRevived);
    TEST_FUNCTIONS.register(
        "revive_uses_given_position", () -> NPCEntityLifecycleTest::testReviveUsesGivenPosition);
    TEST_FUNCTIONS.register(
        "revived_n_p_c_has_full_health", () -> NPCEntityLifecycleTest::testRevivedNPCHasFullHealth);
    TEST_FUNCTIONS.register(
        "revive_rejects_deleted_n_p_c", () -> NPCEntityLifecycleTest::testReviveRejectsDeletedNPC);
    TEST_FUNCTIONS.register(
        "revive_rejects_loaded_n_p_c", () -> NPCEntityLifecycleTest::testReviveRejectsLoadedNPC);
    TEST_FUNCTIONS.register(
        "default_data_applied_on_every_creation_path",
        () -> NPCEntityLifecycleTest::testDefaultDataAppliedOnEveryCreationPath);

    TEST_FUNCTIONS.register(
        "explicit_priority_reaches_goal_selector",
        () -> ObjectiveApiTest::testExplicitPriorityReachesGoalSelector);

    TEST_FUNCTIONS.register(
        "attack_target_follows_attack_objectives",
        () -> ObjectiveApiTest::testAttackTargetFollowsAttackObjectives);

    TEST_FUNCTIONS.register(
        "melee_attack_uses_attack_speed", () -> ObjectiveApiTest::testMeleeAttackUsesAttackSpeed);
    TEST_FUNCTIONS.register(
        "melee_attack_reaches_target_in_next_block",
        () -> ObjectiveApiTest::testMeleeAttackReachesTargetInNextBlock);
    TEST_FUNCTIONS.register(
        "melee_attack_reaches_target_in_water",
        () -> ObjectiveApiTest::testMeleeAttackReachesTargetInWater);

    TEST_FUNCTIONS.register(
        "addon_data_is_exported_with_the_preset",
        () -> AddonDataTest::testAddonDataIsExportedWithThePreset);
    TEST_FUNCTIONS.register(
        "addon_items_are_not_copied_with_the_inventory_contents",
        () -> AddonDataTest::testAddonItemsAreNotCopiedWithTheInventoryContents);

    TEST_FUNCTIONS.register(
        "respawn_command_replaces_n_p_c",
        () -> NPCLifecycleCommandTest::testRespawnCommandReplacesNPC);
    TEST_FUNCTIONS.register(
        "revive_command_revives_killed_n_p_c",
        () -> NPCLifecycleCommandTest::testReviveCommandRevivesKilledNPC);
    TEST_FUNCTIONS.register(
        "revive_command_uses_given_position",
        () -> NPCLifecycleCommandTest::testReviveCommandUsesGivenPosition);
    TEST_FUNCTIONS.register(
        "revive_command_requires_access",
        () -> NPCLifecycleCommandTest::testReviveCommandRequiresAccess);
    TEST_FUNCTIONS.register(
        "revive_command_rejects_n_p_c_on_shoulder",
        () -> NPCLifecycleCommandTest::testReviveCommandRejectsNPCOnShoulder);

    TEST_FUNCTIONS.register(
        "shoulder_objective_command_sets_options",
        () -> ObjectiveCommandTest::testShoulderObjectiveCommandSetsOptions);
    TEST_FUNCTIONS.register(
        "shoulder_objective_command_requires_enabled_shoulder",
        () -> ObjectiveCommandTest::testShoulderObjectiveCommandRequiresEnabledShoulder);
    TEST_FUNCTIONS.register(
        "priority_command_reaches_goal_selector",
        () -> ObjectiveCommandTest::testPriorityCommandReachesGoalSelector);
    TEST_FUNCTIONS.register(
        "priority_command_rejects_unknown_objective",
        () -> ObjectiveCommandTest::testPriorityCommandRejectsUnknownObjective);
    TEST_FUNCTIONS.register(
        "repeated_follow_command_keeps_one_goal",
        () -> ObjectiveCommandTest::testRepeatedFollowCommandKeepsOneGoal);
    TEST_FUNCTIONS.register(
        "attack_command_adds_and_removes_objective",
        () -> ObjectiveCommandTest::testAttackCommandAddsAndRemovesObjective);
    TEST_FUNCTIONS.register(
        "attack_type_command_switches_attack_type",
        () -> ObjectiveCommandTest::testAttackTypeCommandSwitchesAttackType);
    TEST_FUNCTIONS.register(
        "attack_type_command_rejects_unknown_type",
        () -> ObjectiveCommandTest::testAttackTypeCommandRejectsUnknownType);
    TEST_FUNCTIONS.register(
        "attack_type_command_sets_several_attack_types",
        () -> ObjectiveCommandTest::testAttackTypeCommandSetsSeveralAttackTypes);
    TEST_FUNCTIONS.register(
        "attack_type_command_rejects_melee_with_zombie",
        () -> ObjectiveCommandTest::testAttackTypeCommandRejectsMeleeWithZombie);
    TEST_FUNCTIONS.register(
        "attack_list_command_shows_attack_types",
        () -> ObjectiveCommandTest::testAttackListCommandShowsAttackTypes);
    TEST_FUNCTIONS.register(
        "clear_target_command_clears_target",
        () -> ObjectiveCommandTest::testClearTargetCommandClearsTarget);
    TEST_FUNCTIONS.register(
        "model_changes_mark_n_p_c_as_changed",
        () -> NPCSaveSchedulerTest::testModelChangesMarkNPCAsChanged);
    TEST_FUNCTIONS.register(
        "owner_is_teleported_to_n_p_c", () -> TeleportCommandTest::testOwnerIsTeleportedToNPC);
    TEST_FUNCTIONS.register(
        "other_player_is_not_teleported",
        () -> TeleportCommandTest::testOtherPlayerIsNotTeleported);

    TEST_FUNCTIONS.register(
        "sit_command_puts_n_p_c_on_shoulder",
        () -> ShoulderCommandTest::testSitCommandPutsNPCOnShoulder);
    TEST_FUNCTIONS.register(
        "dismount_command_uses_side_and_cooldown",
        () -> ShoulderCommandTest::testDismountCommandUsesSideAndCooldown);
    TEST_FUNCTIONS.register(
        "dismount_command_without_side_frees_both_shoulders",
        () -> ShoulderCommandTest::testDismountCommandWithoutSideFreesBothShoulders);
    TEST_FUNCTIONS.register(
        "shoulder_command_only_controls_own_player",
        () -> ShoulderCommandTest::testShoulderCommandOnlyControlsOwnPlayer);
    TEST_FUNCTIONS.register(
        "enable_command_toggles_objective",
        () -> ShoulderCommandTest::testEnableCommandTogglesObjective);
    TEST_FUNCTIONS.register(
        "offset_command_travels_over_shoulder",
        () -> ShoulderCommandTest::testOffsetCommandTravelsOverShoulder);

    TEST_FUNCTIONS.register(
        "projectile_data_is_saved_and_loaded",
        () -> ProjectileTest::testProjectileDataIsSavedAndLoaded);
    TEST_FUNCTIONS.register(
        "default_projectile_data_is_not_saved",
        () -> ProjectileTest::testDefaultProjectileDataIsNotSaved);
    TEST_FUNCTIONS.register(
        "custom_projectile_attack_spawns_bullet",
        () -> ProjectileTest::testCustomProjectileAttackSpawnsBullet);
    TEST_FUNCTIONS.register(
        "ranged_attack_plays_configured_sound",
        () -> ProjectileTest::testRangedAttackPlaysConfiguredSound);
    TEST_FUNCTIONS.register(
        "ranged_attack_plays_fallback_sound_without_configured_sound",
        () -> ProjectileTest::testRangedAttackPlaysFallbackSoundWithoutConfiguredSound);
    TEST_FUNCTIONS.register(
        "bullet_deals_configured_damage", () -> ProjectileTest::testBulletDealsConfiguredDamage);
    TEST_FUNCTIONS.register(
        "explosion_does_not_destroy_blocks",
        () -> ProjectileTest::testExplosionDoesNotDestroyBlocks);
    TEST_FUNCTIONS.register(
        "every_projectile_type_spawns_matching_entity",
        () -> ProjectileTest::testEveryProjectileTypeSpawnsMatchingEntity);
    TEST_FUNCTIONS.register(
        "every_projectile_type_deals_configured_damage",
        () -> ProjectileTest::testEveryProjectileTypeDealsConfiguredDamage);
    TEST_FUNCTIONS.register(
        "projectile_item_is_resolved", () -> ProjectileTest::testProjectileItemIsResolved);
    TEST_FUNCTIONS.register(
        "every_projectile_type_is_removed_on_block_hit",
        () -> ProjectileTest::testEveryProjectileTypeIsRemovedOnBlockHit);
    TEST_FUNCTIONS.register(
        "every_projectile_type_is_removed_after_maximum_lifetime",
        () -> ProjectileTest::testEveryProjectileTypeIsRemovedAfterMaximumLifetime);
    TEST_FUNCTIONS.register(
        "n_p_c_projectiles_cannot_be_picked_up",
        () -> ProjectileTest::testNPCProjectilesCannotBePickedUp);
    TEST_FUNCTIONS.register(
        "shot_count_fires_every_projectile",
        () -> ProjectileTest::testShotCountFiresEveryProjectile);
    TEST_FUNCTIONS.register(
        "knockback_pushes_target_further", () -> ProjectileTest::testKnockbackPushesTargetFurther);
    TEST_FUNCTIONS.register("hit_effect_is_applied", () -> ProjectileTest::testHitEffectIsApplied);
    TEST_FUNCTIONS.register(
        "projectile_command_changes_settings",
        () -> ProjectileTest::testProjectileCommandChangesSettings);
    TEST_FUNCTIONS.register(
        "projectile_command_rejects_invalid_values",
        () -> ProjectileTest::testProjectileCommandRejectsInvalidValues);
    TEST_FUNCTIONS.register(
        "projectile_command_caps_explosion_power",
        () -> ProjectileTest::testProjectileCommandCapsExplosionPower);
    TEST_FUNCTIONS.register(
        "bow_attack_shoots_custom_projectile",
        () -> ProjectileTest::testBowAttackShootsCustomProjectile);
    TEST_FUNCTIONS.register(
        "bow_attack_keeps_arrow_without_custom_projectile",
        () -> ProjectileTest::testBowAttackKeepsArrowWithoutCustomProjectile);
    TEST_FUNCTIONS.register(
        "crossbow_attack_shoots_custom_projectile",
        () -> ProjectileTest::testCrossbowAttackShootsCustomProjectile);
    TEST_FUNCTIONS.register(
        "projectile_attack_needs_no_weapon",
        () -> ProjectileTest::testProjectileAttackNeedsNoWeapon);
    TEST_FUNCTIONS.register(
        "projectile_attack_objective_creates_goal",
        () -> ProjectileTest::testProjectileAttackObjectiveCreatesGoal);
    TEST_FUNCTIONS.register(
        "crossbow_attack_keeps_arrow_without_custom_projectile",
        () -> ProjectileTest::testCrossbowAttackKeepsArrowWithoutCustomProjectile);
    TEST_FUNCTIONS.register(
        "projectile_attack_objective_hits_enemy",
        () -> ProjectileTest::testProjectileAttackObjectiveHitsEnemy);
    TEST_FUNCTIONS.register(
        "bow_attack_objective_hits_enemy_with_custom_projectile",
        () -> ProjectileTest::testBowAttackObjectiveHitsEnemyWithCustomProjectile);
    TEST_FUNCTIONS.register(
        "crossbow_attack_objective_hits_enemy_with_custom_projectile",
        () -> ProjectileTest::testCrossbowAttackObjectiveHitsEnemyWithCustomProjectile);
    TEST_FUNCTIONS.register(
        "melee_and_bow_attack_objectives_shoot_when_holding_bow",
        () -> ProjectileTest::testMeleeAndBowAttackObjectivesShootWhenHoldingBow);
    TEST_FUNCTIONS.register(
        "melee_attack_yields_only_to_matching_ranged_weapon",
        () -> ProjectileTest::testMeleeAttackYieldsOnlyToMatchingRangedWeapon);

    TEST_FUNCTIONS.register(
        "set_custom_skin_command_keeps_layers",
        () -> SkinTest::testSetCustomSkinCommandKeepsLayers);
    TEST_FUNCTIONS.register(
        "set_skin_action_changes_skin", () -> SkinTest::testSetSkinActionChangesSkin);
    TEST_FUNCTIONS.register(
        "server_skin_is_recompressed_and_selectable",
        () -> SkinTest::testServerSkinIsRecompressedAndSelectable);

    TEST_FUNCTIONS.register(
        "smart_attack_picks_weapon_for_target",
        () -> SmartAttackTest::testSmartAttackPicksWeaponForTarget);
    TEST_FUNCTIONS.register(
        "smart_attack_combinations", () -> SmartAttackTest::testSmartAttackCombinations);
    TEST_FUNCTIONS.register(
        "smart_attack_follows_flying_animal",
        () -> SmartAttackTest::testSmartAttackFollowsFlyingAnimal);
    TEST_FUNCTIONS.register(
        "smart_attack_ignores_player_slots",
        () -> SmartAttackTest::testSmartAttackIgnoresPlayerSlots);
    TEST_FUNCTIONS.register(
        "smart_attack_restores_main_hand_after_fight",
        () -> SmartAttackTest::testSmartAttackRestoresMainHandAfterFight);
    TEST_FUNCTIONS.register(
        "attack_types_without_smart_attack_stay_unchanged",
        () -> SmartAttackTest::testAttackTypesWithoutSmartAttackStayUnchanged);
    TEST_FUNCTIONS.register(
        "smart_attack_command_needs_attack_type",
        () -> SmartAttackTest::testSmartAttackCommandNeedsAttackType);

    TEST_FUNCTIONS.register(
        "entity_type_tags_contain_expected_entries",
        () -> EntityTypeTagTest::testEntityTypeTagsContainExpectedEntries);
  }

  public ModGameTests(FMLJavaModLoadingContext context) {
    TEST_FUNCTIONS.register(context.getModBusGroup());
  }
}
