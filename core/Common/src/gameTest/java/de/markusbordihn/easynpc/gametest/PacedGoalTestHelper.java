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

import de.markusbordihn.easynpc.data.objective.ObjectiveDataEntry;
import de.markusbordihn.easynpc.data.objective.ObjectiveType;
import de.markusbordihn.easynpc.data.objective.ObjectiveUtils;
import de.markusbordihn.easynpc.entity.easynpc.EasyNPC;
import de.markusbordihn.easynpc.entity.easynpc.ai.goal.CustomLookAtPlayerGoal;
import de.markusbordihn.easynpc.entity.easynpc.ai.goal.CustomMoveThroughVillageGoal;
import de.markusbordihn.easynpc.entity.easynpc.ai.goal.NearPlayerGoal;
import de.markusbordihn.easynpc.entity.easynpc.handlers.BaseTickHandler;
import java.util.EnumMap;
import java.util.EnumSet;
import java.util.List;
import java.util.Map;
import java.util.Set;
import java.util.concurrent.atomic.AtomicInteger;
import net.minecraft.core.BlockPos;
import net.minecraft.gametest.framework.GameTestHelper;
import net.minecraft.server.level.ServerPlayer;
import net.minecraft.world.entity.EntityType;
import net.minecraft.world.entity.EntityTypes;
import net.minecraft.world.entity.Mob;
import net.minecraft.world.entity.PathfinderMob;
import net.minecraft.world.entity.ai.goal.Goal;
import net.minecraft.world.entity.monster.zombie.Zombie;
import net.minecraft.world.level.block.Blocks;
import net.minecraft.world.phys.Vec3;

public class PacedGoalTestHelper {

  private static final Vec3 NPC_POSITION = new Vec3(1, 2, 1);
  private static final Vec3 NEARBY_PLAYER_POSITION = new Vec3(1, 2, 2);
  private static final BlockPos GROUND_POSITION = new BlockPos(1, 1, 1);
  private static final Vec3 LOOKING_NPC_POSITION = new Vec3(1, 1, 1);
  private static final BlockPos ZOMBIE_POSITION = new BlockPos(2, 1, 1);
  private static final List<BlockPos> WORKSTATION_POSITIONS =
      List.of(new BlockPos(0, 1, 0), new BlockPos(2, 1, 2));
  private static final int MAX_START_ATTEMPTS = 10_000;
  private static final double DISTANT_PLAYER_BLOCKS = 48.0D;
  private static final int IDLE_TICKS_BLOCKING_STROLL = 100;
  private static final Set<ObjectiveType> NEAR_PLAYER_OBJECTIVES =
      EnumSet.of(
          ObjectiveType.RANDOM_STROLL,
          ObjectiveType.WATER_AVOIDING_RANDOM_STROLL,
          ObjectiveType.MOVE_THROUGH_VILLAGE,
          ObjectiveType.RANDOM_STROLL_AROUND_HOME,
          ObjectiveType.RANDOM_STROLL_IN_VILLAGE);

  private PacedGoalTestHelper() {}

  public static void assertNearPlayerGoalWaitsForPlayer(
      GameTestHelper helper, EntityType<?> entityType) {
    Mob mob = GameTestHelpers.mockEasyNPC(helper, entityType, NPC_POSITION).getMob();
    AtomicInteger searches = new AtomicInteger();
    NearPlayerGoal nearPlayerGoal =
        new NearPlayerGoal(
            new Goal() {
              @Override
              public boolean canUse() {
                searches.incrementAndGet();
                return true;
              }
            },
            mob);

    GameTestHelpers.assertTrue(
        helper, "The goal starts without a player in range", !nearPlayerGoal.canUse());
    GameTestHelpers.assertEquals(helper, "The goal searches without a player", 0, searches.get());

    ServerPlayer player =
        GameTestHelpers.mockServerPlayer(helper, NEARBY_PLAYER_POSITION, "test-goal-player");
    mob.tickCount += NearPlayerGoal.PLAYER_CHECK_INTERVAL_TICKS;
    GameTestHelpers.assertTrue(
        helper, "The goal does not start with a player in range", nearPlayerGoal.canUse());

    player.setPos(mob.position().add(NearPlayerGoal.PLAYER_RANGE + 1, 0, 0));
    GameTestHelpers.assertTrue(
        helper, "A running goal stops when the player leaves", nearPlayerGoal.canContinueToUse());
    GameTestHelpers.assertTrue(
        helper, "The goal starts again after the player left", !nearPlayerGoal.canUse());
  }

  public static void assertLookAtMobGoalWaitsAfterFailedSearch(
      GameTestHelper helper, EntityType<?> entityType) {
    EasyNPC<?> easyNPC = GameTestHelpers.mockEasyNPC(helper, entityType, LOOKING_NPC_POSITION);
    Mob mob = easyNPC.getMob();
    CustomLookAtPlayerGoal<?> lookAtMobGoal =
        new CustomLookAtPlayerGoal<>(
            easyNPC, Zombie.class, ObjectiveDataEntry.DEFAULT_LOOK_DISTANCE, 1.0F);
    GameTestHelpers.mockServerPlayer(helper, NEARBY_PLAYER_POSITION, "test-goal-player");

    GameTestHelpers.assertTrue(
        helper, "The look goal starts without a mob", !lookAtMobGoal.canUse());

    helper.spawnWithNoFreeWill(EntityTypes.ZOMBIE, ZOMBIE_POSITION);
    mob.tickCount += CustomLookAtPlayerGoal.FAILED_ENTITY_SEARCH_COOLDOWN_TICKS - 1;
    GameTestHelpers.assertTrue(
        helper, "The look goal searches before its cooldown ended", !lookAtMobGoal.canUse());

    mob.tickCount++;
    GameTestHelpers.assertTrue(
        helper, "The look goal misses the mob after its cooldown", lookAtMobGoal.canUse());
  }

  public static void assertMoveThroughVillageGoalPausesAfterWalk(
      GameTestHelper helper, EntityType<?> entityType) {
    PathfinderMob mob = spawnInVillage(helper, entityType).getPathfinderMob();
    CustomMoveThroughVillageGoal moveThroughVillageGoal =
        new CustomMoveThroughVillageGoal(mob, 1.0D, false, 0, () -> false);

    GameTestHelpers.assertTrue(
        helper,
        "The goal finds no way through the village",
        starts(mob, moveThroughVillageGoal));
    moveThroughVillageGoal.start();
    moveThroughVillageGoal.stop();

    int pauseEndTick = mob.tickCount + CustomMoveThroughVillageGoal.MIN_PAUSE_TICKS;
    while (mob.tickCount < pauseEndTick) {
      GameTestHelpers.assertTrue(
          helper, "The goal starts again during its pause", !moveThroughVillageGoal.canUse());
      mob.tickCount++;
    }

    GameTestHelpers.assertTrue(
        helper,
        "The goal never starts again after its pause",
        starts(mob, moveThroughVillageGoal));
  }

  public static void assertStrollObjectivesWaitForPlayer(
      GameTestHelper helper, EntityType<?> entityType) {
    EasyNPC<?> easyNPC = spawnInVillage(helper, entityType);
    Mob mob = easyNPC.getMob();
    easyNPC.getEasyNPCNavigationData().setNPCHomePosition(mob.blockPosition());

    Map<ObjectiveType, Goal> goals = new EnumMap<>(ObjectiveType.class);
    for (ObjectiveType objectiveType : NEAR_PLAYER_OBJECTIVES) {
      goals.put(
          objectiveType,
          ObjectiveUtils.createObjectiveGoal(new ObjectiveDataEntry(objectiveType), easyNPC));
    }
    GameTestHelpers.assertEquals(
        helper,
        "Goal of " + ObjectiveType.MOVE_THROUGH_VILLAGE,
        CustomMoveThroughVillageGoal.class.getSimpleName(),
        goals.get(ObjectiveType.MOVE_THROUGH_VILLAGE).toString());

    goals.forEach(
        (objectiveType, goal) ->
            GameTestHelpers.assertTrue(
                helper, objectiveType + " starts without a player in range", !starts(mob, goal)));

    GameTestHelpers.mockServerPlayer(helper, NEARBY_PLAYER_POSITION, "test-goal-player");
    goals.forEach(
        (objectiveType, goal) ->
            GameTestHelpers.assertTrue(
                helper, objectiveType + " never starts with a player in range", starts(mob, goal)));
  }

  public static void assertStrollStartsWithDistantPlayer(
      GameTestHelper helper, EntityType<?> entityType) {
    EasyNPC<?> easyNPC = spawnInVillage(helper, entityType);
    Mob mob = easyNPC.getMob();
    Goal strollGoal =
        ObjectiveUtils.createObjectiveGoal(
            new ObjectiveDataEntry(ObjectiveType.WATER_AVOIDING_RANDOM_STROLL), easyNPC);
    ServerPlayer player =
        GameTestHelpers.mockServerPlayer(helper, NEARBY_PLAYER_POSITION, "test-goal-player");
    player.setPos(mob.position().add(DISTANT_PLAYER_BLOCKS, 0, 0));

    mob.setNoActionTime(IDLE_TICKS_BLOCKING_STROLL);
    for (int i = 0; i < 2 * BaseTickHandler.BASE_TICK; i++) {
      ((BaseTickHandler<?>) easyNPC).handleBaseTick();
    }

    GameTestHelpers.assertTrue(
        helper, "The stroll never starts with a distant player", starts(mob, strollGoal));
  }

  private static boolean starts(Mob mob, Goal goal) {
    for (int i = 0; i < MAX_START_ATTEMPTS; i++) {
      if (goal.canUse()) {
        return true;
      }
      mob.tickCount += CustomMoveThroughVillageGoal.MAX_FAILED_SEARCH_PAUSE_TICKS;
    }
    return false;
  }

  private static EasyNPC<?> spawnInVillage(GameTestHelper helper, EntityType<?> entityType) {
    helper.setBlock(GROUND_POSITION, Blocks.STONE);
    for (BlockPos workstationPosition : WORKSTATION_POSITIONS) {
      helper.setBlock(workstationPosition, Blocks.COMPOSTER);
      helper
          .getLevel()
          .getPoiManager()
          .take(
              poiType -> true,
              (poiType, blockPos) -> true,
              helper.absolutePos(workstationPosition),
              1);
    }

    EasyNPC<?> easyNPC = GameTestHelpers.mockEasyNPC(helper, entityType, NPC_POSITION);
    easyNPC.getMob().setOnGround(true);
    return easyNPC;
  }
}
