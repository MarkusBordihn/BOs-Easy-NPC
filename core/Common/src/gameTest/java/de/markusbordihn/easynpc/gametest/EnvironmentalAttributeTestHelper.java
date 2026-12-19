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

import de.markusbordihn.easynpc.data.attribute.EntityAttributes;
import de.markusbordihn.easynpc.data.attribute.EnvironmentalAttributeType;
import de.markusbordihn.easynpc.data.attribute.EnvironmentalAttributes;
import de.markusbordihn.easynpc.data.attribute.NavigationType;
import de.markusbordihn.easynpc.entity.easynpc.EasyNPC;
import de.markusbordihn.easynpc.entity.easynpc.ai.goal.FollowLivingEntityGoal;
import de.markusbordihn.easynpc.handler.AttributeHandler;
import java.util.DoubleSummaryStatistics;
import net.minecraft.core.BlockPos;
import net.minecraft.core.SectionPos;
import net.minecraft.gametest.framework.GameTestHelper;
import net.minecraft.nbt.CompoundTag;
import net.minecraft.world.entity.EntityType;
import net.minecraft.world.entity.EntityTypes;
import net.minecraft.world.entity.Mob;
import net.minecraft.world.entity.monster.zombie.Zombie;
import net.minecraft.world.level.block.Block;
import net.minecraft.world.level.block.Blocks;
import net.minecraft.world.level.pathfinder.Path;
import net.minecraft.world.phys.Vec3;

public class EnvironmentalAttributeTestHelper {

  private static final String VANILLA_NO_GRAVITY_TAG = "NoGravity";
  private static final BlockPos POND_FLOOR = new BlockPos(1, 0, 1);
  private static final int POND_DEPTH = 2;
  private static final int NPC_HEIGHT = 2;
  private static final Vec3 POND_FLOOR_POSITION = new Vec3(1.5, 1, 1.5);
  private static final Vec3 ABOVE_FLOAT_LEVEL_POSITION = new Vec3(1.5, POND_DEPTH + 0.7, 1.5);
  private static final double MAX_FLOAT_LEVEL = POND_DEPTH - 0.2D;
  private static final Vec3 SHORE_POSITION = new Vec3(2.5, POND_DEPTH + 1, 1.5);
  private static final int WIDE_POND_SIZE = 6;
  private static final int WIDE_POND_FLOOR_HEIGHT = 30;
  private static final Vec3 WIDE_POND_START_POSITION =
      new Vec3(4.5, WIDE_POND_FLOOR_HEIGHT + 1, 4.5);
  private static final Vec3 FOLLOW_TARGET_POSITION =
      new Vec3(-0.5, WIDE_POND_FLOOR_HEIGHT + POND_DEPTH + 1, -0.5);
  private static final int LILY_PAD_ROW_X = 2;
  private static final Vec3 BEHIND_LILY_PADS_POSITION =
      new Vec3(0.5, WIDE_POND_FLOOR_HEIGHT + 1, 2.5);
  private static final int SWIM_AGAINST_LILY_PADS_TICKS = 200;
  private static final float FOLLOW_STOP_DISTANCE = 0.5F;
  private static final double MAX_DISTANCE_TO_SHORE_TARGET = 2.5D;
  private static final int RISE_TICKS = 40;
  private static final int FLOAT_TICKS = 50;
  private static final double MAX_FLOAT_DEPTH = 0.75D;
  private static final double MIN_SWIM_DEPTH = 1.2D;
  private static final double MAX_SWIM_DEPTH = 1.7D;
  private static final double MAX_FLOAT_MOVEMENT = 0.1D;

  private EnvironmentalAttributeTestHelper() {}

  public static void assertNoGravityIsAppliedOnPresetImport(
      GameTestHelper helper, EntityType<?> entityType) {
    EasyNPC<?> easyNPC = GameTestHelpers.mockEasyNPC(helper, entityType, new Vec3(2, 2, 2));

    importPresetWithNoGravity(easyNPC, true);
    EnvironmentalAttributes environmentalAttributes =
        easyNPC.getEasyNPCAttributeData().getEntityAttributes().getEnvironmentalAttributes();
    GameTestHelpers.assertTrue(
        helper,
        "Imported no gravity attribute must be stored on the NPC",
        environmentalAttributes.noGravity());
    GameTestHelpers.assertTrue(
        helper,
        "Imported no gravity attribute must disable the gravity of the NPC",
        easyNPC.getEntity().isNoGravity());
  }

  public static void assertNoGravityIsClearedOnPresetImport(
      GameTestHelper helper, EntityType<?> entityType) {
    EasyNPC<?> easyNPC = GameTestHelpers.mockEasyNPC(helper, entityType, new Vec3(2, 2, 2));
    AttributeHandler.setEnvironmentalAttribute(
        easyNPC, EnvironmentalAttributeType.NO_GRAVITY, true);

    importPresetWithNoGravity(easyNPC, false);
    GameTestHelpers.assertTrue(
        helper,
        "Imported preset without no gravity must restore the gravity of the NPC",
        !easyNPC.getEntity().isNoGravity());
  }

  public static void assertNPCFloatsCalmlyAtTheSurface(
      GameTestHelper helper,
      EntityType<?> entityType,
      NavigationType navigationType,
      boolean canFloat) {
    Mob mob = spawnInPond(helper, entityType, navigationType, canFloat);
    double pondFloorY = mob.getY();
    boolean isSwimming = navigationType == NavigationType.AQUATIC;
    double minHeight = POND_DEPTH - (isSwimming ? MAX_SWIM_DEPTH : MAX_FLOAT_DEPTH);
    double maxHeight = POND_DEPTH - (isSwimming ? MIN_SWIM_DEPTH : 0.0D);
    DoubleSummaryStatistics heights = new DoubleSummaryStatistics();
    helper
        .startSequence()
        .thenIdle(RISE_TICKS)
        .thenExecuteFor(FLOAT_TICKS, () -> heights.accept(mob.getY() - pondFloorY))
        .thenExecute(
            () -> {
              GameTestHelpers.assertTrue(
                  helper,
                  "The NPC must float at the surface, but its height was " + heights,
                  heights.getMin() > minHeight && heights.getMax() < maxHeight);
              GameTestHelpers.assertTrue(
                  helper,
                  "The NPC must not bounce at the surface, but its height was " + heights,
                  heights.getMax() - heights.getMin() <= MAX_FLOAT_MOVEMENT);
            })
        .thenSucceed();
  }

  public static void assertFloatingNPCReachesTheShore(
      GameTestHelper helper, EntityType<?> entityType, boolean canFloat) {
    Mob mob = spawnInPond(helper, entityType, NavigationType.GROUND, canFloat);
    Vec3 shorePosition = helper.absoluteVec(SHORE_POSITION);
    helper.onEachTick(
        () ->
            mob.getMoveControl()
                .setWantedPosition(shorePosition.x, shorePosition.y, shorePosition.z, 1.0D));
    helper.succeedWhen(
        () ->
            GameTestHelpers.assertTrue(
                helper,
                "The NPC must climb out of the water, but is at " + mob.position(),
                mob.onGround() && mob.getY() >= shorePosition.y));
  }

  public static void assertAquaticNPCAboveFloatLevelSinksAndFindsPath(
      GameTestHelper helper, EntityType<?> entityType) {
    Mob mob = spawnInPond(helper, entityType, NavigationType.AQUATIC, true);
    mob.setPos(helper.absoluteVec(ABOVE_FLOAT_LEVEL_POSITION));
    double maxFloatLevel = helper.absoluteVec(Vec3.ZERO).y + MAX_FLOAT_LEVEL;
    helper
        .startSequence()
        .thenWaitUntil(
            () -> GameTestHelpers.assertTrue(helper, "The NPC must be in water", mob.isInWater()))
        .thenExecute(
            () -> {
              Path path =
                  mob.getNavigation().createPath(helper.absolutePos(POND_FLOOR.above()), 0);
              GameTestHelpers.assertTrue(
                  helper,
                  "The NPC must find a path into the water from " + mob.position(),
                  path != null && path.canReach());
            })
        .thenIdle(FLOAT_TICKS)
        .thenExecute(
            () ->
                GameTestHelpers.assertTrue(
                    helper,
                    "The NPC must sink to the surface, but is at " + mob.position(),
                    mob.isInWater() && mob.getY() <= maxFloatLevel))
        .thenSucceed();
  }

  public static void assertFloatingAquaticNPCFollowsThroughWater(
      GameTestHelper helper, EntityType<?> entityType) {
    EasyNPC<?> easyNPC = spawnFloatingAquaticNPCInWidePond(helper, entityType);
    Mob mob = easyNPC.getMob();
    Zombie target =
        helper.spawnWithNoFreeWill(EntityTypes.ZOMBIE, BlockPos.containing(POND_FLOOR_POSITION));
    target.setNoGravity(true);
    target.setPos(helper.absoluteVec(FOLLOW_TARGET_POSITION));
    easyNPC
        .getEntityGoalSelector()
        .addGoal(
            1,
            new FollowLivingEntityGoal(
                easyNPC, target, 1.0D, FOLLOW_STOP_DISTANCE, 0.0F, 0.0F, Vec3.ZERO, false));

    helper
        .startSequence()
        .thenWaitUntil(
            () ->
                GameTestHelpers.assertTrue(
                    helper,
                    "The NPC must swim to the shore near its target, but is at " + mob.position(),
                    mob.position().subtract(target.position()).horizontalDistance()
                        <= MAX_DISTANCE_TO_SHORE_TARGET))
        .thenExecuteFor(
            FLOAT_TICKS,
            () ->
                GameTestHelpers.assertTrue(
                    helper,
                    "The NPC must stay in the water, but is at " + mob.position(),
                    mob.isInWater()))
        .thenSucceed();
  }

  private static EasyNPC<?> spawnFloatingAquaticNPCInWidePond(
      GameTestHelper helper, EntityType<?> entityType) {
    buildWidePondRoom(helper);
    EasyNPC<?> easyNPC = GameTestHelpers.mockEasyNPC(helper, entityType, POND_FLOOR_POSITION);
    easyNPC.getMob().setPos(helper.absoluteVec(WIDE_POND_START_POSITION));
    AttributeHandler.setEnvironmentalAttribute(easyNPC, EnvironmentalAttributeType.CAN_FLOAT, true);
    AttributeHandler.setNavigationType(easyNPC, NavigationType.AQUATIC);
    return easyNPC;
  }

  private static void buildWidePondRoom(GameTestHelper helper) {
    int roofHeight = POND_DEPTH + NPC_HEIGHT + 1;
    for (int x = -2; x <= WIDE_POND_SIZE + 1; x++) {
      for (int z = -2; z <= WIDE_POND_SIZE + 1; z++) {
        boolean isWall = isOutsideWidePond(x, z, 1);
        boolean isShore = isOutsideWidePond(x, z, 0);
        BlockPos floorPosition = new BlockPos(x, WIDE_POND_FLOOR_HEIGHT, z);
        forceLoadChunk(helper, floorPosition);
        helper.setBlock(floorPosition, Blocks.STONE);
        for (int height = 1; height <= roofHeight; height++) {
          Block block = Blocks.AIR;
          if (isWall || height == roofHeight) {
            block = Blocks.GLASS;
          } else if (height <= POND_DEPTH) {
            block = isShore ? Blocks.STONE : Blocks.WATER;
          }
          helper.setBlock(floorPosition.above(height), block);
        }
      }
    }
  }

  public static void assertFloatingAquaticNPCStaysOffLilyPads(
      GameTestHelper helper, EntityType<?> entityType) {
    Mob mob = spawnFloatingAquaticNPCInWidePond(helper, entityType).getMob();
    for (int z = 0; z < WIDE_POND_SIZE; z++) {
      helper.setBlock(
          new BlockPos(LILY_PAD_ROW_X, WIDE_POND_FLOOR_HEIGHT + POND_DEPTH + 1, z),
          Blocks.LILY_PAD);
    }

    Vec3 positionBehindLilyPads = helper.absoluteVec(BEHIND_LILY_PADS_POSITION);
    helper
        .startSequence()
        .thenWaitUntil(
            () -> GameTestHelpers.assertTrue(helper, "The NPC must be in water", mob.isInWater()))
        .thenIdle(RISE_TICKS)
        .thenExecuteFor(
            SWIM_AGAINST_LILY_PADS_TICKS,
            () -> {
              if (mob.getNavigation().isDone()) {
                mob.getNavigation()
                    .moveTo(
                        positionBehindLilyPads.x,
                        positionBehindLilyPads.y,
                        positionBehindLilyPads.z,
                        1.0D);
              }
              GameTestHelpers.assertTrue(
                  helper,
                  "The NPC must not climb onto the lily pads, but is at " + mob.position(),
                  mob.isInWater());
            })
        .thenSucceed();
  }

  // Minecraft only keeps the chunks of the 3x3x3 test structure ticking.
  private static void forceLoadChunk(GameTestHelper helper, BlockPos relativePosition) {
    BlockPos blockPos = helper.absolutePos(relativePosition);
    helper
        .getLevel()
        .setChunkForced(
            SectionPos.blockToSectionCoord(blockPos.getX()),
            SectionPos.blockToSectionCoord(blockPos.getZ()),
            true);
  }

  private static boolean isOutsideWidePond(int x, int z, int margin) {
    return x < -margin
        || z < -margin
        || x >= WIDE_POND_SIZE + margin
        || z >= WIDE_POND_SIZE + margin;
  }

  private static void clearSpaceAbove(GameTestHelper helper, BlockPos blockPos) {
    for (int height = 1; height <= NPC_HEIGHT; height++) {
      helper.setBlock(blockPos.above(height), Blocks.AIR);
    }
  }

  private static Mob spawnInPond(
      GameTestHelper helper,
      EntityType<?> entityType,
      NavigationType navigationType,
      boolean canFloat) {
    helper.setBlock(POND_FLOOR, Blocks.STONE);
    for (int height = 1; height <= POND_DEPTH; height++) {
      helper.setBlock(POND_FLOOR.east().above(height), Blocks.STONE);
      helper.setBlock(POND_FLOOR.west().above(height), Blocks.GLASS);
      helper.setBlock(POND_FLOOR.north().above(height), Blocks.GLASS);
      helper.setBlock(POND_FLOOR.south().above(height), Blocks.GLASS);
    }
    for (int height = 1; height <= POND_DEPTH; height++) {
      helper.setBlock(POND_FLOOR.above(height), Blocks.WATER);
    }
    // Minecraft 1.21 and newer close the test area with a barrier ceiling.
    clearSpaceAbove(helper, POND_FLOOR.above(POND_DEPTH));
    clearSpaceAbove(helper, POND_FLOOR.east().above(POND_DEPTH));

    EasyNPC<?> easyNPC = GameTestHelpers.mockEasyNPC(helper, entityType, POND_FLOOR_POSITION);
    AttributeHandler.setEnvironmentalAttribute(
        easyNPC, EnvironmentalAttributeType.CAN_FLOAT, canFloat);
    AttributeHandler.setNavigationType(easyNPC, navigationType);
    return easyNPC.getMob();
  }

  private static void importPresetWithNoGravity(EasyNPC<?> easyNPC, boolean noGravity) {
    CompoundTag presetTag = easyNPC.getEasyNPCPresetData().serializePresetData();

    // Presets without the vanilla flag must still be resolved over the stored attribute.
    presetTag.remove(VANILLA_NO_GRAVITY_TAG);
    CompoundTag entityAttributeTag =
        presetTag.getCompoundOrEmpty(EntityAttributes.ENTITY_ATTRIBUTE_TAG);
    entityAttributeTag.putBoolean(EnvironmentalAttributes.NO_GRAVITY_TAG, noGravity);
    presetTag.put(EntityAttributes.ENTITY_ATTRIBUTE_TAG, entityAttributeTag);

    easyNPC.getEasyNPCPresetData().importPresetData(presetTag);
  }
}
