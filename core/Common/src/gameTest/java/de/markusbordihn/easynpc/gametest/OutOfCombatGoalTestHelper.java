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

import de.markusbordihn.easynpc.data.attribute.MovementAttributeType;
import de.markusbordihn.easynpc.data.attribute.NavigationType;
import de.markusbordihn.easynpc.data.objective.ObjectiveDataEntry;
import de.markusbordihn.easynpc.data.objective.ObjectiveType;
import de.markusbordihn.easynpc.data.objective.ObjectiveUtils;
import de.markusbordihn.easynpc.entity.easynpc.EasyNPC;
import de.markusbordihn.easynpc.entity.easynpc.ai.control.EasyNPCWalkingMoveControl;
import de.markusbordihn.easynpc.entity.easynpc.ai.control.JumpEasyNPCMoveControl;
import de.markusbordihn.easynpc.entity.easynpc.ai.goal.FollowLivingEntityGoal;
import de.markusbordihn.easynpc.entity.easynpc.ai.goal.LookAtAttackTargetGoal;
import de.markusbordihn.easynpc.entity.easynpc.ai.goal.MoveBackToHomeGoal;
import de.markusbordihn.easynpc.entity.easynpc.ai.goal.MoveToPositionGoal;
import de.markusbordihn.easynpc.entity.easynpc.ai.goal.OutOfCombatGoal;
import de.markusbordihn.easynpc.handler.AttributeHandler;
import de.markusbordihn.easynpc.handler.ObjectiveHandler;
import java.util.EnumSet;
import java.util.List;
import java.util.Set;
import java.util.concurrent.atomic.AtomicReference;
import net.minecraft.core.BlockPos;
import net.minecraft.gametest.framework.GameTestHelper;
import net.minecraft.util.Mth;
import net.minecraft.world.entity.EntityType;
import net.minecraft.world.entity.EntityTypes;
import net.minecraft.world.entity.LivingEntity;
import net.minecraft.world.entity.Mob;
import net.minecraft.world.entity.ai.attributes.Attributes;
import net.minecraft.world.entity.ai.control.MoveControl;
import net.minecraft.world.entity.ai.goal.Goal;
import net.minecraft.world.entity.ai.goal.WrappedGoal;
import net.minecraft.world.entity.monster.zombie.Zombie;
import net.minecraft.world.level.block.Blocks;
import net.minecraft.world.phys.Vec3;

public class OutOfCombatGoalTestHelper {

  private static final Vec3 NPC_POSITION = new Vec3(1, 2, 1);
  private static final BlockPos ZOMBIE_POSITION = new BlockPos(2, 2, 1);
  private static final double WANTED_POSITION_DISTANCE = 5.0D;
  private static final int STEERING_TICKS = 20;
  private static final float EAST_FACING_Y_ROT = -90.0F;
  private static final float LOOK_Y_HEAD_ROT = 45.0F;
  private static final float ROTATION_TOLERANCE_DEGREES = 1.0F;
  private static final int LOOK_AT_TARGET_TICKS = 20;
  private static final int HOME_DISTANCE = 20;
  private static final int GOAL_SELECTOR_CHECK_INTERVAL = 2;
  private static final int OTHER_GOAL_ACTIVE_TICKS = 100;
  private static final Vec3 FOLLOWER_POSITION = new Vec3(0.5, 1, 0.5);
  private static final float FOLLOW_STOP_DISTANCE = 0.5F;
  private static final double UNREACHABLE_TARGET_DISTANCE = 3.5D;
  private static final int LANE_LENGTH = 4;
  private static final int LANE_HEIGHT = 4;
  private static final BlockPos STEP_POSITION = new BlockPos(1, 1, 1);
  private static final Vec3 BEHIND_STEP_POSITION = new Vec3(0.5, 1, 1.5);
  private static final Vec3 BEYOND_STEP_POSITION = new Vec3(3.7, 1, 1.5);
  private static final Vec3 OUTSIDE_RESUME_DISTANCE_POSITION = new Vec3(5.5, 1, 1.5);
  private static final double HOVER_HEIGHT = 5.0D;
  private static final int TICKS_FOR_A_RIGHT_ANGLE_TURN = 3;
  private static final float TURNING_SPEED_FACTOR_LIMIT = 0.75F;
  private static final float SPEED_TOLERANCE = 1.0E-4F;

  private static final Set<ObjectiveType> OUT_OF_COMBAT_OBJECTIVES =
      EnumSet.of(
          ObjectiveType.MOVE_BACK_TO_HOME,
          ObjectiveType.RANDOM_STROLL,
          ObjectiveType.WATER_AVOIDING_RANDOM_STROLL,
          ObjectiveType.RANDOM_STROLL_AROUND_HOME,
          ObjectiveType.LOOK_AT_PLAYER,
          ObjectiveType.LOOK_RANDOM_AROUND,
          ObjectiveType.LOOK_AT_RESET);

  private static final Set<ObjectiveType> COMBAT_OBJECTIVES =
      EnumSet.of(ObjectiveType.MELEE_ATTACK, ObjectiveType.BOW_ATTACK, ObjectiveType.PANIC);

  private OutOfCombatGoalTestHelper() {}

  public static void assertMoveBackToHomeGoalWaitsForIdleTime(
      GameTestHelper helper, EntityType<?> entityType) {
    EasyNPC<?> easyNPC = GameTestHelpers.mockEasyNPC(helper, entityType, NPC_POSITION);
    Mob mob = easyNPC.getMob();
    easyNPC
        .getEasyNPCNavigationData()
        .setNPCHomePosition(
            helper.absolutePos(BlockPos.containing(NPC_POSITION)).east(HOME_DISTANCE));
    MoveBackToHomeGoal<?> moveBackToHomeGoal = new MoveBackToHomeGoal<>(easyNPC, 1.0D, 1.0F);

    mob.tickCount += OTHER_GOAL_ACTIVE_TICKS;
    GameTestHelpers.assertTrue(
        helper,
        "The goal starts before the NPC was idle long enough",
        !checkGoalWhileIdle(mob, moveBackToHomeGoal));
    mob.tickCount += GOAL_SELECTOR_CHECK_INTERVAL;
    GameTestHelpers.assertTrue(
        helper,
        "The goal does not start after the NPC was idle long enough",
        moveBackToHomeGoal.canUse());

    moveBackToHomeGoal.stop();
    GameTestHelpers.assertTrue(
        helper,
        "The goal starts again before the NPC was idle long enough after stopping",
        !checkGoalWhileIdle(mob, moveBackToHomeGoal));

    mob.tickCount += OTHER_GOAL_ACTIVE_TICKS;
    GameTestHelpers.assertTrue(
        helper,
        "Time while another goal was active counts as idle time",
        !moveBackToHomeGoal.canUse());
  }

  public static void assertMoveBackToHomeIgnoresHeightOnlyWithHoverHeight(
      GameTestHelper helper, EntityType<?> entityType) {
    EasyNPC<?> easyNPC = GameTestHelpers.mockEasyNPC(helper, entityType, NPC_POSITION);
    Mob mob = easyNPC.getMob();
    AttributeHandler.setNavigationType(easyNPC, NavigationType.FLYING);
    easyNPC
        .getEasyNPCNavigationData()
        .setNPCHomePosition(
            helper.absolutePos(BlockPos.containing(NPC_POSITION)).below((int) HOVER_HEIGHT));

    GameTestHelpers.assertTrue(
        helper,
        "A flying NPC without hover height counts a home far below as reached",
        wantsToReturnHome(mob, new MoveBackToHomeGoal<>(easyNPC, 1.0D, 1.0F)));

    AttributeHandler.setMovementAttribute(
        easyNPC, MovementAttributeType.HOVER_HEIGHT, HOVER_HEIGHT);
    GameTestHelpers.assertTrue(
        helper,
        "A flying NPC hovering above its home keeps returning home",
        !wantsToReturnHome(mob, new MoveBackToHomeGoal<>(easyNPC, 1.0D, 1.0F)));
  }

  private static boolean wantsToReturnHome(Mob mob, Goal moveBackToHomeGoal) {
    mob.tickCount += OTHER_GOAL_ACTIVE_TICKS;
    checkGoalWhileIdle(mob, moveBackToHomeGoal);
    mob.tickCount += GOAL_SELECTOR_CHECK_INTERVAL;
    return moveBackToHomeGoal.canUse();
  }

  private static boolean checkGoalWhileIdle(Mob mob, Goal goal) {
    boolean started = false;
    for (int idleTicks = 0;
        idleTicks < MoveBackToHomeGoal.IDLE_TICKS_BEFORE_RETURN - GOAL_SELECTOR_CHECK_INTERVAL;
        idleTicks += GOAL_SELECTOR_CHECK_INTERVAL) {
      started |= goal.canUse();
      mob.tickCount += GOAL_SELECTOR_CHECK_INTERVAL;
    }
    return started | goal.canUse();
  }

  public static void assertFollowGoalWaitsBetweenStopAndResumeDistance(
      GameTestHelper helper, EntityType<?> entityType) {
    EasyNPC<?> easyNPC = GameTestHelpers.mockEasyNPC(helper, entityType, FOLLOWER_POSITION);
    Mob mob = easyNPC.getMob();
    Zombie zombie =
        helper.spawnWithNoFreeWill(EntityTypes.ZOMBIE, BlockPos.containing(FOLLOWER_POSITION));
    FollowLivingEntityGoal followGoal =
        new FollowLivingEntityGoal(
            easyNPC, zombie, 1.0D, FOLLOW_STOP_DISTANCE, 0.0F, 0.0F, Vec3.ZERO, false);
    float resumeDistance = FOLLOW_STOP_DISTANCE + FollowLivingEntityGoal.RESUME_DISTANCE_MARGIN;
    float waitingDistance = (FOLLOW_STOP_DISTANCE + resumeDistance) / 2;

    zombie.setPos(mob.position().add(waitingDistance, 0.0D, 0.0D));
    GameTestHelpers.assertTrue(
        helper, "The goal does not hold a follower near its target", followGoal.canUse());
    followGoal.start();
    followGoal.tick();
    GameTestHelpers.assertTrue(
        helper,
        "The follower walks although its target is within the resume distance",
        !followGoal.isMovingToTarget());
    GameTestHelpers.assertTrue(
        helper,
        "The follow goal releases the NPC while its target is close",
        followGoal.canContinueToUse());

    zombie.setPos(mob.position().add(resumeDistance, 0.0D, resumeDistance));
    followGoal.tick();
    GameTestHelpers.assertTrue(
        helper,
        "The follower stays behind although its target left the resume distance",
        followGoal.isMovingToTarget());

    zombie.setPos(mob.position().add(FOLLOW_STOP_DISTANCE / 2, 0.0D, 0.0D));
    followGoal.tick();
    GameTestHelpers.assertTrue(
        helper, "The follower walks on within the stop distance", !followGoal.isMovingToTarget());

    zombie.setPos(mob.position().add(waitingDistance, 0.0D, 0.0D));
    followGoal.tick();
    GameTestHelpers.assertTrue(
        helper,
        "The follower restarts right after its target left the stop distance",
        !followGoal.isMovingToTarget());
  }

  public static void assertFollowGoalWaitsWhileTargetIsUnreachable(
      GameTestHelper helper, EntityType<?> entityType) {
    EasyNPC<?> easyNPC = GameTestHelpers.mockEasyNPC(helper, entityType, FOLLOWER_POSITION);
    Mob mob = easyNPC.getMob();
    Zombie zombie =
        helper.spawnWithNoFreeWill(EntityTypes.ZOMBIE, BlockPos.containing(FOLLOWER_POSITION));
    FollowLivingEntityGoal followGoal =
        new FollowLivingEntityGoal(
            easyNPC, zombie, 1.0D, FOLLOW_STOP_DISTANCE, 0.0F, 0.0F, Vec3.ZERO, false);
    Vec3 unreachablePosition = mob.position().add(UNREACHABLE_TARGET_DISTANCE, 0.0D, 0.0D);

    zombie.setPos(unreachablePosition);
    GameTestHelpers.assertTrue(
        helper, "The goal does not hold a follower near its target", followGoal.canUse());
    followGoal.start();
    followGoal.tick();
    GameTestHelpers.assertTrue(
        helper, "The follower does not walk to a distant target", followGoal.isMovingToTarget());

    for (int i = 0; i < FollowLivingEntityGoal.TICKS_WITHOUT_PROGRESS_LIMIT; i++) {
      followGoal.tick();
    }
    GameTestHelpers.assertTrue(
        helper,
        "The follower keeps trying although it does not get closer",
        !followGoal.isMovingToTarget());

    float resumeMargin = FollowLivingEntityGoal.RESUME_DISTANCE_MARGIN;
    zombie.setPos(unreachablePosition.add(0.0D, 0.0D, resumeMargin / 2));
    followGoal.tick();
    GameTestHelpers.assertTrue(
        helper,
        "The follower tries again although its target barely moved",
        !followGoal.isMovingToTarget());

    zombie.setPos(unreachablePosition.add(0.0D, 0.0D, resumeMargin * 2));
    followGoal.tick();
    GameTestHelpers.assertTrue(
        helper,
        "The follower stays behind after its target moved on",
        followGoal.isMovingToTarget());

    for (int i = 0; i < FollowLivingEntityGoal.TICKS_WITHOUT_PROGRESS_LIMIT; i++) {
      followGoal.tick();
    }
    GameTestHelpers.assertTrue(
        helper,
        "The follower keeps trying although it still does not get closer",
        !followGoal.isMovingToTarget());

    for (int i = 0; i < FollowLivingEntityGoal.UNREACHABLE_RETRY_TICKS; i++) {
      if (followGoal.isMovingToTarget()) {
        return;
      }
      followGoal.tick();
    }
    GameTestHelpers.assertTrue(
        helper,
        "The follower never tries again while its target stands still",
        followGoal.isMovingToTarget());
  }

  public static void assertFollowerClimbsStepAfterJumpIsEnabledAgain(
      GameTestHelper helper, EntityType<?> entityType) {
    for (int x = -1; x <= LANE_LENGTH; x++) {
      boolean isWall = x == -1 || x == LANE_LENGTH;
      helper.setBlock(new BlockPos(x, 0, 1), Blocks.STONE);
      for (int height = 1; height <= LANE_HEIGHT; height++) {
        helper.setBlock(new BlockPos(x, height, 0), Blocks.GLASS);
        helper.setBlock(new BlockPos(x, height, 2), Blocks.GLASS);
        helper.setBlock(new BlockPos(x, height, 1), isWall ? Blocks.GLASS : Blocks.AIR);
      }
    }
    helper.setBlock(STEP_POSITION, Blocks.STONE);

    EasyNPC<?> easyNPC = GameTestHelpers.mockEasyNPC(helper, entityType, BEHIND_STEP_POSITION);
    Mob mob = easyNPC.getMob();
    AttributeHandler.setMovementAttribute(easyNPC, MovementAttributeType.CAN_JUMP, false);
    Zombie target =
        helper.spawnWithNoFreeWill(EntityTypes.ZOMBIE, BlockPos.containing(BEYOND_STEP_POSITION));
    target.setPos(helper.absoluteVec(OUTSIDE_RESUME_DISTANCE_POSITION));
    FollowLivingEntityGoal followGoal =
        new FollowLivingEntityGoal(
            easyNPC,
            target,
            1.0D,
            ObjectiveDataEntry.DEFAULT_STOP_DISTANCE,
            0.0F,
            0.0F,
            Vec3.ZERO,
            false);
    easyNPC.getEntityGoalSelector().addGoal(1, followGoal);

    double stepHeight = helper.absolutePos(STEP_POSITION).getY();
    helper
        .startSequence()
        .thenWaitUntil(
            () ->
                GameTestHelpers.assertTrue(
                    helper,
                    "The follower must walk to its distant target",
                    followGoal.isMovingToTarget()))
        .thenExecute(() -> target.setPos(helper.absoluteVec(BEYOND_STEP_POSITION)))
        .thenWaitUntil(
            () ->
                GameTestHelpers.assertTrue(
                    helper,
                    "The follower must give up behind the step, but is at " + mob.position(),
                    !followGoal.isMovingToTarget() && mob.getY() < stepHeight + 0.5D))
        .thenExecute(
            () ->
                AttributeHandler.setMovementAttribute(
                    easyNPC, MovementAttributeType.CAN_JUMP, true))
        .thenWaitUntil(
            () ->
                GameTestHelpers.assertTrue(
                    helper,
                    "The follower must climb the step, but is at " + mob.position(),
                    mob.onGround() && mob.getY() >= stepHeight + 1.0D))
        .thenSucceed();
  }

  public static void assertIdleObjectivesPauseInCombat(
      GameTestHelper helper, EntityType<?> entityType) {
    EasyNPC<?> easyNPC = GameTestHelpers.mockEasyNPC(helper, entityType, NPC_POSITION);

    for (ObjectiveType objectiveType : OUT_OF_COMBAT_OBJECTIVES) {
      Goal goal =
          ObjectiveUtils.createObjectiveGoal(new ObjectiveDataEntry(objectiveType), easyNPC);
      GameTestHelpers.assertTrue(
          helper, objectiveType + " goal keeps running in combat", goal instanceof OutOfCombatGoal);
    }

    for (ObjectiveType objectiveType : COMBAT_OBJECTIVES) {
      Goal goal =
          ObjectiveUtils.createObjectiveGoal(new ObjectiveDataEntry(objectiveType), easyNPC);
      GameTestHelpers.assertTrue(
          helper,
          objectiveType + " goal pauses in combat",
          goal != null && !(goal instanceof OutOfCombatGoal));
    }
  }

  public static void assertOutOfCombatGoalWaitsForCombatCooldown(
      GameTestHelper helper, EntityType<?> entityType) {
    EasyNPC<?> easyNPC = GameTestHelpers.mockEasyNPC(helper, entityType, NPC_POSITION);
    Mob mob = easyNPC.getMob();
    Zombie zombie = helper.spawnWithNoFreeWill(EntityTypes.ZOMBIE, ZOMBIE_POSITION);
    OutOfCombatGoal outOfCombatGoal =
        new OutOfCombatGoal(
            new Goal() {
              @Override
              public boolean canUse() {
                return true;
              }
            },
            mob);

    GameTestHelpers.assertTrue(helper, "Goal is blocked without combat", outOfCombatGoal.canUse());

    mob.setTarget(zombie);
    GameTestHelpers.assertTrue(
        helper, "Goal starts while the NPC has a target", !outOfCombatGoal.canUse());

    mob.setTarget(null);
    GameTestHelpers.assertTrue(
        helper, "Goal starts right after the target is gone", !outOfCombatGoal.canUse());

    mob.tickCount += OutOfCombatGoal.COMBAT_COOLDOWN_TICKS;
    GameTestHelpers.assertTrue(
        helper, "Goal is still blocked after the combat cooldown", outOfCombatGoal.canUse());

    mob.setLastHurtByMob(zombie);
    GameTestHelpers.assertTrue(
        helper, "Goal continues after the NPC was hurt", !outOfCombatGoal.canContinueToUse());

    mob.tickCount += OutOfCombatGoal.COMBAT_COOLDOWN_TICKS;
    GameTestHelpers.assertTrue(
        helper, "Goal is still blocked long after the NPC was hurt", outOfCombatGoal.canUse());

    mob.setLastHurtMob(zombie);
    GameTestHelpers.assertTrue(
        helper, "Goal starts right after the NPC hit a mob", !outOfCombatGoal.canUse());

    mob.tickCount += OutOfCombatGoal.COMBAT_COOLDOWN_TICKS;
    GameTestHelpers.assertTrue(
        helper, "Goal is still blocked long after the NPC hit a mob", outOfCombatGoal.canUse());
  }

  public static void assertLookAtTargetGoalFacesTarget(
      GameTestHelper helper, EntityType<?> entityType) {
    EasyNPC<?> easyNPC = GameTestHelpers.mockEasyNPC(helper, entityType, NPC_POSITION);
    Mob mob = easyNPC.getMob();
    Zombie zombie = helper.spawnWithNoFreeWill(EntityTypes.ZOMBIE, ZOMBIE_POSITION);

    ObjectiveHandler.addOrUpdateCustomObjective(
        easyNPC, new ObjectiveDataEntry(ObjectiveType.HURT_BY_TARGET));
    ObjectiveHandler.addOrUpdateCustomObjective(
        easyNPC, new ObjectiveDataEntry(ObjectiveType.HURT_BY_TARGET));
    List<Goal> lookAtTargetGoals =
        easyNPC.getEntityGoalSelector().getAvailableGoals().stream()
            .map(WrappedGoal::getGoal)
            .filter(LookAtAttackTargetGoal.class::isInstance)
            .toList();
    GameTestHelpers.assertEquals(
        helper, "Target objective registers look at target goals", 1, lookAtTargetGoals.size());

    Goal lookAtTargetGoal = lookAtTargetGoals.get(0);
    GameTestHelpers.assertTrue(
        helper, "Look at target goal starts without a target", !lookAtTargetGoal.canUse());

    mob.setTarget(zombie);
    GameTestHelpers.assertTrue(
        helper, "Look at target goal does not start with a target", lookAtTargetGoal.canUse());

    mob.yHeadRot = 0.0F;
    mob.yBodyRot = 0.0F;
    for (int i = 0; i < LOOK_AT_TARGET_TICKS; i++) {
      lookAtTargetGoal.tick();
      mob.getLookControl().tick();
    }
    double targetDistanceX = zombie.getX() - mob.getX();
    double targetDistanceZ = zombie.getZ() - mob.getZ();
    float targetYRot =
        (float) (Mth.atan2(targetDistanceZ, targetDistanceX) * (180.0 / Math.PI)) - 90.0F;
    GameTestHelpers.assertTrue(
        helper,
        "NPC does not look at its target, yHeadRot " + mob.yHeadRot + " expected " + targetYRot,
        Mth.degreesDifferenceAbs(mob.yHeadRot, targetYRot) < ROTATION_TOLERANCE_DEGREES);
  }

  public static void assertWalkingMoveControlTurnsInSmallSteps(
      GameTestHelper helper, EntityType<?> entityType) {
    EasyNPC<?> easyNPC = GameTestHelpers.mockEasyNPC(helper, entityType, NPC_POSITION);
    Mob mob = easyNPC.getMob();
    GameTestHelpers.assertTrue(
        helper,
        entityType + " does not use the walking move control",
        mob.getMoveControl() instanceof EasyNPCWalkingMoveControl);
    MoveControl moveControl = mob.getMoveControl();
    float fullSpeed = (float) mob.getAttributeValue(Attributes.MOVEMENT_SPEED);
    mob.setYRot(0.0F);

    moveControl.setWantedPosition(
        mob.getX() + WANTED_POSITION_DISTANCE, mob.getY(), mob.getZ(), 1.0D);
    moveControl.tick();
    float firstTickYRot = -EasyNPCWalkingMoveControl.MAX_TURN_DEGREES_PER_TICK;
    GameTestHelpers.assertTrue(
        helper,
        "Walking NPC turns more than the limit in one tick, yRot " + mob.getYRot(),
        Mth.degreesDifferenceAbs(mob.getYRot(), firstTickYRot) < ROTATION_TOLERANCE_DEGREES);
    GameTestHelpers.assertTrue(
        helper,
        "Walking NPC keeps full speed while it still faces away, speed " + mob.getSpeed(),
        mob.getSpeed() < fullSpeed * TURNING_SPEED_FACTOR_LIMIT);

    for (int i = 0; i < TICKS_FOR_A_RIGHT_ANGLE_TURN - 1; i++) {
      moveControl.setWantedPosition(
          mob.getX() + WANTED_POSITION_DISTANCE, mob.getY(), mob.getZ(), 1.0D);
      moveControl.tick();
    }
    GameTestHelpers.assertTrue(
        helper,
        "Walking NPC does not face its target after a right angle turn, yRot " + mob.getYRot(),
        Mth.degreesDifferenceAbs(mob.getYRot(), EAST_FACING_Y_ROT) < ROTATION_TOLERANCE_DEGREES);
    GameTestHelpers.assertTrue(
        helper,
        "Walking NPC stays slow although it faces its target, speed " + mob.getSpeed(),
        Math.abs(mob.getSpeed() - fullSpeed) < SPEED_TOLERANCE);
  }

  public static void assertJumpingNPCKeepsJumpingTowardsItsTarget(
      GameTestHelper helper, EntityType<?> entityType) {
    EasyNPC<?> easyNPC = GameTestHelpers.mockEasyNPC(helper, entityType, NPC_POSITION);
    Mob mob = easyNPC.getMob();
    Zombie zombie = helper.spawnWithNoFreeWill(EntityTypes.ZOMBIE, ZOMBIE_POSITION);
    zombie.setPos(mob.position().add(WANTED_POSITION_DISTANCE, 0.0D, 0.0D));

    List<Goal> goals =
        List.of(
            new FollowLivingEntityGoal(
                easyNPC, zombie, 1.0D, FOLLOW_STOP_DISTANCE, 0.0F, 0.0F, Vec3.ZERO, false),
            new MoveToPositionGoal<>(easyNPC, zombie.blockPosition(), 1.0D, null));
    for (Goal goal : goals) {
      GameTestHelpers.assertTrue(helper, goal + " does not start", goal.canUse());
      goal.start();
      for (int tick = 1; tick <= STEERING_TICKS; tick++) {
        goal.tick();
        GameTestHelpers.assertTrue(
            helper,
            goal + " stops steering the jumping NPC in tick " + tick,
            mob.getMoveControl().hasWanted());
        mob.getMoveControl().tick();
      }
      goal.stop();
    }
  }

  public static void assertFollowGoalEndsWhenAnotherTargetIsCloser(
      GameTestHelper helper, EntityType<?> entityType) {
    EasyNPC<?> easyNPC = GameTestHelpers.mockEasyNPC(helper, entityType, NPC_POSITION);
    Zombie firstZombie = helper.spawnWithNoFreeWill(EntityTypes.ZOMBIE, ZOMBIE_POSITION);
    Zombie closerZombie = helper.spawnWithNoFreeWill(EntityTypes.ZOMBIE, ZOMBIE_POSITION);
    AtomicReference<LivingEntity> closestTarget = new AtomicReference<>(firstZombie);
    FollowLivingEntityGoal followGoal =
        new FollowLivingEntityGoal(
            easyNPC, closestTarget::get, 1.0D, FOLLOW_STOP_DISTANCE, 0.0F, 0.0F, Vec3.ZERO, false);

    GameTestHelpers.assertTrue(helper, "The goal does not start", followGoal.canUse());
    followGoal.start();
    GameTestHelpers.assertTrue(
        helper, "The goal ends although its target is the same", followGoal.canContinueToUse());

    closestTarget.set(closerZombie);
    GameTestHelpers.assertTrue(
        helper, "The goal keeps its former target", !followGoal.canContinueToUse());
  }

  public static void assertJumpMoveControlFollowsWantedPosition(
      GameTestHelper helper, EntityType<?> entityType) {
    EasyNPC<?> easyNPC = GameTestHelpers.mockEasyNPC(helper, entityType, NPC_POSITION);
    Mob mob = easyNPC.getMob();
    GameTestHelpers.assertTrue(
        helper,
        entityType + " does not use the jump move control",
        mob.getMoveControl() instanceof JumpEasyNPCMoveControl);
    JumpEasyNPCMoveControl moveControl = (JumpEasyNPCMoveControl) mob.getMoveControl();
    mob.setYRot(0.0F);

    moveControl.setWantedPosition(
        mob.getX() + WANTED_POSITION_DISTANCE, mob.getY(), mob.getZ(), 1.0D);
    moveControl.tick();
    GameTestHelpers.assertTrue(
        helper,
        "Jumping NPC does not turn towards its navigation target, yRot " + mob.getYRot(),
        Mth.degreesDifferenceAbs(mob.getYRot(), EAST_FACING_Y_ROT) < ROTATION_TOLERANCE_DEGREES);

    moveControl.tick();
    mob.yHeadRot = LOOK_Y_HEAD_ROT;
    moveControl.tick();
    GameTestHelpers.assertEquals(
        helper,
        "Idle jump move control overrides the head rotation",
        LOOK_Y_HEAD_ROT,
        mob.yHeadRot);
  }
}
