/*
 * Copyright 2023 Markus Bordihn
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

package de.markusbordihn.easynpc.entity.easynpc.ai.goal;

import de.markusbordihn.easynpc.entity.easynpc.EasyNPC;
import de.markusbordihn.easynpc.entity.easynpc.ai.control.JumpEasyNPCMoveControl;
import de.markusbordihn.easynpc.entity.easynpc.data.NavigationDataCapable;
import de.markusbordihn.easynpc.handler.PlacementHandler;
import java.util.EnumSet;
import java.util.Set;
import java.util.function.Supplier;
import net.minecraft.core.BlockPos;
import net.minecraft.server.level.ServerLevel;
import net.minecraft.util.Mth;
import net.minecraft.world.entity.LivingEntity;
import net.minecraft.world.entity.Mob;
import net.minecraft.world.entity.PathfinderMob;
import net.minecraft.world.entity.ai.goal.Goal;
import net.minecraft.world.level.LevelReader;
import net.minecraft.world.level.block.LeavesBlock;
import net.minecraft.world.level.block.state.BlockState;
import net.minecraft.world.level.pathfinder.PathType;
import net.minecraft.world.level.pathfinder.WalkNodeEvaluator;
import net.minecraft.world.level.portal.DimensionTransition;
import net.minecraft.world.phys.Vec3;

public class FollowLivingEntityGoal extends Goal {

  private static final int COMBAT_COOLDOWN_DURATION = 3 * 20;
  private static final int PATH_RECALCULATION_DELAY = 10;
  private static final int TELEPORT_ATTEMPTS = 10;
  private static final float NO_DISTANCE_LIMIT = 0.0F;
  private static final double PROGRESS_DISTANCE = 0.5D;
  public static final float RESUME_DISTANCE_MARGIN = 2.0F;
  public static final int TICKS_WITHOUT_PROGRESS_LIMIT = 40;
  public static final int UNREACHABLE_RETRY_TICKS = 60;

  private final EasyNPC<?> easyNPC;
  private final Mob mob;
  private final NavigationDataCapable<?> navigationData;
  private final Supplier<LivingEntity> targetSupplier;
  private final double speedModifier;
  private final float stopDistance;
  private final float resumeDistance;
  private final float maxFollowDistance;
  private final float teleportDistance;
  private final Vec3 followOffset;
  private final boolean followIntoOtherDimensions;
  private final LevelReader level;
  private float oldWaterCost;
  private int timeToRecalcPath;
  private boolean hasPathToTarget;
  private JumpEasyNPCMoveControl jumpMoveControl;
  private int combatCooldownTicks = 0;
  private boolean isMovingToTarget;
  private double closestDistanceToTarget;
  private Vec3 targetPositionAtLastProgress;
  private int ticksWithoutProgress;
  private Vec3 unreachableTargetPosition;
  private int unreachableRetryTicks;
  private LivingEntity livingEntity;

  public FollowLivingEntityGoal(
      EasyNPC<?> easyNPC,
      LivingEntity livingEntity,
      double speedModifier,
      float stopDistance,
      float maxFollowDistance,
      float teleportDistance,
      Vec3 followOffset,
      boolean followIntoOtherDimensions) {
    this(
        easyNPC,
        () -> livingEntity,
        speedModifier,
        stopDistance,
        maxFollowDistance,
        teleportDistance,
        followOffset,
        followIntoOtherDimensions);
  }

  public FollowLivingEntityGoal(
      EasyNPC<?> easyNPC,
      Supplier<LivingEntity> targetSupplier,
      double speedModifier,
      float stopDistance,
      float maxFollowDistance,
      float teleportDistance,
      Vec3 followOffset,
      boolean followIntoOtherDimensions) {
    this.easyNPC = easyNPC;
    this.mob = easyNPC.getMob();
    this.navigationData = easyNPC.getEasyNPCNavigationData();
    this.targetSupplier = targetSupplier;
    this.speedModifier = speedModifier;
    this.stopDistance = stopDistance;
    this.resumeDistance = stopDistance + RESUME_DISTANCE_MARGIN;
    this.maxFollowDistance =
        maxFollowDistance > stopDistance ? maxFollowDistance : NO_DISTANCE_LIMIT;
    this.teleportDistance = teleportDistance;
    this.followOffset = followOffset != null ? followOffset : Vec3.ZERO;
    this.followIntoOtherDimensions = followIntoOtherDimensions;
    this.level = easyNPC.getEntityServerLevel();
    this.setFlags(EnumSet.of(Goal.Flag.MOVE, Goal.Flag.LOOK));
  }

  private Vec3 getTargetPosition() {
    Vec3 targetPosition = this.livingEntity.position();
    if (this.followOffset.lengthSqr() == 0.0D) {
      return targetPosition;
    }

    float targetYaw = this.livingEntity.getYRot() * Mth.DEG_TO_RAD;
    double sin = Mth.sin(targetYaw);
    double cos = Mth.cos(targetYaw);
    return targetPosition.add(
        -sin * this.followOffset.z - cos * this.followOffset.x,
        this.followOffset.y,
        cos * this.followOffset.z - sin * this.followOffset.x);
  }

  private double distanceToTargetSqr() {
    return this.mob.position().distanceToSqr(this.getTargetPosition());
  }

  private boolean isOnCombatCooldown() {
    if (this.mob.getTarget() != null) {
      this.combatCooldownTicks = COMBAT_COOLDOWN_DURATION;
      return true;
    }

    if (this.combatCooldownTicks > 0) {
      this.combatCooldownTicks--;
      return true;
    }

    return false;
  }

  @Override
  public boolean canUse() {
    if (this.isOnCombatCooldown()) {
      return false;
    }

    this.livingEntity = this.targetSupplier.get();
    if (this.livingEntity == null || !this.livingEntity.isAlive() || !this.mob.isAlive()) {
      return false;
    }

    if (this.livingEntity.level() != this.mob.level()) {
      this.followIntoTargetDimension();
      return false;
    }

    return this.isWithinMaxFollowDistance();
  }

  @Override
  public boolean canContinueToUse() {
    if (this.isOnCombatCooldown()
        || this.livingEntity == null
        || !this.livingEntity.isAlive()
        || this.livingEntity.level() != this.mob.level()
        || this.livingEntity != this.targetSupplier.get()) {
      return false;
    }

    return this.isWithinMaxFollowDistance();
  }

  @Override
  public boolean requiresUpdateEveryTick() {
    return true;
  }

  public boolean isMovingToTarget() {
    return this.isMovingToTarget;
  }

  private void startMovingToTarget(double distance, Vec3 targetPosition) {
    this.isMovingToTarget = true;
    this.timeToRecalcPath = 0;
    this.unreachableTargetPosition = null;
    this.closestDistanceToTarget = distance;
    this.targetPositionAtLastProgress = targetPosition;
    this.ticksWithoutProgress = 0;
  }

  private void stopMovingToTarget(Vec3 unreachableTargetPosition) {
    this.unreachableTargetPosition = unreachableTargetPosition;
    this.unreachableRetryTicks = UNREACHABLE_RETRY_TICKS;
    if (this.isMovingToTarget) {
      this.isMovingToTarget = false;
      this.mob.getNavigation().stop();
    }
  }

  private boolean waitsForTarget(double distance, Vec3 targetPosition) {
    if (this.unreachableTargetPosition == null) {
      return distance <= this.resumeDistance;
    }

    return --this.unreachableRetryTicks > 0
        && this.unreachableTargetPosition.distanceTo(targetPosition) <= RESUME_DISTANCE_MARGIN;
  }

  private boolean hasStoppedGettingCloser(double distance, Vec3 targetPosition) {
    if (distance < this.closestDistanceToTarget - PROGRESS_DISTANCE
        || this.targetPositionAtLastProgress.distanceTo(targetPosition) > PROGRESS_DISTANCE) {
      this.closestDistanceToTarget = distance;
      this.targetPositionAtLastProgress = targetPosition;
      this.ticksWithoutProgress = 0;
      return false;
    }

    int ticksWithoutProgressLimit =
        this.jumpMoveControl != null
            ? JumpEasyNPCMoveControl.MAX_TICKS_PER_JUMP
            : TICKS_WITHOUT_PROGRESS_LIMIT;
    return ++this.ticksWithoutProgress >= ticksWithoutProgressLimit;
  }

  private boolean isWithinMaxFollowDistance() {
    return this.maxFollowDistance <= NO_DISTANCE_LIMIT
        || this.distanceToTargetSqr() < this.maxFollowDistance * this.maxFollowDistance;
  }

  @Override
  public void start() {
    this.timeToRecalcPath = 0;
    this.isMovingToTarget = false;
    this.unreachableTargetPosition = null;
    this.jumpMoveControl =
        this.navigationData.canJump()
                && this.mob.getMoveControl() instanceof JumpEasyNPCMoveControl moveControl
            ? moveControl
            : null;
    if (this.mob instanceof PathfinderMob pathfinderMob) {
      this.oldWaterCost = pathfinderMob.getPathfindingMalus(PathType.WATER);
      pathfinderMob.setPathfindingMalus(PathType.WATER, 0.0F);
    }
  }

  @Override
  public void stop() {
    this.mob.getNavigation().stop();
    if (this.mob instanceof PathfinderMob pathfinderMob) {
      pathfinderMob.setPathfindingMalus(PathType.WATER, this.oldWaterCost);
    }
  }

  @Override
  public void tick() {
    this.mob.getLookControl().setLookAt(this.livingEntity, 10.0F, this.mob.getMaxHeadXRot());
    Vec3 targetPosition = this.getTargetPosition();
    double distance = this.mob.position().distanceTo(targetPosition);
    if (distance <= this.stopDistance) {
      this.stopMovingToTarget(null);
      return;
    }

    boolean shouldTeleport =
        this.teleportDistance > NO_DISTANCE_LIMIT && distance >= this.teleportDistance;
    if (!this.isMovingToTarget) {
      if (!shouldTeleport && this.waitsForTarget(distance, targetPosition)) {
        return;
      }
      this.startMovingToTarget(distance, targetPosition);
    } else if (!shouldTeleport && this.hasStoppedGettingCloser(distance, targetPosition)) {
      this.stopMovingToTarget(targetPosition);
      return;
    }

    if (this.mob.isLeashed() || this.mob.isPassenger()) {
      return;
    }

    if (--this.timeToRecalcPath <= 0) {
      this.timeToRecalcPath = PATH_RECALCULATION_DELAY;
      if (shouldTeleport) {
        this.teleportTo(targetPosition);
        return;
      }

      this.hasPathToTarget = this.jumpMoveControl == null && this.startPathTo(targetPosition);
    }

    if (this.jumpMoveControl != null) {
      this.jumpMoveControl.jumpTowards(
          targetPosition.x, targetPosition.z, this.speedModifier, false);
    } else if (!this.hasPathToTarget && this.navigationData.canFly()) {
      // A flying NPC regularly has no path through open air, so steer it directly instead.
      this.mob
          .getMoveControl()
          .setWantedPosition(
              targetPosition.x, targetPosition.y, targetPosition.z, this.speedModifier);
    }
  }

  private boolean startPathTo(Vec3 targetPosition) {
    return this.mob
        .getNavigation()
        .moveTo(targetPosition.x, targetPosition.y, targetPosition.z, this.speedModifier);
  }

  private void followIntoTargetDimension() {
    if (!this.followIntoOtherDimensions
        || this.teleportDistance <= NO_DISTANCE_LIMIT
        || this.mob.isLeashed()
        || this.mob.isPassenger()
        || !(this.livingEntity.level() instanceof ServerLevel targetLevel)) {
      return;
    }

    this.easyNPC.handleChangeDimensionEvent(
        new DimensionTransition(targetLevel, this.livingEntity, DimensionTransition.DO_NOTHING));
    this.mob.teleportTo(
        targetLevel,
        this.livingEntity.getX(),
        this.livingEntity.getY(),
        this.livingEntity.getZ(),
        Set.of(),
        this.livingEntity.getYRot(),
        this.mob.getXRot());
  }

  private void teleportTo(Vec3 targetPosition) {
    BlockPos blockPos = BlockPos.containing(targetPosition);

    for (int i = 0; i < TELEPORT_ATTEMPTS; ++i) {
      int offsetX = this.randomIntInclusive(-3, 3);
      int offsetY = this.randomIntInclusive(-1, 1);
      int offsetZ = this.randomIntInclusive(-3, 3);
      if (this.maybeTeleportTo(
          targetPosition,
          blockPos.getX() + offsetX,
          blockPos.getY() + offsetY,
          blockPos.getZ() + offsetZ)) {
        return;
      }
    }
  }

  private boolean maybeTeleportTo(Vec3 targetPosition, int posX, int posY, int posZ) {
    if (Math.abs(posX - targetPosition.x) < 2.0D && Math.abs(posZ - targetPosition.z) < 2.0D) {
      return false;
    }

    if (!this.canTeleportTo(new BlockPos(posX, posY, posZ))) {
      return false;
    }

    this.mob.moveTo(posX + 0.5D, posY, posZ + 0.5D, this.mob.getYRot(), this.mob.getXRot());
    this.mob.getNavigation().stop();
    return true;
  }

  private boolean canTeleportTo(BlockPos blockPos) {
    if (!this.navigationData.canFly()) {
      PathType blockPathTypes = WalkNodeEvaluator.getPathTypeStatic(this.mob, blockPos.mutable());
      if (blockPathTypes != PathType.WALKABLE) {
        return false;
      }

      BlockState blockState = this.level.getBlockState(blockPos.below());
      if (blockState.getBlock() instanceof LeavesBlock) {
        return false;
      }
    }

    return PlacementHandler.isFree(
        this.level, blockPos, this.mob.getDimensions(this.mob.getPose()));
  }

  private int randomIntInclusive(int fromRange, int toRange) {
    return this.mob.getRandom().nextInt(toRange - fromRange + 1) + fromRange;
  }
}
