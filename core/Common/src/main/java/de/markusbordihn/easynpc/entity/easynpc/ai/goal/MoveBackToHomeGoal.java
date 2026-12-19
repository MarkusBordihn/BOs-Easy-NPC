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
import java.util.EnumSet;
import net.minecraft.core.BlockPos;
import net.minecraft.world.entity.Mob;
import net.minecraft.world.entity.ai.goal.Goal;
import net.minecraft.world.level.pathfinder.Path;
import net.minecraft.world.phys.Vec3;

public class MoveBackToHomeGoal<T extends EasyNPC<?>> extends Goal {

  public static final int IDLE_TICKS_BEFORE_RETURN = 200;
  private static final int MAX_IDLE_CHECK_GAP_TICKS = 4;
  private static final int PATHFINDING_RANGE = 48;
  private static final float MIN_VERTICAL_ARRIVAL_DISTANCE = 2.0F;
  private static final int TICKS_WITHOUT_PROGRESS_LIMIT = 60;
  private static final double PROGRESS_DISTANCE = 0.5D;

  private final float stopDistance;
  private final NavigationDataCapable<?> navigationData;
  private final Mob mob;
  private final double speedModifier;
  private final boolean canJump;
  private BlockPos homeTargetPos;
  private JumpEasyNPCMoveControl jumpMoveControl;
  private Vec3 lastProgressPosition;
  private int ticksWithoutProgress;
  private int idleSinceTick;
  private int lastIdleCheckTick;

  public MoveBackToHomeGoal(T easyNPCEntity, double speedModifier, float stopDistance) {
    this.stopDistance = stopDistance;
    this.speedModifier = speedModifier;
    this.navigationData = easyNPCEntity.getEasyNPCNavigationData();
    this.mob = easyNPCEntity.getMob();
    this.canJump = this.navigationData.canJump();
    this.setFlags(EnumSet.of(Goal.Flag.MOVE));
  }

  @Override
  public boolean canUse() {
    if (!this.hasBeenIdleLongEnough()
        || this.mob.isVehicle()
        || !this.navigationData.hasNPCHomePosition()) {
      return false;
    }

    this.idleSinceTick = this.mob.tickCount;
    this.homeTargetPos =
        GroundTargetResolver.resolveGroundTarget(
            this.mob, this.navigationData.getNPCHomePosition());
    return !this.reachedHome();
  }

  private boolean hasBeenIdleLongEnough() {
    int tickCount = this.mob.tickCount;
    boolean noOtherGoalActiveSinceLastCheck =
        tickCount - this.lastIdleCheckTick <= MAX_IDLE_CHECK_GAP_TICKS;
    this.lastIdleCheckTick = tickCount;
    if (!noOtherGoalActiveSinceLastCheck || !this.mob.getNavigation().isDone()) {
      this.idleSinceTick = tickCount;
      return false;
    }

    return tickCount - this.idleSinceTick >= IDLE_TICKS_BEFORE_RETURN;
  }

  @Override
  public boolean requiresUpdateEveryTick() {
    return true;
  }

  @Override
  public boolean canContinueToUse() {
    return (this.jumpMoveControl != null || !this.mob.getNavigation().isDone())
        && !this.mob.isVehicle()
        && this.ticksWithoutProgress < this.getTicksWithoutProgressLimit()
        && !this.reachedHome();
  }

  @Override
  public void start() {
    this.ticksWithoutProgress = 0;
    this.lastProgressPosition = this.mob.position();
    this.jumpMoveControl =
        this.canJump && this.mob.getMoveControl() instanceof JumpEasyNPCMoveControl moveControl
            ? moveControl
            : null;

    if (this.jumpMoveControl != null) {
      return;
    }

    Path path = this.mob.getNavigation().createPath(this.homeTargetPos, 1, PATHFINDING_RANGE);
    if (path != null) {
      this.mob.getNavigation().moveTo(path, this.speedModifier);
    }
  }

  private int getTicksWithoutProgressLimit() {
    return this.jumpMoveControl != null
        ? JumpEasyNPCMoveControl.MAX_TICKS_PER_JUMP
        : TICKS_WITHOUT_PROGRESS_LIMIT;
  }

  @Override
  public void tick() {
    if (this.jumpMoveControl != null) {
      this.jumpMoveControl.jumpTowards(
          this.homeTargetPos.getX() + 0.5D,
          this.homeTargetPos.getZ() + 0.5D,
          this.speedModifier,
          false);
    }

    Vec3 position = this.mob.position();
    if (position.distanceToSqr(this.lastProgressPosition) > PROGRESS_DISTANCE * PROGRESS_DISTANCE) {
      this.lastProgressPosition = position;
      this.ticksWithoutProgress = 0;
      return;
    }

    this.ticksWithoutProgress++;
  }

  @Override
  public void stop() {
    this.idleSinceTick = this.mob.tickCount;
    this.mob.getNavigation().stop();
    super.stop();
  }

  private boolean reachedHome() {
    if (!this.navigationData.hasNPCHomePosition()) {
      return true;
    }

    BlockPos blockPos =
        this.homeTargetPos != null ? this.homeTargetPos : this.navigationData.getNPCHomePosition();
    Vec3 position = this.mob.position();
    double distanceX = blockPos.getX() + 0.5 - position.x;
    double distanceZ = blockPos.getZ() + 0.5 - position.z;
    double stopDistanceSqr = (double) this.stopDistance * this.stopDistance;
    if (distanceX * distanceX + distanceZ * distanceZ > stopDistanceSqr) {
      return false;
    }

    return this.hasHeightSetByMovementSettings()
        || Math.abs(blockPos.getY() - position.y)
            <= Math.max(this.stopDistance, MIN_VERTICAL_ARRIVAL_DISTANCE);
  }

  private boolean hasHeightSetByMovementSettings() {
    if (this.navigationData.canFly()) {
      return this.navigationData.getHoverHeight() > 0.0D
          || this.navigationData.getMinHoverHeight() > 0.0D;
    }

    return this.navigationData.canSwim() && this.navigationData.hasSwimDepthLimit();
  }
}
