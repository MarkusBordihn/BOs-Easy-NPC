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

import de.markusbordihn.easynpc.data.objective.ObjectiveType;
import de.markusbordihn.easynpc.entity.easynpc.EasyNPC;
import de.markusbordihn.easynpc.entity.easynpc.data.ObjectiveDataCapable;
import de.markusbordihn.easynpc.entity.easynpc.handlers.SmartAttackHandler;
import net.minecraft.world.InteractionHand;
import net.minecraft.world.entity.LivingEntity;
import net.minecraft.world.entity.ai.attributes.AttributeInstance;
import net.minecraft.world.entity.ai.attributes.Attributes;
import net.minecraft.world.entity.ai.goal.MeleeAttackGoal;
import net.minecraft.world.entity.ai.navigation.WaterBoundPathNavigation;
import net.minecraft.world.level.pathfinder.Path;

public class CustomMeleeAttackGoal<T extends EasyNPC<?>> extends MeleeAttackGoal {

  private static final int DEFAULT_ATTACK_INTERVAL_TICKS = 20;
  private static final double TICKS_PER_SECOND = 20.0D;

  private final T easyNPC;
  private final double speedModifier;

  // Vanilla MeleeAttackGoal keeps its cooldown in a private field that is always reset to 20 ticks.
  private int ticksUntilNextAttack;

  public CustomMeleeAttackGoal(T easyNPC, double speedModifier, boolean mustSeeTarget) {
    super(easyNPC.getPathfinderMob(), speedModifier, mustSeeTarget);
    this.easyNPC = easyNPC;
    this.speedModifier = speedModifier;
  }

  @Override
  public boolean canUse() {
    return this.isMeleeAttackSelected() && super.canUse();
  }

  @Override
  public boolean canContinueToUse() {
    return this.isMeleeAttackSelected() && super.canContinueToUse();
  }

  private boolean isMeleeAttackSelected() {
    return !this.isHoldingWeaponOfRangedAttack()
        && SmartAttackHandler.isAttackTypeAllowed(this.easyNPC, ObjectiveType.MELEE_ATTACK);
  }

  private boolean isHoldingWeaponOfRangedAttack() {
    ObjectiveDataCapable<?> objectiveData = this.easyNPC.getEasyNPCObjectiveData();
    return objectiveData != null
        && SmartAttackHandler.isUsableRangedWeapon(objectiveData, this.mob.getMainHandItem());
  }

  @Override
  public void stop() {
    super.stop();
    this.mob.setAggressive(false);
  }

  @Override
  public void start() {
    super.start();
    this.mob.setAggressive(true);
    this.ticksUntilNextAttack = 0;
  }

  @Override
  public void tick() {
    this.ticksUntilNextAttack = Math.max(this.ticksUntilNextAttack - 1, 0);
    super.tick();
    this.closeRemainingGap();
  }

  // Vanilla paths already end one block before the target, which can be just out of attack range.
  private void closeRemainingGap() {
    LivingEntity target = this.mob.getTarget();
    Path path = this.mob.getNavigation().getPath();
    if (target == null
        || path == null
        || !path.isDone()
        || !path.canReach()
        || path.getTarget().distManhattan(target.blockPosition()) > 1) {
      return;
    }

    boolean isWithinAttackRange =
        this.mob.getPerceivedTargetDistanceSquareForMeleeAttack(target)
            <= this.getAttackReachSqr(target);
    if (isWithinAttackRange || this.wouldFallOffTheEdge(target)) {
      return;
    }

    // SmoothSwimmingMoveControl ignores a wanted position without an active path.
    if (this.mob.getNavigation() instanceof WaterBoundPathNavigation navigation) {
      navigation.moveTo(navigation.createPath(target.blockPosition(), 0), this.speedModifier);
      return;
    }

    this.mob
        .getMoveControl()
        .setWantedPosition(target.getX(), target.getY(), target.getZ(), this.speedModifier);
  }

  private boolean wouldFallOffTheEdge(LivingEntity target) {
    return this.mob.onGround()
        && this.mob.level().noCollision(target, target.getBoundingBox().move(0.0D, -0.5D, 0.0D));
  }

  // Minecraft 1.20.1 checks its private cooldown field here instead of calling isTimeToAttack().
  @Override
  protected void checkAndPerformAttack(LivingEntity target, double distanceSquared) {
    if (distanceSquared <= this.getAttackReachSqr(target) && this.isTimeToAttack()) {
      this.resetAttackCooldown();
      this.mob.swing(InteractionHand.MAIN_HAND);
      this.mob.doHurtTarget(target);
    }
  }

  @Override
  protected void resetAttackCooldown() {
    this.ticksUntilNextAttack = this.getAttackInterval();
  }

  @Override
  protected boolean isTimeToAttack() {
    return this.ticksUntilNextAttack <= 0;
  }

  @Override
  protected int getTicksUntilNextAttack() {
    return this.ticksUntilNextAttack;
  }

  @Override
  protected int getAttackInterval() {
    AttributeInstance attackSpeed = this.mob.getAttribute(Attributes.ATTACK_SPEED);
    if (attackSpeed == null || attackSpeed.getValue() <= 0.0D) {
      return this.adjustedTickDelay(DEFAULT_ATTACK_INTERVAL_TICKS);
    }

    return this.adjustedTickDelay(
        Math.max(1, (int) Math.round(TICKS_PER_SECOND / attackSpeed.getValue())));
  }
}
