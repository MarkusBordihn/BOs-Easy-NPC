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

package de.markusbordihn.easynpc.entity.easynpc.ai.goal;

import net.minecraft.tags.FluidTags;
import net.minecraft.util.Mth;
import net.minecraft.world.entity.Mob;
import net.minecraft.world.entity.ai.goal.FloatGoal;
import net.minecraft.world.entity.ai.navigation.WaterBoundPathNavigation;
import net.minecraft.world.phys.Vec3;

public class CustomFloatGoal extends FloatGoal {

  private static final double BUOYANCY_PER_TICK = 0.04D;
  private static final double SURFACE_EASING = 0.2D;
  private static final double MAX_RISE_SPEED = 0.12D;
  private static final double SWIM_DEPTH_PER_EYE_HEIGHT = 0.85D;

  private final Mob mob;

  public CustomFloatGoal(Mob mob) {
    super(mob);
    this.mob = mob;
  }

  // Vanilla adds a fixed upward push until the mob is above its float depth, so it overshoots the
  // surface and keeps bouncing. With a navigation that cannot float, e.g. the water bound one,
  // Mob#jumpInLiquid even pushes 0.3 instead of 0.04 blocks per tick, which throws it into the air.
  public static void floatAtWaterSurface(Mob mob) {
    double riseSpeedToWaterSurface = getRiseSpeedToWaterSurface(mob);
    if (riseSpeedToWaterSurface <= 0.0D) {
      return;
    }

    Vec3 deltaMovement = mob.getDeltaMovement();
    double riseSpeed = deltaMovement.y + BUOYANCY_PER_TICK;

    // LivingEntity#travel lifts mobs that swim against a shore, slowing them would keep them in.
    if (!mob.horizontalCollision) {
      riseSpeed = Math.min(riseSpeed, riseSpeedToWaterSurface);
    }

    mob.setDeltaMovement(deltaMovement.x, riseSpeed, deltaMovement.z);
  }

  public static double getRiseSpeedToWaterSurface(Mob mob) {
    return Mth.clamp(getDepthBelowFloatLevel(mob) * SURFACE_EASING, 0.0D, MAX_RISE_SPEED);
  }

  // The vanilla float depth of 0.4 blocks is made for land mobs. With it, a swimming mob looks like
  // it wades on the surface and is high enough to step up onto lily pads.
  public static double getDepthBelowFloatLevel(Mob mob) {
    double floatDepth = mob.getFluidJumpThreshold();
    if (mob.getNavigation() instanceof WaterBoundPathNavigation) {
      floatDepth = Math.max(floatDepth, mob.getEyeHeight() * SWIM_DEPTH_PER_EYE_HEIGHT);
    }

    return mob.getFluidHeight(FluidTags.WATER) - floatDepth;
  }

  @Override
  public void tick() {
    if (this.mob.isInLava()) {
      super.tick();
      return;
    }

    floatAtWaterSurface(this.mob);
  }
}
