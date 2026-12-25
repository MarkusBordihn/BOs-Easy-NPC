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

import java.util.function.BooleanSupplier;
import net.minecraft.util.Mth;
import net.minecraft.world.entity.PathfinderMob;
import net.minecraft.world.entity.ai.goal.MoveThroughVillageGoal;

public class CustomMoveThroughVillageGoal extends MoveThroughVillageGoal {

  public static final int MIN_PAUSE_TICKS = 100;
  public static final int MAX_PAUSE_TICKS = 300;
  public static final int MIN_FAILED_SEARCH_PAUSE_TICKS = 200;
  public static final int MAX_FAILED_SEARCH_PAUSE_TICKS = 400;

  private int nextSearchTick;

  public CustomMoveThroughVillageGoal(
      PathfinderMob pathfinderMob,
      double speedModifier,
      boolean onlyAtNight,
      int distanceToPoi,
      BooleanSupplier canDealWithDoors) {
    super(pathfinderMob, speedModifier, onlyAtNight, distanceToPoi, canDealWithDoors);
  }

  @Override
  public boolean canUse() {
    if (this.mob.tickCount < this.nextSearchTick) {
      return false;
    }

    if (super.canUse()) {
      return true;
    }

    this.pauseSearch(MIN_FAILED_SEARCH_PAUSE_TICKS, MAX_FAILED_SEARCH_PAUSE_TICKS);
    return false;
  }

  @Override
  public void stop() {
    super.stop();
    this.pauseSearch(MIN_PAUSE_TICKS, MAX_PAUSE_TICKS);
  }

  private void pauseSearch(int minTicks, int maxTicks) {
    this.nextSearchTick =
        this.mob.tickCount + Mth.nextInt(this.mob.getRandom(), minTicks, maxTicks);
  }
}
