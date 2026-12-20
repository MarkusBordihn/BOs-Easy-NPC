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

package de.markusbordihn.easynpc.entity.easynpc.ai.control;

import net.minecraft.util.Mth;
import net.minecraft.world.entity.Mob;
import net.minecraft.world.entity.ai.control.MoveControl;

public class EasyNPCWalkingMoveControl extends MoveControl {

  public static final float MAX_TURN_DEGREES_PER_TICK = 30.0F;

  public EasyNPCWalkingMoveControl(Mob mob) {
    super(mob);
  }

  @Override
  public void tick() {
    if (this.operation != MoveControl.Operation.MOVE_TO) {
      super.tick();
      return;
    }

    double distanceX = this.wantedX - this.mob.getX();
    double distanceY = this.wantedY - this.mob.getY();
    double distanceZ = this.wantedZ - this.mob.getZ();
    super.tick();
    if (distanceX * distanceX + distanceY * distanceY + distanceZ * distanceZ
        < MoveControl.MIN_SPEED_SQR) {
      return;
    }

    float wantedYRot = (float) (Mth.atan2(distanceZ, distanceX) * Mth.RAD_TO_DEG) - 90.0F;
    float remainingTurn = Mth.wrapDegrees(wantedYRot - this.mob.getYRot());
    this.mob.setSpeed(
        this.mob.getSpeed() * Math.max(0.0F, Mth.cos(remainingTurn * Mth.DEG_TO_RAD)));
  }

  @Override
  protected float rotlerp(float fromYRot, float toYRot, float maxTurn) {
    return super.rotlerp(fromYRot, toYRot, Math.min(maxTurn, MAX_TURN_DEGREES_PER_TICK));
  }
}
