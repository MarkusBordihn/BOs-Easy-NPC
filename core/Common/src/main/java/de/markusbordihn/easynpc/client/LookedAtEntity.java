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

package de.markusbordihn.easynpc.client;

import net.minecraft.client.Minecraft;
import net.minecraft.world.entity.Entity;
import net.minecraft.world.entity.player.Player;
import net.minecraft.world.entity.projectile.ProjectileUtil;
import net.minecraft.world.phys.EntityHitResult;
import net.minecraft.world.phys.Vec3;

public class LookedAtEntity {

  private static final double RANGE = 8.0D;
  private static final double SEARCH_MARGIN = 1.0D;
  private static final int NO_ENTITY_ID = -1;

  private static int lookedAtEntityId = NO_ENTITY_ID;
  private static int lastSearchPlayerTick = -1;

  private LookedAtEntity() {}

  public static boolean is(Entity entity) {
    Entity cameraEntity = Minecraft.getInstance().getCameraEntity();
    Player player = Minecraft.getInstance().player;
    if (cameraEntity == null || player == null) {
      return false;
    }

    if (player.tickCount != lastSearchPlayerTick) {
      lastSearchPlayerTick = player.tickCount;
      lookedAtEntityId = findLookedAtEntityId(cameraEntity);
    }
    return entity.getId() == lookedAtEntityId;
  }

  private static int findLookedAtEntityId(Entity cameraEntity) {
    Vec3 eyePosition = cameraEntity.getEyePosition();
    Vec3 viewOffset = cameraEntity.getViewVector(1.0F).scale(RANGE);
    double visibleDistanceSquared =
        cameraEntity.pick(RANGE, 1.0F, false).getLocation().distanceToSqr(eyePosition);
    EntityHitResult entityHitResult =
        ProjectileUtil.getEntityHitResult(
            cameraEntity,
            eyePosition,
            eyePosition.add(viewOffset),
            cameraEntity.getBoundingBox().expandTowards(viewOffset).inflate(SEARCH_MARGIN),
            candidate -> !candidate.isSpectator() && candidate.isPickable(),
            visibleDistanceSquared);
    return entityHitResult != null ? entityHitResult.getEntity().getId() : NO_ENTITY_ID;
  }
}
