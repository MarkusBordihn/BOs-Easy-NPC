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

import de.markusbordihn.easynpc.entity.NPCEntityManager;
import de.markusbordihn.easynpc.entity.easynpc.EasyNPC;
import java.util.UUID;
import net.minecraft.gametest.framework.GameTestHelper;
import net.minecraft.server.level.ServerPlayer;
import net.minecraft.world.entity.EntityType;
import net.minecraft.world.phys.Vec3;

public class TeleportCommandTestHelper {

  private static final Vec3 NPC_POSITION = new Vec3(1, 2, 1);
  private static final Vec3 PLAYER_POSITION = new Vec3(2, 2, 2);

  private TeleportCommandTestHelper() {}

  private static EasyNPC<?> mockStoredNPC(
      GameTestHelper helper, EntityType<?> entityType, UUID ownerUUID) {
    EasyNPC<?> easyNPC = GameTestHelpers.mockEasyNPC(helper, entityType, NPC_POSITION);
    easyNPC.registerEasyNPCDefaultData();
    easyNPC.getEasyNPCOwnerData().setNPCOwnerUUID(ownerUUID);
    NPCEntityManager.saveNPC(easyNPC);
    return easyNPC;
  }

  private static int executeTeleportCommand(
      GameTestHelper helper, ServerPlayer serverPlayer, EasyNPC<?> easyNPC) {
    return GameTestHelpers.executeCommand(
        helper,
        serverPlayer.createCommandSourceStack(),
        "easy_npc teleport " + easyNPC.getEntityUUID());
  }

  public static void assertOwnerIsTeleportedToNPC(GameTestHelper helper, EntityType<?> entityType) {
    ServerPlayer owner =
        GameTestHelpers.mockSurvivalServerPlayer(helper, PLAYER_POSITION, "teleport_owner");
    EasyNPC<?> easyNPC = mockStoredNPC(helper, entityType, owner.getUUID());

    int result = executeTeleportCommand(helper, owner, easyNPC);

    GameTestHelpers.assertEquals(helper, "Teleport command result", 1, result);
    GameTestHelpers.assertEquals(
        helper, "Owner position after teleport", easyNPC.getEntity().position(), owner.position());
  }

  public static void assertOtherPlayerIsNotTeleported(
      GameTestHelper helper, EntityType<?> entityType) {
    ServerPlayer otherPlayer =
        GameTestHelpers.mockSurvivalServerPlayer(helper, PLAYER_POSITION, "teleport_stranger");
    EasyNPC<?> easyNPC = mockStoredNPC(helper, entityType, UUID.randomUUID());
    Vec3 startPosition = otherPlayer.position();

    int result = executeTeleportCommand(helper, otherPlayer, easyNPC);

    GameTestHelpers.assertEquals(helper, "Teleport command result", 0, result);
    GameTestHelpers.assertEquals(
        helper, "Other player position after teleport", startPosition, otherPlayer.position());
  }
}
