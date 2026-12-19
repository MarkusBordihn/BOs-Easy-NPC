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

import net.minecraft.commands.SuggestionBox;
import net.minecraft.gametest.framework.GameTestHelper;
import net.minecraft.network.protocol.game.ClientboundCommandsPacket;
import net.minecraft.server.level.ServerPlayer;
import net.minecraft.world.phys.Vec3;

public class CommandArgumentTypeTestHelper {

  private static final Vec3 PLAYER_POSITION = new Vec3(1, 1, 1);

  private CommandArgumentTypeTestHelper() {}

  public static void assertEveryCommandArgumentCanBeSynchronized(GameTestHelper helper) {
    ServerPlayer serverPlayer =
        GameTestHelpers.mockServerPlayer(helper, helper.absoluteVec(PLAYER_POSITION));
    try {
      ClientboundCommandsPacket commandsPacket =
          helper.getLevel().getServer().getCommands().suggestionBox().toPacket(serverPlayer);
      SuggestionBox.fromPacket(commandsPacket);
    } catch (RuntimeException exception) {
      helper.fail("The command tree must be synchronizable to a joining player: " + exception);
    }
  }
}
