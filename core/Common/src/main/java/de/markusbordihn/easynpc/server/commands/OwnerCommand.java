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

package de.markusbordihn.easynpc.server.commands;

import com.mojang.brigadier.builder.ArgumentBuilder;
import de.markusbordihn.easynpc.commands.Command;
import de.markusbordihn.easynpc.commands.arguments.EasyNPCArgument;
import de.markusbordihn.easynpc.entity.easynpc.EasyNPC;
import de.markusbordihn.easynpc.entity.easynpc.data.OwnerDataCapable;
import de.markusbordihn.easynpc.handler.OwnerHandler;
import net.minecraft.commands.CommandSourceStack;
import net.minecraft.commands.Commands;
import net.minecraft.commands.arguments.EntityArgument;
import net.minecraft.server.level.ServerPlayer;
import net.minecraft.server.permissions.Permissions;

public class OwnerCommand extends Command {
  private OwnerCommand() {}

  public static ArgumentBuilder<CommandSourceStack, ?> register() {
    return Commands.literal("owner")
        .requires(commandSourceStack ->
            commandSourceStack.permissions().hasPermission(Permissions.COMMANDS_GAMEMASTER))
        .then(
            Commands.literal("set")
                .then(
                    Commands.argument(NPC_TARGET_ARG, EasyNPCArgument.npc())
                        .then(
                            Commands.argument(PLAYER_ARG, EntityArgument.player())
                                .executes(context ->
                                    setOwner(
                                        context.getSource(),
                                        EasyNPCArgument.getEntityWithAccess(
                                            context, NPC_TARGET_ARG),
                                        EntityArgument.getPlayer(context, PLAYER_ARG))))))
        .then(
            Commands.literal("get")
                .then(
                    Commands.argument(NPC_TARGET_ARG, EasyNPCArgument.npc())
                        .executes(context ->
                            getOwner(
                                context.getSource(),
                                EasyNPCArgument.getEntity(context, NPC_TARGET_ARG)))))
        .then(
            Commands.literal("remove")
                .then(
                    Commands.argument(NPC_TARGET_ARG, EasyNPCArgument.npc())
                        .executes(context ->
                            removeOwner(
                                context.getSource(),
                                EasyNPCArgument.getEntityWithAccess(context, NPC_TARGET_ARG)))));
  }

  private static int setOwner(
      CommandSourceStack context, EasyNPC<?> easyNPC, ServerPlayer serverPlayer) {
    if (easyNPC == null || serverPlayer == null) {
      return 0;
    }

    if (!OwnerHandler.setOwner(easyNPC, serverPlayer)) {
      return sendFailureMessage(context, "Failed to set owner for " + nameOf(easyNPC));
    }

    return sendSuccessMessage(
        context,
        "Owner of " + nameOf(easyNPC) + " was changed to " + serverPlayer.getName().getString());
  }

  private static int getOwner(CommandSourceStack context, EasyNPC<?> easyNPC) {
    if (easyNPC == null) {
      return 0;
    }

    OwnerDataCapable<?> ownerData = easyNPC.getEasyNPCOwnerData();
    if (ownerData == null) {
      return sendFailureMessageNoOwnerData(context, easyNPC);
    }

    if (!ownerData.hasNPCOwner()) {
      return sendSuccessMessage(context, nameOf(easyNPC) + " has no owner.");
    }

    String ownerName = ownerData.getNPCOwnerName();
    return sendSuccessMessage(
        context,
        nameOf(easyNPC)
            + " is owned by "
            + (ownerName.isEmpty() ? ownerData.getOwnerUUID() : ownerName));
  }

  private static int removeOwner(CommandSourceStack context, EasyNPC<?> easyNPC) {
    if (easyNPC == null) {
      return 0;
    }

    if (!OwnerHandler.removeOwner(easyNPC)) {
      return sendFailureMessage(context, "Failed to remove owner for " + nameOf(easyNPC));
    }

    return sendSuccessMessage(context, "Owner of " + nameOf(easyNPC) + " was removed.");
  }
}
