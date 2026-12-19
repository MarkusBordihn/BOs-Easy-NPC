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

package de.markusbordihn.easynpc.server.commands;

import com.mojang.brigadier.builder.ArgumentBuilder;
import com.mojang.brigadier.context.CommandContext;
import com.mojang.brigadier.exceptions.CommandSyntaxException;
import com.mojang.brigadier.suggestion.Suggestions;
import com.mojang.brigadier.suggestion.SuggestionsBuilder;
import de.markusbordihn.easynpc.commands.Command;
import de.markusbordihn.easynpc.commands.suggestion.ServerSuggestionProvider;
import de.markusbordihn.easynpc.data.npc.NPCEntityMetadata;
import de.markusbordihn.easynpc.data.npc.NPCRemovalReason;
import de.markusbordihn.easynpc.data.npc.SavedNPCEntityEntry;
import de.markusbordihn.easynpc.data.saveddata.NPCEntityData;
import de.markusbordihn.easynpc.entity.easynpc.EasyNPC;
import java.util.EnumSet;
import java.util.Optional;
import java.util.Set;
import java.util.UUID;
import java.util.concurrent.CompletableFuture;
import net.minecraft.commands.CommandSourceStack;
import net.minecraft.commands.Commands;
import net.minecraft.commands.arguments.UuidArgument;
import net.minecraft.core.registries.Registries;
import net.minecraft.nbt.CompoundTag;
import net.minecraft.nbt.ListTag;
import net.minecraft.network.chat.Component;
import net.minecraft.resources.Identifier;
import net.minecraft.resources.ResourceKey;
import net.minecraft.server.MinecraftServer;
import net.minecraft.server.level.ServerLevel;
import net.minecraft.server.level.ServerPlayer;
import net.minecraft.server.permissions.Permissions;
import net.minecraft.world.entity.Entity;
import net.minecraft.world.phys.Vec3;

public class TeleportCommand extends Command {

  private static final String NPC_UUID_ARG = "npc_uuid";
  private static final String POSITION_TAG = "Pos";
  private static final Set<NPCRemovalReason> IN_WORLD_REMOVAL_REASONS =
      EnumSet.of(
          NPCRemovalReason.NONE,
          NPCRemovalReason.UNLOADED_TO_CHUNK,
          NPCRemovalReason.CHANGED_DIMENSION);

  private TeleportCommand() {}

  public static ArgumentBuilder<CommandSourceStack, ?> register() {
    return Commands.literal("teleport")
        .then(
            Commands.argument(NPC_UUID_ARG, UuidArgument.uuid())
                .suggests(ServerSuggestionProvider.of(TeleportCommand::suggestTeleportTargets))
                .executes(context ->
                    teleportToNPC(
                        context.getSource(), UuidArgument.getUuid(context, NPC_UUID_ARG))));
  }

  private static int teleportToNPC(CommandSourceStack context, UUID npcUUID)
      throws CommandSyntaxException {
    ServerPlayer serverPlayer = context.getPlayerOrException();
    Optional<NPCEntityMetadata> entityMetadata =
        NPCEntityData.get()
            .getMetadata(npcUUID)
            .filter(metadata -> isTeleportTarget(context, serverPlayer, metadata));
    if (entityMetadata.isEmpty()) {
      return sendFailureMessage(context, "No Easy NPC found to teleport to with UUID " + npcUUID);
    }

    Entity loadedNPC = findLoadedNPC(context.getServer(), npcUUID);
    if (loadedNPC != null && loadedNPC.level() instanceof ServerLevel npcLevel) {
      teleport(serverPlayer, npcLevel, loadedNPC.position());
      return sendSuccessMessage(context, "Teleported to " + loadedNPC.getName().getString());
    }

    ServerLevel savedLevel = getLevel(context.getServer(), entityMetadata.get().dimension());
    Optional<Vec3> savedPosition =
        NPCEntityData.get()
            .getEntry(npcUUID)
            .map(SavedNPCEntityEntry::npcData)
            .flatMap(TeleportCommand::getSavedPosition);
    if (savedLevel == null || savedPosition.isEmpty()) {
      return sendFailureMessage(context, "Unknown position of Easy NPC " + npcUUID);
    }

    teleport(serverPlayer, savedLevel, savedPosition.get());
    return sendSuccessMessage(
        context, "Teleported to the last saved position of Easy NPC " + npcUUID);
  }

  private static boolean isTeleportTarget(
      CommandSourceStack context, ServerPlayer serverPlayer, NPCEntityMetadata entityMetadata) {
    return IN_WORLD_REMOVAL_REASONS.contains(entityMetadata.removalReason())
        && (context.permissions().hasPermission(Permissions.COMMANDS_GAMEMASTER)
            || serverPlayer.getUUID().equals(entityMetadata.ownerUUID()));
  }

  private static Entity findLoadedNPC(MinecraftServer server, UUID npcUUID) {
    for (ServerLevel serverLevel : server.getAllLevels()) {
      Entity entity = serverLevel.getEntity(npcUUID);
      if (entity instanceof EasyNPC<?>) {
        return entity;
      }
    }
    return null;
  }

  private static ServerLevel getLevel(MinecraftServer server, String dimension) {
    if (dimension == null) {
      return null;
    }

    Identifier dimensionLocation = Identifier.tryParse(dimension);
    if (dimensionLocation == null) {
      return null;
    }

    return server.getLevel(ResourceKey.create(Registries.DIMENSION, dimensionLocation));
  }

  private static Optional<Vec3> getSavedPosition(CompoundTag npcData) {
    ListTag positionTag = npcData.getListOrEmpty(POSITION_TAG);
    if (positionTag.size() != 3) {
      return Optional.empty();
    }

    return Optional.of(
        new Vec3(
            positionTag.getDoubleOr(0, 0.0D),
            positionTag.getDoubleOr(1, 0.0D),
            positionTag.getDoubleOr(2, 0.0D)));
  }

  private static void teleport(ServerPlayer serverPlayer, ServerLevel serverLevel, Vec3 position) {
    serverPlayer.teleportTo(
        serverLevel,
        position.x(),
        position.y(),
        position.z(),
        Set.of(),
        serverPlayer.getYRot(),
        serverPlayer.getXRot(),
        true);
  }

  private static CompletableFuture<Suggestions> suggestTeleportTargets(
      CommandContext<CommandSourceStack> context, SuggestionsBuilder suggestionsBuilder) {
    CommandSourceStack source = context.getSource();
    ServerPlayer serverPlayer = source.getPlayer();
    if (serverPlayer == null) {
      return suggestionsBuilder.buildFuture();
    }

    String remainingInput = suggestionsBuilder.getRemainingLowerCase();
    NPCEntityData.get()
        .getAllMetadata()
        .forEach((npcUUID, entityMetadata) -> {
          String npcUUIDText = npcUUID.toString();
          if (npcUUIDText.startsWith(remainingInput)
              && isTeleportTarget(source, serverPlayer, entityMetadata)) {
            String npcLocation = entityMetadata.entityType() + " in " + entityMetadata.dimension();
            suggestionsBuilder.suggest(npcUUIDText, Component.literal(npcLocation));
          }
        });
    return suggestionsBuilder.buildFuture();
  }
}
