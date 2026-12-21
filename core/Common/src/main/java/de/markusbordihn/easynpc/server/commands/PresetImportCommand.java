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
import com.mojang.brigadier.builder.RequiredArgumentBuilder;
import com.mojang.brigadier.context.CommandContext;
import com.mojang.brigadier.suggestion.SuggestionProvider;
import de.markusbordihn.easynpc.commands.Command;
import de.markusbordihn.easynpc.commands.suggestion.PresetSuggestions;
import de.markusbordihn.easynpc.commands.suggestion.ServerSuggestionProvider;
import de.markusbordihn.easynpc.data.preset.PresetType;
import de.markusbordihn.easynpc.handler.PresetFeedback;
import de.markusbordihn.easynpc.handler.PresetHandler;
import de.markusbordihn.easynpc.handler.PresetImportResult;
import de.markusbordihn.easynpc.security.ActorSecurityContext;
import de.markusbordihn.easynpc.security.CommandSecurity;
import java.util.List;
import java.util.UUID;
import net.minecraft.commands.CommandSourceStack;
import net.minecraft.commands.Commands;
import net.minecraft.commands.arguments.EntityArgument;
import net.minecraft.commands.arguments.IdentifierArgument;
import net.minecraft.commands.arguments.StringArgument;
import net.minecraft.commands.arguments.UuidArgument;
import net.minecraft.commands.arguments.coordinates.Coordinates;
import net.minecraft.commands.arguments.coordinates.Vec3Argument;
import net.minecraft.network.chat.Component;
import net.minecraft.resources.Identifier;
import net.minecraft.server.level.ServerPlayer;
import net.minecraft.world.phys.Vec3;

class PresetImportCommand extends Command {

  private static final String CONFIRM_ARG = "confirm";
  private static final String CUSTOM_ARG = "custom";
  private static final String DATA_ARG = "data";
  private static final String DEFAULT_ARG = "default";
  private static final String IMPORT_ARG = "import";
  private static final String IMPORT_NEW_ARG = "import_new";
  private static final String IMPORT_WITH_OWNER_ARG = "import_with_owner";
  private static final String LOCAL_ARG = "local";
  private static final String LOCATION_ARG = "location";
  private static final String MATCHING_ARG = "matching";
  private static final String PATTERN_ARG = "pattern";
  private static final String PRESET_ARG = "preset";
  private static final String UUID_ARG = "uuid";
  private static final String WORLD_ARG = "world";

  private PresetImportCommand() {}

  static ArgumentBuilder<CommandSourceStack, ?> register() {
    return Commands.literal(IMPORT_ARG)
        .then(
            Commands.literal(LOCAL_ARG).executes(context -> importLocalPreset(context.getSource())))
        .then(importBranch(PresetType.CUSTOM, CUSTOM_ARG, PresetSuggestions::suggestCustom))
        .then(importBranch(PresetType.DATA, DATA_ARG, PresetSuggestions::suggestData))
        .then(importBranch(PresetType.DEFAULT, DEFAULT_ARG, PresetSuggestions::suggestDefault))
        .then(importBranch(PresetType.WORLD, WORLD_ARG, PresetSuggestions::suggestWorld));
  }

  static ArgumentBuilder<CommandSourceStack, ?> registerNew() {
    return Commands.literal(IMPORT_NEW_ARG)
        .then(importNewBranch(PresetType.CUSTOM, CUSTOM_ARG, PresetSuggestions::suggestCustom))
        .then(importNewBranch(PresetType.DATA, DATA_ARG, PresetSuggestions::suggestData))
        .then(importNewBranch(PresetType.DEFAULT, DEFAULT_ARG, PresetSuggestions::suggestDefault))
        .then(importNewBranch(PresetType.WORLD, WORLD_ARG, PresetSuggestions::suggestWorld));
  }

  static ArgumentBuilder<CommandSourceStack, ?> registerWithOwner() {
    return Commands.literal(IMPORT_WITH_OWNER_ARG)
        .then(
            importWithOwnerBranch(PresetType.CUSTOM, CUSTOM_ARG, PresetSuggestions::suggestCustom))
        .then(importWithOwnerBranch(PresetType.DATA, DATA_ARG, PresetSuggestions::suggestData))
        .then(
            importWithOwnerBranch(
                PresetType.DEFAULT, DEFAULT_ARG, PresetSuggestions::suggestDefault))
        .then(importWithOwnerBranch(PresetType.WORLD, WORLD_ARG, PresetSuggestions::suggestWorld));
  }

  private static ArgumentBuilder<CommandSourceStack, ?> importBranch(
      PresetType presetType,
      String presetLiteral,
      SuggestionProvider<CommandSourceStack> suggestions) {
    return Commands.literal(presetLiteral)
        .then(matchingBranch(presetType, true))
        .then(
            Commands.argument(PRESET_ARG, IdentifierArgument.id())
                .suggests(ServerSuggestionProvider.of(suggestions))
                .executes(
                    context -> importPreset(context, presetType, presetLiteral, null, null, null))
                .then(
                    Commands.argument(LOCATION_ARG, Vec3Argument.vec3())
                        .executes(context ->
                            importPreset(
                                context,
                                presetType,
                                presetLiteral,
                                getPosition(context),
                                null,
                                null))
                        .then(
                            Commands.argument(UUID_ARG, UuidArgument.uuid())
                                .executes(context ->
                                    importPreset(
                                        context,
                                        presetType,
                                        presetLiteral,
                                        getPosition(context),
                                        UuidArgument.getUuid(context, UUID_ARG),
                                        null)))));
  }

  private static ArgumentBuilder<CommandSourceStack, ?> importNewBranch(
      PresetType presetType,
      String presetLiteral,
      SuggestionProvider<CommandSourceStack> suggestions) {
    return Commands.literal(presetLiteral)
        .then(matchingBranch(presetType, false))
        .then(
            Commands.argument(PRESET_ARG, IdentifierArgument.id())
                .suggests(ServerSuggestionProvider.of(suggestions))
                .executes(context ->
                    importPreset(
                        context, presetType, presetLiteral, null, UUID.randomUUID(), null))
                .then(
                    Commands.argument(LOCATION_ARG, Vec3Argument.vec3())
                        .executes(context ->
                            importPreset(
                                context,
                                presetType,
                                presetLiteral,
                                getPosition(context),
                                UUID.randomUUID(),
                                null))));
  }

  private static ArgumentBuilder<CommandSourceStack, ?> importWithOwnerBranch(
      PresetType presetType,
      String presetLiteral,
      SuggestionProvider<CommandSourceStack> suggestions) {
    return Commands.literal(presetLiteral)
        .then(
            Commands.argument(PRESET_ARG, IdentifierArgument.id())
                .suggests(ServerSuggestionProvider.of(suggestions))
                .then(
                    Commands.argument(PLAYER_ARG, EntityArgument.player())
                        .then(
                            Commands.argument(LOCATION_ARG, Vec3Argument.vec3())
                                .executes(context ->
                                    importPreset(
                                        context,
                                        presetType,
                                        presetLiteral,
                                        getPosition(context),
                                        UUID.randomUUID(),
                                        EntityArgument.getPlayer(context, PLAYER_ARG))))));
  }

  private static ArgumentBuilder<CommandSourceStack, ?> matchingBranch(
      PresetType presetType, boolean keepIdentity) {
    RequiredArgumentBuilder<CommandSourceStack, String> patternArgument =
        Commands.argument(PATTERN_ARG, StringArgument.string())
            .executes(context -> importMatching(context, presetType, keepIdentity, false, false))
            .then(
                Commands.literal(CONFIRM_ARG)
                    .executes(
                        context -> importMatching(context, presetType, keepIdentity, false, true)));
    if (!keepIdentity) {
      patternArgument.then(
          Commands.argument(LOCATION_ARG, Vec3Argument.vec3())
              .executes(context -> importMatching(context, presetType, keepIdentity, true, false))
              .then(
                  Commands.literal(CONFIRM_ARG)
                      .executes(context ->
                          importMatching(context, presetType, keepIdentity, true, true))));
    }

    return Commands.literal(MATCHING_ARG).then(patternArgument);
  }

  private static int importMatching(
      CommandContext<CommandSourceStack> context,
      PresetType presetType,
      boolean keepIdentity,
      boolean withPosition,
      boolean confirmed) {
    Vec3 position = null;
    if (!keepIdentity) {
      position = withPosition ? getPosition(context) : context.getSource().getPosition();
    }

    return PresetBatchImportCommand.importMatching(
        context.getSource(),
        presetType,
        StringArgument.getString(context, PATTERN_ARG),
        position,
        keepIdentity,
        confirmed);
  }

  private static Vec3 getPosition(CommandContext<CommandSourceStack> context) {
    Coordinates coordinates = Vec3Argument.getCoordinates(context, LOCATION_ARG);
    return coordinates.getPosition(context.getSource());
  }

  private static int importLocalPreset(CommandSourceStack context) {
    return sendFailureMessage(
        context, "Importing a local preset from the server is not supported!");
  }

  private static int importPreset(
      CommandContext<CommandSourceStack> context,
      PresetType presetType,
      String presetLiteral,
      Vec3 position,
      UUID uuid,
      ServerPlayer requestedOwner) {
    CommandSourceStack source = context.getSource();
    Identifier preset = IdentifierArgument.getId(context, PRESET_ARG);
    ActorSecurityContext actorSecurityContext = CommandSecurity.getActorContext(source);
    ServerPlayer owner = requestedOwner;
    if (owner == null && actorSecurityContext != null) {
      owner = actorSecurityContext.player();
    }

    PresetImportResult importResult =
        PresetHandler.importPresetWithReport(
            source.getLevel(), presetType, preset, position, uuid, actorSecurityContext, owner);
    for (Component message : PresetFeedback.sanitizationWarnings(List.of(importResult))) {
      source.sendSuccess(() -> message, false);
    }

    if (!importResult.success()) {
      return sendFailureMessage(
          source, "Unable to import " + presetLiteral + " preset " + preset + " !");
    }

    return sendSuccessMessage(
        source,
        "Imported "
            + presetLiteral
            + " preset "
            + preset
            + (position != null ? " at " + position : "")
            + (uuid != null ? " with UUID " + uuid : "")
            + " !");
  }
}
