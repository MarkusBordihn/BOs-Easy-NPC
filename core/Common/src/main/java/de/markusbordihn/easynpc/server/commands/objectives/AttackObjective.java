package de.markusbordihn.easynpc.server.commands.objectives;

import com.mojang.brigadier.builder.ArgumentBuilder;
import com.mojang.brigadier.suggestion.SuggestionProvider;
import de.markusbordihn.easynpc.api.handler.EasyNPCObjectiveHandler;
import de.markusbordihn.easynpc.commands.Command;
import de.markusbordihn.easynpc.commands.arguments.EasyNPCArgument;
import de.markusbordihn.easynpc.commands.suggestion.ServerSuggestionProvider;
import de.markusbordihn.easynpc.data.objective.ObjectiveDataEntry;
import de.markusbordihn.easynpc.data.objective.ObjectiveGroup;
import de.markusbordihn.easynpc.data.objective.ObjectiveType;
import de.markusbordihn.easynpc.data.objective.factory.BuiltInObjectiveFactories;
import de.markusbordihn.easynpc.entity.easynpc.EasyNPC;
import de.markusbordihn.easynpc.entity.easynpc.data.ObjectiveDataCapable;
import java.util.Arrays;
import java.util.EnumSet;
import java.util.LinkedHashMap;
import java.util.Locale;
import java.util.Map;
import java.util.Set;
import java.util.stream.Collectors;
import java.util.stream.Stream;
import net.minecraft.commands.CommandSourceStack;
import net.minecraft.commands.Commands;
import net.minecraft.commands.arguments.StringArgument;
import net.minecraft.commands.suggestions.SuggestionContext;

public class AttackObjective extends Command {

  private static final String OBJECTIVE_NAME = "attack";
  private static final String TARGET_ARGUMENT = "target";
  private static final String TYPE_ARGUMENT = "type";
  private static final String ATTACK_TYPE_PREFIX = "ATTACK_";
  private static final Set<ObjectiveType> ATTACK_TYPE_OPTIONS =
      Stream.concat(ObjectiveGroup.ATTACK_TYPE.stream(), ObjectiveGroup.ATTACK_MODIFIER.stream())
          .collect(Collectors.toCollection(() -> EnumSet.noneOf(ObjectiveType.class)));

  private static final Map<ObjectiveType, ProtectionObjective> PROTECTION_OBJECTIVES =
      new LinkedHashMap<>();
  private static final SuggestionProvider<CommandSourceStack> SUGGEST_ATTACK_TARGETS =
      (context, builder) ->
          SuggestionContext.suggest(
              Arrays.stream(ObjectiveType.values())
                  .filter(BuiltInObjectiveFactories::isTargetObjective)
                  .map(AttackObjective::getFriendlyTargetName)
                  .collect(Collectors.toList()),
              builder);
  private static final SuggestionProvider<CommandSourceStack> SUGGEST_ATTACK_TYPES =
      (context, builder) ->
          SuggestionContext.suggest(
              ATTACK_TYPE_OPTIONS.stream().map(ObjectiveType::getFriendlyName), builder);
  private static final SuggestionProvider<CommandSourceStack> SUGGEST_ATTACK_TYPE_LIST =
      (context, builder) ->
          SuggestionContext.suggest(
              ATTACK_TYPE_OPTIONS.stream().map(ObjectiveType::getFriendlyName),
              builder.createOffset(
                  builder.getStart() + builder.getRemaining().lastIndexOf(' ') + 1));

  static {
    PROTECTION_OBJECTIVES.put(
        ObjectiveType.OWNER_HURT_BY_TARGET,
        new ProtectionObjective("protect_owner", "Protect Owner"));
    PROTECTION_OBJECTIVES.put(
        ObjectiveType.OWNER_HURT_TARGET, new ProtectionObjective("assist_owner", "Assist Owner"));
    PROTECTION_OBJECTIVES.put(
        ObjectiveType.HURT_BY_TARGET, new ProtectionObjective("defend_self", "Defend Self"));
    PROTECTION_OBJECTIVES.put(
        ObjectiveType.FACTION_HURT_BY_TARGET,
        new ProtectionObjective("defend_faction", "Defend Faction"));
  }

  private AttackObjective() {}

  public static ArgumentBuilder<CommandSourceStack, ?> registerRemove() {
    return Commands.literal(OBJECTIVE_NAME)
        .then(
            Commands.literal("type")
                .then(
                    Commands.argument(TYPE_ARGUMENT, StringArgument.word())
                        .suggests(ServerSuggestionProvider.of(SUGGEST_ATTACK_TYPES))
                        .executes(context ->
                            removeAttackTypeObjective(
                                context.getSource(),
                                EasyNPCArgument.getEntityWithAccess(context, NPC_TARGET_ARG),
                                StringArgument.getString(context, TYPE_ARGUMENT)))))
        .then(
            Commands.literal("target")
                .then(
                    Commands.argument(TARGET_ARGUMENT, StringArgument.word())
                        .suggests(ServerSuggestionProvider.of(SUGGEST_ATTACK_TARGETS))
                        .executes(context ->
                            removeAttackTargetObjective(
                                context.getSource(),
                                EasyNPCArgument.getEntityWithAccess(context, NPC_TARGET_ARG),
                                StringArgument.getString(context, TARGET_ARGUMENT)))))
        .executes(context ->
            remove(
                context.getSource(), EasyNPCArgument.getEntityWithAccess(context, NPC_TARGET_ARG)));
  }

  public static ArgumentBuilder<CommandSourceStack, ?> registerList() {
    return Commands.literal(OBJECTIVE_NAME)
        .then(
            Commands.literal("target")
                .executes(context ->
                    list(
                        context.getSource(),
                        EasyNPCArgument.getEntityWithAccess(context, NPC_TARGET_ARG))))
        .executes(context ->
            list(
                context.getSource(), EasyNPCArgument.getEntityWithAccess(context, NPC_TARGET_ARG)));
  }

  public static ArgumentBuilder<CommandSourceStack, ?> registerSet() {
    return Commands.literal(OBJECTIVE_NAME)
        .then(
            Commands.literal("type")
                .then(
                    Commands.argument(TYPE_ARGUMENT, StringArgument.greedyString())
                        .suggests(ServerSuggestionProvider.of(SUGGEST_ATTACK_TYPE_LIST))
                        .executes(context ->
                            setAttackTypeObjectives(
                                context.getSource(),
                                EasyNPCArgument.getEntityWithAccess(context, NPC_TARGET_ARG),
                                StringArgument.getString(context, TYPE_ARGUMENT)))))
        .then(
            Commands.literal("target")
                .then(
                    Commands.argument(TARGET_ARGUMENT, StringArgument.word())
                        .suggests(ServerSuggestionProvider.of(SUGGEST_ATTACK_TARGETS))
                        .executes(context ->
                            setAttackTargetObjective(
                                context.getSource(),
                                EasyNPCArgument.getEntityWithAccess(context, NPC_TARGET_ARG),
                                StringArgument.getString(context, TARGET_ARGUMENT)))))
        .executes(context -> set(context.getSource()));
  }

  public static int remove(CommandSourceStack context, EasyNPC<?> easyNPC) {
    ObjectiveDataCapable<?> objectiveData = easyNPC.getEasyNPCObjectiveData();
    if (objectiveData == null || !objectiveData.hasObjectives()) {
      return sendFailureMessageNoObjectiveData(context, easyNPC);
    }

    boolean removedAny = false;
    for (ObjectiveType objectiveType : ObjectiveType.values()) {
      if (BuiltInObjectiveFactories.isTargetObjective(objectiveType)
          || ATTACK_TYPE_OPTIONS.contains(objectiveType)) {
        if (EasyNPCObjectiveHandler.removeObjective(easyNPC, objectiveType)) {
          removedAny = true;
        }
      }
    }

    if (removedAny) {
      return sendSuccessMessage(context, "Removed all attack objectives for " + nameOf(easyNPC));
    } else {
      return sendFailureMessage(context, "No attack objectives found for " + nameOf(easyNPC));
    }
  }

  public static int removeAttackTargetObjective(
      CommandSourceStack context, EasyNPC<?> easyNPC, String targetName) {
    ObjectiveType objectiveType = getObjectiveTypeFromFriendlyName(targetName);
    if (objectiveType == null) {
      return sendFailureMessage(context, "Unknown attack target type: " + targetName);
    }

    ObjectiveDataCapable<?> objectiveData = getAttackObjectiveData(context, easyNPC);
    if (objectiveData == null) {
      return Command.FAILURE;
    }

    if (!EasyNPCObjectiveHandler.removeObjective(easyNPC, objectiveType)) {
      return sendFailureMessage(
          context, "Error removing attack target " + targetName + " for " + nameOf(easyNPC));
    }

    return sendSuccessMessage(
        context, "Removed attack target " + targetName + " for " + nameOf(easyNPC));
  }

  public static int list(CommandSourceStack context, EasyNPC<?> easyNPC) {
    ObjectiveDataCapable<?> objectiveData = easyNPC.getEasyNPCObjectiveData();
    if (objectiveData == null || !objectiveData.hasObjectives()) {
      return sendFailureMessageNoObjectiveData(context, easyNPC);
    }

    String attackTypes =
        ATTACK_TYPE_OPTIONS.stream()
            .filter(objectiveData::hasObjective)
            .map(ObjectiveType::getFriendlyName)
            .collect(Collectors.joining(", "));
    sendSuccessMessage(
        context,
        "Attack types for "
            + nameOf(easyNPC)
            + ": "
            + (attackTypes.isEmpty() ? "none" : attackTypes));
    sendSuccessMessage(context, "Attack targets for " + nameOf(easyNPC) + ":");

    for (ObjectiveType objectiveType : ObjectiveType.values()) {
      if (BuiltInObjectiveFactories.isTargetObjective(objectiveType)
          && !PROTECTION_OBJECTIVES.containsKey(objectiveType)) {
        objectiveData
            .getObjectiveEntry(objectiveType)
            .ifPresent(objective ->
                sendSuccessMessage(context, "> " + getFriendlyTargetName(objective.getType())));
      }
    }

    for (Map.Entry<ObjectiveType, ProtectionObjective> protectionEntry :
        PROTECTION_OBJECTIVES.entrySet()) {
      objectiveData
          .getObjectiveEntry(protectionEntry.getKey())
          .ifPresent(objective ->
              sendSuccessMessage(
                  context,
                  "> "
                      + protectionEntry.getValue().friendlyName()
                      + " ("
                      + protectionEntry.getValue().label()
                      + ")"));
    }

    return Command.SINGLE_SUCCESS;
  }

  public static int set(CommandSourceStack context) {
    return sendSuccessMessage(
        context,
        "Usage: /objective set attack target <target_type>"
            + " or /objective set attack type <attack_type> [<attack_type> ...]");
  }

  public static int setAttackTypeObjectives(
      CommandSourceStack context, EasyNPC<?> easyNPC, String typeNames) {
    Set<ObjectiveType> attackTypes = EnumSet.noneOf(ObjectiveType.class);
    for (String typeName : typeNames.trim().split("\\s+")) {
      ObjectiveType attackType = getAttackTypeFromName(typeName);
      if (attackType == null) {
        return sendFailureMessage(context, "Unknown attack type: " + typeName);
      }
      attackTypes.add(attackType);
    }

    if (ObjectiveGroup.ATTACK_MODIFIER.containsAll(attackTypes)) {
      return sendFailureMessage(
          context,
          "Attack type "
              + ObjectiveType.SMART_ATTACK.getFriendlyName()
              + " needs at least one other attack type!");
    }

    if (attackTypes.contains(ObjectiveType.MELEE_ATTACK)
        && attackTypes.contains(ObjectiveType.ZOMBIE_ATTACK)) {
      return sendFailureMessage(
          context,
          "Attack types "
              + ObjectiveType.MELEE_ATTACK.getFriendlyName()
              + " and "
              + ObjectiveType.ZOMBIE_ATTACK.getFriendlyName()
              + " cannot be combined!");
    }

    if (getObjectiveData(context, easyNPC) == null) {
      return Command.FAILURE;
    }

    for (ObjectiveType otherAttackType : ATTACK_TYPE_OPTIONS) {
      if (!attackTypes.contains(otherAttackType)) {
        EasyNPCObjectiveHandler.removeObjective(easyNPC, otherAttackType);
      }
    }

    for (ObjectiveType attackType : attackTypes) {
      if (!EasyNPCObjectiveHandler.addObjective(easyNPC, new ObjectiveDataEntry(attackType))) {
        return sendFailureMessage(
            context, "Error setting attack type " + attackType.getFriendlyName() + "!");
      }
    }

    String attackTypeNames =
        attackTypes.stream().map(ObjectiveType::getFriendlyName).collect(Collectors.joining(", "));
    return sendSuccessMessage(
        context, "Set attack types " + attackTypeNames + " for " + nameOf(easyNPC));
  }

  public static int removeAttackTypeObjective(
      CommandSourceStack context, EasyNPC<?> easyNPC, String typeName) {
    ObjectiveType attackType = getAttackTypeFromName(typeName);
    if (attackType == null) {
      return sendFailureMessage(context, "Unknown attack type: " + typeName);
    }

    if (getObjectiveData(context, easyNPC) == null) {
      return Command.FAILURE;
    }

    if (!EasyNPCObjectiveHandler.removeObjective(easyNPC, attackType)) {
      return sendFailureMessage(
          context, "Attack type " + typeName + " not set for " + nameOf(easyNPC));
    }

    return sendSuccessMessage(
        context, "Removed attack type " + typeName + " for " + nameOf(easyNPC));
  }

  public static int setAttackTargetObjective(
      CommandSourceStack context, EasyNPC<?> easyNPC, String targetName) {
    ObjectiveType objectiveType = getObjectiveTypeFromFriendlyName(targetName);
    if (objectiveType == null) {
      return sendFailureMessage(context, "Unknown attack target type: " + targetName);
    }

    ObjectiveDataCapable<?> objectiveData = getObjectiveData(context, easyNPC);
    if (objectiveData == null) {
      return Command.FAILURE;
    }

    ObjectiveDataEntry objectiveDataEntry = new ObjectiveDataEntry(objectiveType);
    if (!EasyNPCObjectiveHandler.addObjective(easyNPC, objectiveDataEntry)) {
      return sendFailureMessage(context, "Error adding or updating attack target!");
    }

    return sendSuccessMessage(
        context, "Attack target " + targetName + " added for " + nameOf(easyNPC));
  }

  private static ObjectiveDataCapable<?> getObjectiveData(
      CommandSourceStack context, EasyNPC<?> easyNPC) {
    ObjectiveDataCapable<?> objectiveData = easyNPC.getEasyNPCObjectiveData();
    if (objectiveData == null || !objectiveData.hasObjectives()) {
      sendFailureMessageNoObjectiveData(context, easyNPC);
      return null;
    }

    return objectiveData;
  }

  private static ObjectiveDataCapable<?> getAttackObjectiveData(
      CommandSourceStack context, EasyNPC<?> easyNPC) {
    ObjectiveDataCapable<?> objectiveData = getObjectiveData(context, easyNPC);
    if (objectiveData == null) {
      return null;
    }

    boolean hasAnyAttackObjective = false;
    for (ObjectiveType objectiveType : ObjectiveType.values()) {
      if (BuiltInObjectiveFactories.isTargetObjective(objectiveType)) {
        if (objectiveData.hasObjective(objectiveType)) {
          hasAnyAttackObjective = true;
          break;
        }
      }
    }

    if (!hasAnyAttackObjective) {
      sendFailureMessageNoObjectiveData(context, easyNPC, "attack");
      return null;
    }

    return objectiveData;
  }

  private static String getFriendlyTargetName(ObjectiveType objectiveType) {
    if (objectiveType == null) {
      return "";
    }

    ProtectionObjective protectionObjective = PROTECTION_OBJECTIVES.get(objectiveType);
    if (protectionObjective != null) {
      return protectionObjective.friendlyName();
    }

    if (objectiveType.name().startsWith(ATTACK_TYPE_PREFIX)) {
      return objectiveType.name().substring(ATTACK_TYPE_PREFIX.length()).toLowerCase(Locale.ROOT);
    }

    return objectiveType.getObjectiveName();
  }

  private static ObjectiveType getObjectiveTypeFromFriendlyName(String targetName) {
    if (targetName == null || targetName.isEmpty()) {
      return null;
    }

    String friendlyTargetName = targetName.toLowerCase(Locale.ROOT);
    for (Map.Entry<ObjectiveType, ProtectionObjective> protectionEntry :
        PROTECTION_OBJECTIVES.entrySet()) {
      if (protectionEntry.getValue().friendlyName().equals(friendlyTargetName)) {
        return protectionEntry.getKey();
      }
    }

    String attackTypeName = ATTACK_TYPE_PREFIX + friendlyTargetName.toUpperCase(Locale.ROOT);
    try {
      return ObjectiveType.valueOf(attackTypeName);
    } catch (IllegalArgumentException e) {
      return null;
    }
  }

  private static ObjectiveType getAttackTypeFromName(String typeName) {
    for (ObjectiveType attackType : ATTACK_TYPE_OPTIONS) {
      if (attackType.getFriendlyName().equalsIgnoreCase(typeName)) {
        return attackType;
      }
    }

    return null;
  }

  private record ProtectionObjective(String friendlyName, String label) {}
}
