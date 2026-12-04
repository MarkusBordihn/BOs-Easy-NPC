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

package de.markusbordihn.easynpc.configui.network.message.server;

import de.markusbordihn.easynpc.config.SecurityConfig;
import de.markusbordihn.easynpc.data.action.ActionDataEntry;
import de.markusbordihn.easynpc.data.action.ActionDataSet;
import de.markusbordihn.easynpc.data.dialog.DialogButtonEntry;
import de.markusbordihn.easynpc.data.dialog.DialogDataEntry;
import de.markusbordihn.easynpc.data.dialog.DialogDataSet;
import de.markusbordihn.easynpc.data.preset.PresetType;
import de.markusbordihn.easynpc.entity.easynpc.EasyNPC;
import de.markusbordihn.easynpc.entity.easynpc.data.ActionEventDataCapable;
import de.markusbordihn.easynpc.security.CommandPermissionLevel;
import de.markusbordihn.easynpc.security.CommandSecurity;
import de.markusbordihn.easynpc.security.FeatureSecurity;
import de.markusbordihn.easynpc.security.NpcFeature;
import de.markusbordihn.easynpc.security.NpcSecurityRole;
import de.markusbordihn.easynpc.security.SecurityManager;
import java.util.LinkedHashSet;
import java.util.Set;
import net.minecraft.server.level.ServerPlayer;
import org.apache.logging.log4j.LogManager;
import org.apache.logging.log4j.Logger;

class MessageSecurity {

  private static final Logger log = LogManager.getLogger(MessageSecurity.class);

  private MessageSecurity() {}

  static boolean checkFeatureAccess(
      ServerPlayer serverPlayer, EasyNPC<?> easyNPC, NpcFeature feature, String action) {
    if (FeatureSecurity.checkFeatureAccess(serverPlayer, easyNPC, feature).allowed()) {
      return true;
    }

    logBlockedFeature(action, easyNPC, serverPlayer, feature);
    return false;
  }

  static boolean checkActorFeatureAccess(
      ServerPlayer serverPlayer, NpcFeature feature, String action) {
    if (FeatureSecurity.checkActorFeatureAccess(serverPlayer, feature).allowed()) {
      return true;
    }

    logBlockedFeature(action, null, serverPlayer, feature);
    return false;
  }

  static CommandPermissionLevel resolveActionAuthority(
      EasyNPC<?> easyNPC, ServerPlayer serverPlayer) {
    ActionEventDataCapable<?> actionEventData = easyNPC.getEasyNPCActionEventData();
    if (actionEventData == null) {
      log.error("Invalid action data for {} from {}", easyNPC, serverPlayer);
      return null;
    }

    CommandPermissionLevel permissionLevel =
        SecurityManager.getActionAuthority(easyNPC, serverPlayer);
    log.debug(
        "Update owner permission level from {} to {} for {} from {}",
        actionEventData.getActionCommandPermissionLevel(),
        permissionLevel,
        easyNPC,
        serverPlayer);
    return permissionLevel;
  }

  static ActionDataSet sanitizeActionDataSet(
      ActionDataSet dataSet,
      EasyNPC<?> easyNPC,
      ServerPlayer serverPlayer,
      CommandPermissionLevel ceiling) {
    if (dataSet == null) {
      return null;
    }

    ActionDataSet sanitized = new ActionDataSet();
    for (ActionDataEntry entry : dataSet.getEntries()) {
      NpcFeature feature = FeatureSecurity.getFeature(entry.actionDataType());
      if (feature != null
          && !FeatureSecurity.checkFeatureAccess(serverPlayer, easyNPC, feature).allowed()) {
        log.warn(
            "Blocked action type {} for {} from {} because feature {} requires role {} but actor role is {}. Adjust security.cfg key {} to change this.",
            entry.actionDataType(),
            easyNPC,
            serverPlayer,
            feature.displayName(),
            SecurityConfig.getRequiredRole(feature),
            getActorRole(serverPlayer),
            getFeatureConfigKey(feature));
        return null;
      }

      CommandPermissionLevel clamped =
          CommandPermissionLevel.min(entry.commandPermissionLevel(), ceiling);
      if (clamped != entry.commandPermissionLevel()) {
        sanitized.add(entry.withPermissionLevel(clamped.minecraftLevel()));
      } else {
        sanitized.add(entry);
      }
    }

    return sanitized;
  }

  static DialogButtonEntry sanitizeDialogButtonEntry(
      DialogButtonEntry dialogButtonEntry,
      EasyNPC<?> easyNPC,
      ServerPlayer serverPlayer,
      CommandPermissionLevel ceiling) {
    if (dialogButtonEntry == null) {
      return null;
    }

    ActionDataSet sanitizedActionDataSet =
        sanitizeActionDataSet(dialogButtonEntry.actionDataSet(), easyNPC, serverPlayer, ceiling);
    return sanitizedActionDataSet != null
        ? dialogButtonEntry.withActionDataSet(sanitizedActionDataSet)
        : null;
  }

  static DialogDataEntry sanitizeDialogDataEntry(
      DialogDataEntry dialogDataEntry,
      EasyNPC<?> easyNPC,
      ServerPlayer serverPlayer,
      CommandPermissionLevel ceiling) {
    if (dialogDataEntry == null) {
      return null;
    }

    Set<DialogButtonEntry> sanitizedButtons = new LinkedHashSet<>();
    for (DialogButtonEntry dialogButtonEntry : dialogDataEntry.getDialogButtons()) {
      DialogButtonEntry sanitizedButton =
          sanitizeDialogButtonEntry(dialogButtonEntry, easyNPC, serverPlayer, ceiling);
      if (sanitizedButton == null) {
        return null;
      }

      sanitizedButtons.add(sanitizedButton);
    }

    dialogDataEntry.setDialogButtons(sanitizedButtons);
    return dialogDataEntry;
  }

  static DialogDataSet sanitizeDialogDataSet(
      DialogDataSet dialogDataSet,
      EasyNPC<?> easyNPC,
      ServerPlayer serverPlayer,
      CommandPermissionLevel ceiling) {
    if (dialogDataSet == null) {
      return null;
    }

    for (DialogDataEntry dialogDataEntry : dialogDataSet.getDialogsByLabel()) {
      if (sanitizeDialogDataEntry(dialogDataEntry, easyNPC, serverPlayer, ceiling) == null) {
        return null;
      }
    }

    return dialogDataSet;
  }

  static boolean checkPresetFeatureAccess(
      ServerPlayer serverPlayer, EasyNPC<?> easyNPC, PresetType presetType, String action) {
    NpcFeature feature = getPresetFeature(presetType);
    return feature == null || checkFeatureAccess(serverPlayer, easyNPC, feature, action);
  }

  private static NpcFeature getPresetFeature(PresetType presetType) {
    if (presetType == null) {
      return null;
    }

    return switch (presetType) {
      case CUSTOM -> NpcFeature.CUSTOM_PRESET;
      case DEFAULT -> NpcFeature.DEFAULT_PRESET_IMPORT;
      case LOCAL -> NpcFeature.LOCAL_PRESET;
      case WORLD -> NpcFeature.WORLD_PRESET;
      case DATA -> null;
    };
  }

  private static void logBlockedFeature(
      String action, EasyNPC<?> easyNPC, ServerPlayer serverPlayer, NpcFeature feature) {
    String target = easyNPC != null ? " for " + easyNPC : "";
    if (feature == null) {
      log.warn(
          "Blocked {}{} from {} because the feature security context is invalid.",
          action,
          target,
          serverPlayer);
      return;
    }

    log.warn(
        "Blocked {}{} from {} because feature {} requires role {} but actor role is {}. Adjust security.cfg key {} to change this.",
        action,
        target,
        serverPlayer,
        feature.displayName(),
        SecurityConfig.getRequiredRole(feature),
        getActorRole(serverPlayer),
        getFeatureConfigKey(feature));
  }

  private static NpcSecurityRole getActorRole(ServerPlayer serverPlayer) {
    return FeatureSecurity.getRole(CommandSecurity.getActorContext(serverPlayer));
  }

  private static String getFeatureConfigKey(NpcFeature feature) {
    return "feature." + feature.name();
  }
}
