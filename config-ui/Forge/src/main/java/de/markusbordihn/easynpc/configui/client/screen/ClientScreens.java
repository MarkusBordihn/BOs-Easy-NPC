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

package de.markusbordihn.easynpc.configui.client.screen;

import de.markusbordihn.easynpc.configui.Constants;
import de.markusbordihn.easynpc.configui.client.screen.configuration.actions.BasicActionConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.actions.DialogActionConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.actions.DistanceActionConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.actions.IntervalActionConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.attribute.AbilitiesAttributeConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.attribute.BaseAttributeConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.attribute.BossBarAttributeConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.attribute.CombatAttributeConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.attribute.DisplayAttributeConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.attribute.MiscAttributeConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.attribute.ProjectileAttributeConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.dialog.AdvancedDialogConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.dialog.BasicDialogConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.dialog.NoneDialogConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.dialog.YesNoDialogConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.equipment.EquipmentConfigurationContainerScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.inventory.InventoryConfigurationContainerScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.main.MainConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.model.CobblemonModelConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.model.CustomModelConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.model.DefaultModelConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.model.EasyModelEntitiesModelConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.objective.AttackObjectiveConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.objective.BasicObjectiveConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.objective.FleeObjectiveConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.objective.FollowObjectiveConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.objective.LookObjectiveConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.objective.TargetObjectiveConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.pose.AdvancedPoseConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.pose.BasicPoseConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.pose.CustomPoseConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.pose.DefaultPoseConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.position.DefaultPositionConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.preset.ExportCustomPresetConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.preset.ExportLocalPresetConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.preset.ExportWorldPresetConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.preset.ImportCustomPresetConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.preset.ImportDefaultPresetConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.preset.ImportLocalPresetConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.preset.ImportWorldPresetConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.rotation.DefaultRotationConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.scaling.ScalingConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.skin.AdvancedSkinConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.skin.CustomSkinConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.skin.DefaultSkinConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.skin.PlayerSkinConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.skin.UrlSkinConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.sound.BasicSoundConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.sound.CombatSoundConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.sound.InteractionSoundConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.sound.TradeSoundConfigurationScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.trading.AdvancedTradingConfigurationContainerScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.trading.BasicTradingConfigurationContainerScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.trading.CustomTradingConfigurationContainerScreen;
import de.markusbordihn.easynpc.configui.client.screen.configuration.trading.NoneTradingConfigurationContainerScreen;
import de.markusbordihn.easynpc.configui.client.screen.editor.action.ActionDataEditorContainerScreen;
import de.markusbordihn.easynpc.configui.client.screen.editor.action.ActionDataEntryEditorContainerScreen;
import de.markusbordihn.easynpc.configui.client.screen.editor.condition.ConditionDataEditorContainerScreen;
import de.markusbordihn.easynpc.configui.client.screen.editor.condition.ConditionDataEntryEditorContainerScreen;
import de.markusbordihn.easynpc.configui.client.screen.editor.dialog.DialogButtonEditorScreen;
import de.markusbordihn.easynpc.configui.client.screen.editor.dialog.DialogEditorScreen;
import de.markusbordihn.easynpc.configui.client.screen.editor.dialog.DialogOptionsEditorScreen;
import de.markusbordihn.easynpc.configui.client.screen.editor.dialog.DialogTextEditorScreen;
import de.markusbordihn.easynpc.configui.client.screen.editor.faction.FactionEditorScreen;
import de.markusbordihn.easynpc.configui.client.screen.editor.faction.FactionsEditorScreen;
import de.markusbordihn.easynpc.configui.client.screen.preset.PresetBrowserScreen;
import de.markusbordihn.easynpc.configui.menu.ModMenuTypes;
import de.markusbordihn.easynpc.configui.menu.configuration.ConfigurationMenu;
import de.markusbordihn.easynpc.configui.menu.configuration.equipment.EquipmentConfigurationMenu;
import de.markusbordihn.easynpc.configui.menu.configuration.inventory.InventoryConfigurationMenu;
import de.markusbordihn.easynpc.configui.menu.configuration.trading.AdvancedTradingConfigurationMenu;
import de.markusbordihn.easynpc.configui.menu.configuration.trading.BasicTradingConfigurationMenu;
import de.markusbordihn.easynpc.configui.menu.editor.EditorMenu;
import net.minecraft.client.core.registries.ClientRegistries;
import net.minecraft.client.gui.screens.MenuScreens;
import net.minecraft.client.gui.screens.Screen;
import net.minecraft.client.gui.screens.inventory.MenuAccess;
import net.minecraft.world.inventory.AbstractContainerMenu;
import net.minecraft.world.inventory.MenuType;
import net.minecraftforge.eventbus.api.bus.BusGroup;
import net.minecraftforge.registries.DeferredRegister;
import net.minecraftforge.registries.RegistryObject;
import org.apache.logging.log4j.LogManager;
import org.apache.logging.log4j.Logger;

public class ClientScreens {

  protected static final Logger log = LogManager.getLogger(Constants.LOG_NAME);

  private static final DeferredRegister<MenuScreens.ScreenConstructor<?, ?>> MENU_SCREENS =
      DeferredRegister.create(ClientRegistries.MENU_SCREEN, Constants.MOD_ID);

  protected ClientScreens() {}

  public static void registerScreens(BusGroup modBusGroup) {
    log.info("{} Client Screens ...", Constants.LOG_REGISTER_PREFIX);

    register(
        ModMenuTypes.ABILITIES_ATTRIBUTE_CONFIGURATION_MENU,
        AbilitiesAttributeConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.ACTION_DATA_EDITOR_MENU,
        ActionDataEditorContainerScreen<EditorMenu>::new);
    register(
        ModMenuTypes.ACTION_DATA_ENTRY_EDITOR_MENU,
        ActionDataEntryEditorContainerScreen<EditorMenu>::new);
    register(
        ModMenuTypes.CONDITION_DATA_EDITOR_MENU,
        ConditionDataEditorContainerScreen<EditorMenu>::new);
    register(
        ModMenuTypes.CONDITION_DATA_ENTRY_EDITOR_MENU,
        ConditionDataEntryEditorContainerScreen<EditorMenu>::new);
    register(
        ModMenuTypes.ADVANCED_DIALOG_CONFIGURATION_MENU,
        AdvancedDialogConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.ADVANCED_POSE_CONFIGURATION_MENU,
        AdvancedPoseConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.ADVANCED_TRADING_CONFIGURATION_MENU,
        AdvancedTradingConfigurationContainerScreen<AdvancedTradingConfigurationMenu>::new);
    register(
        ModMenuTypes.ATTACK_OBJECTIVE_CONFIGURATION_MENU,
        AttackObjectiveConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.TARGET_OBJECTIVE_CONFIGURATION_MENU,
        TargetObjectiveConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.FLEE_OBJECTIVE_CONFIGURATION_MENU,
        FleeObjectiveConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.BASE_ATTRIBUTE_CONFIGURATION_MENU,
        BaseAttributeConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.BASIC_ACTION_CONFIGURATION_MENU,
        BasicActionConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.BASIC_DIALOG_CONFIGURATION_MENU,
        BasicDialogConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.BASIC_OBJECTIVE_CONFIGURATION_MENU,
        BasicObjectiveConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.BASIC_POSE_CONFIGURATION_MENU,
        BasicPoseConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.BASIC_TRADING_CONFIGURATION_MENU,
        BasicTradingConfigurationContainerScreen<BasicTradingConfigurationMenu>::new);
    register(
        ModMenuTypes.BASIC_SOUND_CONFIGURATION_MENU,
        BasicSoundConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.COMBAT_ATTRIBUTE_CONFIGURATION_MENU,
        CombatAttributeConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.PROJECTILE_ATTRIBUTE_CONFIGURATION_MENU,
        ProjectileAttributeConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.BOSS_BAR_ATTRIBUTE_CONFIGURATION_MENU,
        BossBarAttributeConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.COMBAT_SOUND_CONFIGURATION_MENU,
        CombatSoundConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.CUSTOM_EXPORT_PRESET_CONFIGURATION_MENU,
        ExportCustomPresetConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.LOCAL_EXPORT_PRESET_CONFIGURATION_MENU,
        ExportLocalPresetConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.CUSTOM_IMPORT_PRESET_CONFIGURATION_MENU,
        ImportCustomPresetConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.CUSTOM_POSE_CONFIGURATION_MENU,
        CustomPoseConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.CUSTOM_SKIN_CONFIGURATION_MENU,
        CustomSkinConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.CUSTOM_TRADING_CONFIGURATION_MENU,
        CustomTradingConfigurationContainerScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.COBBLEMON_MODEL_CONFIGURATION_MENU,
        CobblemonModelConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.CUSTOM_MODEL_CONFIGURATION_MENU,
        CustomModelConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.EASY_MODEL_ENTITIES_MODEL_CONFIGURATION_MENU,
        EasyModelEntitiesModelConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.DEFAULT_IMPORT_PRESET_CONFIGURATION_MENU,
        ImportDefaultPresetConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.DEFAULT_MODEL_CONFIGURATION_MENU,
        DefaultModelConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.DEFAULT_POSE_CONFIGURATION_MENU,
        DefaultPoseConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.DEFAULT_POSITION_CONFIGURATION_MENU,
        DefaultPositionConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.DEFAULT_ROTATION_CONFIGURATION_MENU,
        DefaultRotationConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.DEFAULT_SKIN_CONFIGURATION_MENU,
        DefaultSkinConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.DIALOG_ACTION_CONFIGURATION_MENU,
        DialogActionConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.DIALOG_BUTTON_EDITOR_MENU, DialogButtonEditorScreen<EditorMenu>::new);
    register(
        ModMenuTypes.DIALOG_OPTIONS_EDITOR_MENU,
        DialogOptionsEditorScreen<EditorMenu>::new);
    register(
        ModMenuTypes.DIALOG_EDITOR_MENU, DialogEditorScreen<EditorMenu>::new);
    register(
        ModMenuTypes.DIALOG_TEXT_EDITOR_MENU, DialogTextEditorScreen<EditorMenu>::new);
    register(
        ModMenuTypes.FACTION_EDITOR_MENU, FactionEditorScreen<EditorMenu>::new);
    register(
        ModMenuTypes.FACTIONS_EDITOR_MENU, FactionsEditorScreen<EditorMenu>::new);
    register(
        ModMenuTypes.DISPLAY_ATTRIBUTE_CONFIGURATION_MENU,
        DisplayAttributeConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.DISTANCE_ACTION_CONFIGURATION_MENU,
        DistanceActionConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.INTERACTION_SOUND_CONFIGURATION_MENU,
        InteractionSoundConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.TRADE_SOUND_CONFIGURATION_MENU,
        TradeSoundConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.INTERVAL_ACTION_CONFIGURATION_MENU,
        IntervalActionConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.EQUIPMENT_CONFIGURATION_MENU,
        EquipmentConfigurationContainerScreen<EquipmentConfigurationMenu>::new);
    register(
        ModMenuTypes.INVENTORY_CONFIGURATION_MENU,
        InventoryConfigurationContainerScreen<InventoryConfigurationMenu>::new);
    register(
        ModMenuTypes.FOLLOW_OBJECTIVE_CONFIGURATION_MENU,
        FollowObjectiveConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.LOCAL_IMPORT_PRESET_CONFIGURATION_MENU,
        ImportLocalPresetConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.LOOK_OBJECTIVE_CONFIGURATION_MENU,
        LookObjectiveConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.MAIN_CONFIGURATION_MENU,
        MainConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.MISC_ATTRIBUTE_CONFIGURATION_MENU,
        MiscAttributeConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.NONE_DIALOG_CONFIGURATION_MENU,
        NoneDialogConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.ADVANCED_SKIN_CONFIGURATION_MENU,
        AdvancedSkinConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.NONE_TRADING_CONFIGURATION_MENU,
        NoneTradingConfigurationContainerScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.PLAYER_SKIN_CONFIGURATION_MENU,
        PlayerSkinConfigurationScreen<ConfigurationMenu>::new);
    register(ModMenuTypes.PRESET_BROWSER_MENU, PresetBrowserScreen::new);
    register(
        ModMenuTypes.SCALING_CONFIGURATION_MENU,
        ScalingConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.URL_SKIN_CONFIGURATION_MENU,
        UrlSkinConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.WORLD_EXPORT_PRESET_CONFIGURATION_MENU,
        ExportWorldPresetConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.WORLD_IMPORT_PRESET_CONFIGURATION_MENU,
        ImportWorldPresetConfigurationScreen<ConfigurationMenu>::new);
    register(
        ModMenuTypes.YES_NO_DIALOG_CONFIGURATION_MENU,
        YesNoDialogConfigurationScreen<ConfigurationMenu>::new);
    MENU_SCREENS.register(modBusGroup);
  }

  private static <M extends AbstractContainerMenu, U extends Screen & MenuAccess<M>> void register(
      RegistryObject<? extends MenuType<? extends M>> menuType,
      MenuScreens.ScreenConstructor<M, U> screenConstructor) {
    MENU_SCREENS.register(menuType.getId().getPath(), () -> screenConstructor);
  }
}
