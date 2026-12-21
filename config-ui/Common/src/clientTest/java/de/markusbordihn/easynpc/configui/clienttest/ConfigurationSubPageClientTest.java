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

package de.markusbordihn.easynpc.configui.clienttest;

import java.util.List;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.MethodSource;

class ConfigurationSubPageClientTest extends ClientTestBase {

  private static final Category OPTIONAL_CUSTOM_EXPORT =
      new Category("export", new SubPage("custom", "ExportCustomPresetConfigurationScreen"));

  private static final List<Category> CATEGORIES =
      List.of(
          new Category(
              "actions",
              new SubPage("basic", "BasicActionConfigurationScreen"),
              new SubPage("dialog_actions", "DialogActionConfigurationScreen"),
              new SubPage("distance_actions", "DistanceActionConfigurationScreen"),
              new SubPage("interval_actions", "IntervalActionConfigurationScreen")),
          new Category(
              "attributes",
              new SubPage("abilities", "AbilitiesAttributeConfigurationScreen"),
              new SubPage("base", "BaseAttributeConfigurationScreen"),
              new SubPage("combat", "CombatAttributeConfigurationScreen"),
              new SubPage("display", "DisplayAttributeConfigurationScreen"),
              new SubPage("misc", "MiscAttributeConfigurationScreen")),
          new Category(
              "dialog",
              new SubPage("disable_dialog", "NoneDialogConfigurationScreen"),
              new SubPage("basic", "BasicDialogConfigurationScreen"),
              new SubPage("yes_no_dialog", "YesNoDialogConfigurationScreen"),
              new SubPage("advanced", "AdvancedDialogConfigurationScreen")),
          new Category(
              "objective",
              new SubPage("basic", "BasicObjectiveConfigurationScreen"),
              new SubPage("follow", "FollowObjectiveConfigurationScreen"),
              new SubPage("attack", "AttackObjectiveConfigurationScreen"),
              new SubPage("target", "TargetObjectiveConfigurationScreen"),
              new SubPage("flee", "FleeObjectiveConfigurationScreen"),
              new SubPage("look", "LookObjectiveConfigurationScreen")),
          new Category(
              "pose",
              new SubPage("default", "DefaultPoseConfigurationScreen"),
              new SubPage("basic", "BasicPoseConfigurationScreen"),
              new SubPage("advanced", "AdvancedPoseConfigurationScreen"),
              new SubPage("custom", "CustomPoseConfigurationScreen")),
          new Category(
              "edit_skin",
              new SubPage("default", "DefaultSkinConfigurationScreen"),
              new SubPage("player_skin", "PlayerSkinConfigurationScreen"),
              new SubPage("url_skin", "UrlSkinConfigurationScreen"),
              new SubPage("custom", "CustomSkinConfigurationScreen"),
              new SubPage("advanced_skin", "AdvancedSkinConfigurationScreen")),
          new Category(
              "change_model",
              new SubPage("default", "DefaultModelConfigurationScreen"),
              new SubPage("custom", "CustomModelConfigurationScreen")),
          new Category(
              "sound",
              new SubPage("basic", "BasicSoundConfigurationScreen"),
              new SubPage("combat", "CombatSoundConfigurationScreen"),
              new SubPage("interaction", "InteractionSoundConfigurationScreen"),
              new SubPage("trade", "TradeSoundConfigurationScreen")),
          new Category(
              "trading",
              new SubPage("disable_trading", "NoneTradingConfigurationContainerScreen"),
              new SubPage("basic", "BasicTradingConfigurationContainerScreen"),
              new SubPage("advanced", "AdvancedTradingConfigurationContainerScreen"),
              new SubPage("custom", "CustomTradingConfigurationContainerScreen")),
          new Category(
              "export",
              new SubPage("local", "ExportLocalPresetConfigurationScreen"),
              new SubPage("world_preset", "ExportWorldPresetConfigurationScreen")),
          new Category(
              "import",
              new SubPage("local", "ImportLocalPresetConfigurationScreen"),
              new SubPage("default", "ImportDefaultPresetConfigurationScreen"),
              new SubPage("world_preset", "ImportWorldPresetConfigurationScreen"),
              new SubPage("custom", "ImportCustomPresetConfigurationScreen")),
          OPTIONAL_CUSTOM_EXPORT);

  private static List<Category> categories() {
    return CATEGORIES;
  }

  @ParameterizedTest(name = "{0}")
  @MethodSource("categories")
  @DisplayName("Configuration category opens and renders its sub pages")
  void categoryOpensItsSubPages(Category category) {
    openMainConfiguration(spawnTestNpc());

    SubPage firstSubPage = category.subPages().get(0);
    openSubPage(category.label(), firstSubPage.tabLabel(), firstSubPage.screenClassName());
    for (SubPage subPage : category.subPages()) {
      openTab(subPage.tabLabel(), subPage.screenClassName());
      client.saveScreenshot(category.label() + "-" + subPage.tabLabel());
    }
  }

  private record Category(String label, List<SubPage> subPages) {

    private Category(String label, SubPage... subPages) {
      this(label, List.of(subPages));
    }

    @Override
    public String toString() {
      return this.label
          + " > "
          + String.join(", ", this.subPages.stream().map(SubPage::tabLabel).toList());
    }
  }

  private record SubPage(String tabLabel, String screenClassName) {}
}
