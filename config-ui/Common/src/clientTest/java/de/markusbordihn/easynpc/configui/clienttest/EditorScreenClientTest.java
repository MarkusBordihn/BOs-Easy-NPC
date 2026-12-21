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

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.junit.jupiter.api.Assumptions.assumeTrue;

import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.By;
import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.Until;
import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.data.JsonValue;
import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.data.Parameters;
import java.util.HashSet;
import java.util.List;
import java.util.Locale;
import java.util.Set;
import java.util.UUID;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;

class EditorScreenClientTest extends ClientTestBase {

  private static final String TEXT_FIELD_CLASS =
      "de.markusbordihn.easynpc.client.screen.components.TextField";
  private static final String NEW_FACTION_NAME = "clienttest";
  private static final String BLOCK_ACTION_TYPE = "INTERACT_BLOCK";
  private static final String OPEN_DIALOG_ACTION_TYPE = "OPEN_NAMED_DIALOG";
  private static final By FIRST_TEXT_FIELD = By.className(TEXT_FIELD_CLASS).withIndex(0);
  private static final int BUTTON_STATE_UPDATE_TICKS = 5;
  private static final By TYPE_SPIN_BUTTON =
      By.className("de.markusbordihn.easynpc.client.screen.components.SpinButton").withIndex(0);
  private static final String SELECT_BOX_CLASS =
      "de.markusbordihn.easynpc.configui.client.screen.components.SelectBox";
  private static final By OWN_DIALOG_SELECT_BOX = By.className(SELECT_BOX_CLASS).withIndex(0);
  private static final By AVATAR_TYPE_SELECT_BOX = By.className(SELECT_BOX_CLASS).withIndex(0);
  private static final By AVATAR_SIDE_SELECT_BOX = By.className(SELECT_BOX_CLASS).withIndex(1);
  private static final By AVATAR_SOURCE_SELECT_BOX = By.className(SELECT_BOX_CLASS).withIndex(2);
  private static final String LABEL_ICON_CLASS =
      "de.markusbordihn.easynpc.configui.client.screen.components.LabelIcon";
  private static final List<By> AVATAR_TYPE_AND_SIDE_FIELDS =
      List.of(
          By.className(LABEL_ICON_CLASS).withIndex(0),
          AVATAR_TYPE_SELECT_BOX,
          By.className(LABEL_ICON_CLASS).withIndex(1),
          AVATAR_SIDE_SELECT_BOX);
  private static final By DIALOG_OPTIONS_SAVE_BUTTON =
      By.className("de.markusbordihn.easynpc.configui.client.screen.components.SaveButton")
          .withIndex(0);
  private static final By LIST_HOME_BUTTON =
      By.className("de.markusbordihn.easynpc.client.screen.components.TextButton").withIndex(0);
  private static final By EDITOR_DELETE_BUTTON =
      By.className("de.markusbordihn.easynpc.configui.client.screen.components.DeleteButton")
          .withIndex(0);
  private static final String CONFIRM_SCREEN_ID = "minecraft:confirm";
  private static final String CONDITION_ENTRY_EDITOR_SCREEN_ID =
      "de.markusbordihn.easynpc.configui.client.screen.editor.condition."
          + "conditiondataentryeditorcontainerscreen";
  private static final int LIST_REOPEN_TICKS = 20;
  private static final int LIST_ROW_HEIGHT = 21;
  private static final int FIRST_ROW_UP_BUTTON_Y_FROM_HOME_BUTTON = 48;
  private static final int FIRST_ROW_EDIT_BUTTON_Y_FROM_HOME_BUTTON = 53;
  private static final int MOVE_BUTTON_X_FROM_HOME_BUTTON = 245;
  private static final int EDIT_BUTTON_X_FROM_HOME_BUTTON = 265;
  private static final int DELETE_BUTTON_X_FROM_HOME_BUTTON = 285;
  private static final int SELECT_BOX_ENTRY_HEIGHT = 14;
  private static final int AVATAR_TYPE_ITEM_INDEX = 2;
  private static final int AVATAR_SIDE_RIGHT_INDEX = 1;
  private static final String AVATAR_SOURCE_SEARCH = "minecraft:diamond";
  private static final int AVATAR_SOURCE_SECOND_MATCH_INDEX = 1;
  private static final String AVATAR_SOURCE_SECOND_MATCH = "minecraft:diamond_axe";

  private static String selectedType() {
    return client.widget(TYPE_SPIN_BUTTON).string(By.FIELD_TEXT);
  }

  private static void saveScreenshotOfEveryType(String screenshotPrefix) {
    Set<String> renderedTypes = new HashSet<>();
    String type = selectedType();
    while (renderedTypes.add(type)) {
      client.await(Until.ticksElapsed(BUTTON_STATE_UPDATE_TICKS));
      client.saveScreenshot(screenshotPrefix + "-" + type.toLowerCase(Locale.ROOT));
      client.assertLayoutClean(List.of("rawTranslationKey"), List.of());
      client.click(TYPE_SPIN_BUTTON);
      client.await(Until.settled(10));
      type = selectedType();
    }
    assertTrue(renderedTypes.size() > 1, "The type button did not switch to another type");
  }

  private static void openEditor(By button, String screenClassName) {
    assumeTrue(isEnabledWidget(button), button + " is not available on " + client.screenId());
    assertScreenOfClass(clickAndAwaitScreenChange(button), screenClassName);
  }

  private static void typeIntoTextField(String text, By enabledButton) {
    client.type(FIRST_TEXT_FIELD, text, true);
    client.await(Until.widgetEnabled(enabledButton));
  }

  private static void openNewDialogEditor() {
    openMainConfiguration(spawnTestNpc());
    openSubPage("dialog", "advanced", "AdvancedDialogConfigurationScreen");
    openEditor(configurationButton("dialog.add"), "DialogEditorScreen");
  }

  private static void openNewActionDataEntryEditor(UUID testNpc) {
    openMainConfiguration(testNpc);
    openSubPage("actions", "basic", "BasicActionConfigurationScreen");
    openEditor(
        By.translationKey("text.easy_npc.config.add_action", 0),
        "ActionDataEntryEditorContainerScreen");
  }

  private static void selectActionType(String actionType) {
    Set<String> visitedTypes = new HashSet<>();
    while (!actionType.equals(selectedType())) {
      assertTrue(visitedTypes.add(selectedType()), actionType + " cannot be selected");
      client.click(TYPE_SPIN_BUTTON);
      client.await(Until.settled(10));
    }
  }

  private static void openConditionDataEditorOfNewDialog() {
    openNewDialogEditor();
    openEditor(configurationButton("add_condition"), "ConditionDataEditorContainerScreen");
  }

  private static void selectEntry(By selectBox, int entryIndex) {
    JsonValue selectBoxBounds = client.widget(selectBox).get("bounds");
    client.click(selectBox);
    client.await(Until.settled(5));
    clickDropdownEntry(selectBoxBounds, 0, entryIndex);
  }

  private static void clickDropdownEntry(
      JsonValue selectBoxBounds, int searchRows, int entryIndex) {
    double entryY =
        selectBoxBounds.number("y")
            + selectBoxBounds.number("height")
            + 1
            + (searchRows + entryIndex) * SELECT_BOX_ENTRY_HEIGHT
            + SELECT_BOX_ENTRY_HEIGHT / 2.0;
    client
        .input()
        .mouseButton(Parameters.of().with("x", selectBoxBounds.number("x") + 10).with("y", entryY));
    client.await(Until.settled(5));
  }

  private static void clickListButton(int xFromHomeButton, int firstRowYFromHomeButton, int row) {
    JsonValue homeButtonBounds = client.widget(LIST_HOME_BUTTON).get("bounds");
    client
        .input()
        .mouseButton(
            Parameters.of()
                .with("x", homeButtonBounds.number("x") + xFromHomeButton)
                .with(
                    "y",
                    homeButtonBounds.number("y")
                        + firstRowYFromHomeButton
                        + row * LIST_ROW_HEIGHT));
  }

  private static void openFactionsEditor() {
    openMainConfiguration(spawnTestNpc());
    openSubPage("attributes", "misc", "MiscAttributeConfigurationScreen");
    openEditor(configurationButton("new"), "FactionsEditorScreen");
  }

  @Test
  @DisplayName("Dialog editor and dialog text editor render for a new dialog")
  void dialogTextEditorRenders() {
    openNewDialogEditor();
    client.saveScreenshot("dialog_editor");

    openEditor(configurationButton("dialog.edit_text"), "DialogTextEditorScreen");

    client.saveScreenshot("dialog_text_editor");
  }

  @Test
  @DisplayName("Dialog avatar fields follow the avatar type and visibility")
  void dialogAvatarFieldsFollowTypeAndVisibility() {
    openNewDialogEditor();
    openEditor(configurationButton("dialog.edit_options"), "DialogOptionsEditorScreen");
    assertTrue(
        client.findWidget(AVATAR_SOURCE_SELECT_BOX).isEmpty(),
        "The source field is shown for the NPC model avatar");
    client.saveScreenshot("dialog_options_editor");

    selectEntry(AVATAR_TYPE_SELECT_BOX, AVATAR_TYPE_ITEM_INDEX);

    client.saveScreenshot("dialog_options_avatar_source_field");
    assertTrue(
        isEnabledWidget(AVATAR_SOURCE_SELECT_BOX),
        "The source field is not shown for an item avatar");
    assertTrue(
        AVATAR_TYPE_AND_SIDE_FIELDS.stream().allMatch(ClientTestBase::isEnabledWidget),
        "Avatar type and side fields are not enabled while the avatar is shown");

    client.click(configurationButton("dialog.display_avatar"));
    client.await(Until.settled(5));

    client.saveScreenshot("dialog_options_avatar_hidden");
    assertTrue(
        AVATAR_TYPE_AND_SIDE_FIELDS.stream().noneMatch(ClientTestBase::isEnabledWidget),
        "Avatar type and side fields stay enabled while the avatar is hidden");
  }

  @Test
  @DisplayName("Dialog options editor lists a typed avatar source once and saves it")
  void dialogOptionsEditorSavesAvatarAppearance() {
    UUID testNpc = spawnTestNpc();
    openMainConfiguration(testNpc);
    openSubPage("dialog", "advanced", "AdvancedDialogConfigurationScreen");
    openEditor(configurationButton("dialog.add"), "DialogEditorScreen");
    openEditor(configurationButton("dialog.edit_options"), "DialogOptionsEditorScreen");

    selectEntry(AVATAR_TYPE_SELECT_BOX, AVATAR_TYPE_ITEM_INDEX);
    selectEntry(AVATAR_SIDE_SELECT_BOX, AVATAR_SIDE_RIGHT_INDEX);
    JsonValue avatarSourceBounds = client.widget(AVATAR_SOURCE_SELECT_BOX).get("bounds");
    client.click(AVATAR_SOURCE_SELECT_BOX);
    client.input().text(Parameters.of().with("text", AVATAR_SOURCE_SEARCH));
    client.await(Until.settled(5));
    client.saveScreenshot("dialog_options_avatar_source_search");
    clickDropdownEntry(avatarSourceBounds, 1, AVATAR_SOURCE_SECOND_MATCH_INDEX);
    selectEntry(AVATAR_TYPE_SELECT_BOX, AVATAR_TYPE_ITEM_INDEX);
    client.saveScreenshot("dialog_options_avatar_item_right");

    assertTrue(isEnabledWidget(DIALOG_OPTIONS_SAVE_BUTTON), "Changed avatar options cannot be saved");
    clickAndAwaitScreenChange(DIALOG_OPTIONS_SAVE_BUTTON);

    String savedAvatarSourceQuery =
        "data get entity "
            + testNpc
            + " DialogData.DialogDataSet[{Options:{AvatarType:\"ITEM\",AvatarSide:\"RIGHT\"}}]"
            + ".Options.AvatarSource";
    runCommandAndAwaitFeedback(savedAvatarSourceQuery, AVATAR_SOURCE_SECOND_MATCH);
    client.reopenWorld();
    client.await(Until.entityPresent(Parameters.of("uuid", testNpc.toString())));
    runCommandAndAwaitFeedback(savedAvatarSourceQuery, AVATAR_SOURCE_SECOND_MATCH);
  }

  @Test
  @DisplayName("Dialog button editor renders for a new button")
  void dialogButtonEditorRenders() {
    openNewDialogEditor();

    openEditor(configurationButton("dialog.add_button"), "DialogButtonEditorScreen");

    client.saveScreenshot("dialog_button_editor");
  }

  @Test
  @DisplayName("Condition entry editor renders every selectable condition type")
  void conditionDataEntryEditorRenders() {
    openConditionDataEditorOfNewDialog();
    client.saveScreenshot("condition_data_editor");

    openEditor(configurationButton("condition.add"), "ConditionDataEntryEditorContainerScreen");

    saveScreenshotOfEveryType("condition_data_entry_editor");
  }

  @Test
  @DisplayName("Action entry editor renders every selectable action type")
  void actionDataEntryEditorRenders() {
    openNewActionDataEntryEditor(spawnTestNpc());

    saveScreenshotOfEveryType("action_data_entry_editor");
  }

  @Test
  @DisplayName("Block action accepts a negative coordinate and cannot be saved without one")
  void blockActionNeedsEveryCoordinate() {
    openNewActionDataEntryEditor(spawnTestNpc());
    selectActionType(BLOCK_ACTION_TYPE);

    client.type(FIRST_TEXT_FIELD, "-5", true);
    client.await(Until.ticksElapsed(BUTTON_STATE_UPDATE_TICKS));
    assertEquals("-5", client.widget(FIRST_TEXT_FIELD).string("value"));
    assertTrue(isEnabledWidget(configurationButton("save")), "A negative coordinate is rejected");

    client.type(FIRST_TEXT_FIELD, "", true);
    client.await(Until.ticksElapsed(BUTTON_STATE_UPDATE_TICKS));
    client.saveScreenshot("action_block_empty_coordinate");
    assertFalse(
        isEnabledWidget(configurationButton("save")), "An empty coordinate can be saved");
  }

  @Test
  @DisplayName("Open dialog action lists the own dialogs and saves the selected one")
  void openDialogActionSavesSelectedOwnDialog() {
    UUID testNpc = spawnTestNpc();
    openMainConfiguration(testNpc);
    openSubPage("dialog", "advanced", "AdvancedDialogConfigurationScreen");
    openEditor(configurationButton("dialog.add"), "DialogEditorScreen");
    client.closeScreen();
    client.await(Until.noScreen());

    openNewActionDataEntryEditor(testNpc);
    selectActionType(OPEN_DIALOG_ACTION_TYPE);
    client.await(Until.ticksElapsed(BUTTON_STATE_UPDATE_TICKS));
    assertFalse(
        isEnabledWidget(configurationButton("save")), "The action can be saved without a dialog");

    JsonValue ownDialogBounds = client.widget(OWN_DIALOG_SELECT_BOX).get("bounds");
    client.click(OWN_DIALOG_SELECT_BOX);
    client.await(Until.settled(5));
    client.saveScreenshot("action_open_dialog_list");
    clickDropdownEntry(ownDialogBounds, 0, 0);
    client.await(Until.widgetEnabled(configurationButton("save")));
    client.saveScreenshot("action_open_dialog_selected");
    openEditor(configurationButton("save"), "ActionDataEditorContainerScreen");

    runCommandAndAwaitFeedback(
        "data get entity " + testNpc + " ActionData.ActionEventSet", "Cmd: \"default\"");
  }

  @Test
  @DisplayName("Action list shows, reorders and deletes several actions")
  void actionListReordersAndDeletesActions() {
    UUID testNpc = spawnTestNpc();
    openNewActionDataEntryEditor(testNpc);
    typeIntoTextField("say first", configurationButton("save"));
    openEditor(configurationButton("save"), "ActionDataEditorContainerScreen");
    for (String command : List.of("say second", "say third")) {
      openEditor(configurationButton("action.add"), "ActionDataEntryEditorContainerScreen");
      typeIntoTextField(command, configurationButton("save"));
      openEditor(configurationButton("save"), "ActionDataEditorContainerScreen");
    }
    client.saveScreenshot("action_list_first_second_third");

    clickListButton(MOVE_BUTTON_X_FROM_HOME_BUTTON, FIRST_ROW_UP_BUTTON_Y_FROM_HOME_BUTTON, 2);
    client.await(Until.ticksElapsed(LIST_REOPEN_TICKS));
    client.saveScreenshot("action_list_first_third_second");

    clickListButton(DELETE_BUTTON_X_FROM_HOME_BUTTON, FIRST_ROW_EDIT_BUTTON_Y_FROM_HOME_BUTTON, 0);
    client.await(Until.screen(CONFIRM_SCREEN_ID));
    openEditor(
        configurationButton("removeActionDataEntry.deleteButton"),
        "ActionDataEditorContainerScreen");
    client.saveScreenshot("action_list_third_second");

    String savedActions =
        "data get entity " + testNpc + " ActionData.ActionEventSet.ON_INTERACTION";
    runCommandAndAwaitFeedback(savedActions + "[0].Cmd", "say third");
    runCommandAndAwaitFeedback(savedActions + "[1].Cmd", "say second");
  }

  @Test
  @DisplayName("Condition list shows several conditions and the editor deletes the edited one")
  void conditionEditorDeletesEditedCondition() {
    UUID testNpc = spawnTestNpc();
    openMainConfiguration(testNpc);
    openSubPage("dialog", "advanced", "AdvancedDialogConfigurationScreen");
    openEditor(configurationButton("dialog.add"), "DialogEditorScreen");
    openEditor(configurationButton("add_condition"), "ConditionDataEditorContainerScreen");
    for (String objective : List.of("first", "second", "third")) {
      openEditor(configurationButton("condition.add"), "ConditionDataEntryEditorContainerScreen");
      typeIntoTextField(objective, configurationButton("add"));
      openEditor(configurationButton("add"), "ConditionDataEditorContainerScreen");
    }
    client.saveScreenshot("condition_list_first_second_third");

    clickListButton(EDIT_BUTTON_X_FROM_HOME_BUTTON, FIRST_ROW_EDIT_BUTTON_Y_FROM_HOME_BUTTON, 0);
    client.await(Until.screen(CONDITION_ENTRY_EDITOR_SCREEN_ID));
    client.await(Until.settled(10));
    client.saveScreenshot("condition_entry_editor_first");
    assertEquals(CONFIRM_SCREEN_ID, clickAndAwaitScreenChange(EDITOR_DELETE_BUTTON));
    openEditor(
        configurationButton("removeConditionDataEntry.deleteButton"),
        "ConditionDataEditorContainerScreen");
    client.saveScreenshot("condition_list_second_third");

    runCommandAndAwaitFeedback(
        "data get entity " + testNpc + " DialogData.DialogDataSet[].Conditions[0].Name", "second");
  }

  @Test
  @DisplayName("Factions editor and faction editor render for a new faction")
  void factionEditorRenders() {
    openFactionsEditor();
    client.saveScreenshot("factions_editor");
    typeIntoTextField(NEW_FACTION_NAME, configurationButton("add_faction"));

    openEditor(configurationButton("add_faction"), "FactionEditorScreen");

    client.saveScreenshot("faction_editor");
  }
}
