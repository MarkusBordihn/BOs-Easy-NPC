/*
 * Copyright 2025 Markus Bordihn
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

package de.markusbordihn.easynpc.configui.client.screen.editor.action.entry;

import de.markusbordihn.easynpc.client.screen.components.SpinButton;
import de.markusbordihn.easynpc.client.screen.components.Text;
import de.markusbordihn.easynpc.client.screen.components.TextField;
import de.markusbordihn.easynpc.configui.Constants;
import de.markusbordihn.easynpc.configui.client.screen.components.SelectBox;
import de.markusbordihn.easynpc.configui.client.screen.components.SelectOption;
import de.markusbordihn.easynpc.configui.client.screen.editor.TargetType;
import de.markusbordihn.easynpc.configui.client.screen.editor.action.ActionDataEntryEditorContainerScreen;
import de.markusbordihn.easynpc.data.action.ActionDataEntry;
import de.markusbordihn.easynpc.data.action.ActionDataSet;
import de.markusbordihn.easynpc.data.action.ActionDataType;
import de.markusbordihn.easynpc.data.dialog.DialogDataEntry;
import de.markusbordihn.easynpc.data.dialog.DialogDataSet;
import java.util.Objects;
import java.util.UUID;
import net.minecraft.client.gui.GuiGraphicsExtractor;

public class OpenNamedDialogEntry extends ActionEntryWidget {

  private final DialogDataSet dialogDataSet;
  private final ActionDataType actionDataType;
  private SelectBox<String> ownDialogSelectBox;
  private TextField dialogNameTextField;
  private TextField targetUuidTextField;
  private TargetType targetType;
  private SpinButton<TargetType> targetTypeButton;
  private boolean showInvalidUuid = false;

  public OpenNamedDialogEntry(
      ActionDataEntry actionDataEntry,
      ActionDataSet actionDataSet,
      ActionDataEntryEditorContainerScreen<?> screen) {
    super(actionDataEntry, actionDataSet, screen);
    this.dialogDataSet = screen.getDialogDataSet();
    this.actionDataType =
        screen.getActionDataType() == ActionDataType.OPEN_NAMED_DIALOG_CONDITIONAL
            ? ActionDataType.OPEN_NAMED_DIALOG_CONDITIONAL
            : ActionDataType.OPEN_NAMED_DIALOG;
    this.targetType = actionDataEntry.targetUUID() != null ? TargetType.UUID : TargetType.SELF;
  }

  private static SelectOption<String> createDialogOption(DialogDataEntry dialogDataEntry) {
    String dialogLabel = dialogDataEntry.getLabel();
    String dialogName = dialogDataEntry.getName();
    return SelectOption.of(
        dialogName.isEmpty() || dialogName.equals(dialogLabel)
            ? dialogLabel
            : dialogName + " (" + dialogLabel + ")",
        dialogLabel);
  }

  private boolean isOwnDialogMissing() {
    return this.targetType == TargetType.SELF
        && this.ownDialogSelectBox.getSelectedValue() == null;
  }

  private String getDialogLabel() {
    if (this.targetType == TargetType.UUID) {
      return this.dialogNameTextField.getValue();
    }

    return Objects.requireNonNullElse(this.ownDialogSelectBox.getSelectedValue(), "");
  }

  private void updateTargetFields() {
    boolean isOwnDialog = this.targetType == TargetType.SELF;
    this.ownDialogSelectBox.setVisible(isOwnDialog);
    this.dialogNameTextField.setVisible(!isOwnDialog);
    this.targetUuidTextField.setVisible(!isOwnDialog);
  }

  private void validateUuid(String uuidString) {
    if (uuidString == null || uuidString.isEmpty()) {
      this.showInvalidUuid = false;
      return;
    }

    try {
      UUID.fromString(uuidString);
      this.showInvalidUuid = false;
    } catch (IllegalArgumentException e) {
      this.showInvalidUuid = true;
    }
  }

  @Override
  public void init(int editorLeft, int editorTop) {
    boolean hasActionData = this.hasActionData(this.actionDataType);
    String savedDialogLabel = hasActionData ? this.actionDataEntry.command() : "";

    this.ownDialogSelectBox =
        this.screen.addActionEntryWidget(
            new SelectBox<>(
                editorLeft,
                editorTop + 40,
                ROW_WIDTH,
                16,
                this.dialogDataSet.getDialogsByLabel().stream()
                    .map(OpenNamedDialogEntry::createDialogOption)
                    .toList(),
                dialogLabel -> {}));
    this.ownDialogSelectBox.selectByValue(savedDialogLabel);
    this.ownDialogSelectBox.active = this.dialogDataSet.hasDialog();

    this.dialogNameTextField =
        this.screen.addActionEntryWidget(
            new TextField(this.font, editorLeft + 1, editorTop + 40, ROW_WIDTH - 1, 16));
    this.dialogNameTextField.setMaxLength(512);
    this.dialogNameTextField.setValue(savedDialogLabel);

    this.targetTypeButton =
        this.screen.addActionEntryWidget(
            new SpinButton<>(
                editorLeft,
                this.dialogNameTextField.getY() + this.dialogNameTextField.getHeight() + 2,
                80,
                16,
                TargetType.valueSet(),
                this.targetType,
                this::onTargetTypeChange));

    int targetUuidLeft = this.targetTypeButton.getX() + this.targetTypeButton.getWidth() + 2;
    this.targetUuidTextField =
        this.screen.addActionEntryWidget(
            new TextField(
                this.font,
                targetUuidLeft,
                this.targetTypeButton.getY(),
                editorLeft + ROW_WIDTH - targetUuidLeft,
                16));
    this.targetUuidTextField.setMaxLength(TargetType.MAX_UUID_LENGTH);
    this.targetUuidTextField.setValue(
        hasActionData && this.actionDataEntry.targetUUID() != null
            ? this.actionDataEntry.targetUUID().toString()
            : "");
    this.targetUuidTextField.setResponder(this::validateUuid);
    this.updateTargetFields();
  }

  private void onTargetTypeChange(SpinButton<?> spinButton) {
    this.targetType = (TargetType) spinButton.get();
    this.updateTargetFields();
  }

  @Override
  public void render(GuiGraphicsExtractor guiGraphics, int editorLeft, int editorTop) {
    Text.drawConfigString(
        guiGraphics,
        this.font,
        "action.named_dialog",
        editorLeft + 2,
        editorTop + 27,
        Constants.FONT_COLOR_DEFAULT);

    if (this.isOwnDialogMissing() && !this.dialogNameTextField.getValue().isEmpty()) {
      Text.drawConfigString(
          guiGraphics,
          this.font,
          "action.invalid_dialog_name",
          editorLeft + 95,
          editorTop + 27,
          Constants.FONT_COLOR_RED);
    }

    if (this.showInvalidUuid && this.targetType == TargetType.UUID) {
      Text.drawConfigString(
          guiGraphics,
          this.font,
          "action.invalid_uuid",
          editorLeft + 90,
          editorTop + 78,
          Constants.FONT_COLOR_RED);
    }
  }

  @Override
  public ActionDataEntry getActionDataEntry() {
    if (this.targetType == TargetType.UUID && this.targetUuidTextField != null) {
      String uuidString = this.targetUuidTextField.getValue();
      try {
        UUID targetUUID = UUID.fromString(uuidString);
        return new ActionDataEntry(this.actionDataType, targetUUID, this.getDialogLabel());
      } catch (IllegalArgumentException e) {
        return new ActionDataEntry(this.actionDataType, this.getDialogLabel());
      }
    }

    return new ActionDataEntry(this.actionDataType, this.getDialogLabel());
  }

  @Override
  public boolean isValid() {
    return !this.isOwnDialogMissing();
  }

  @Override
  public boolean hasChanged() {
    if (this.showInvalidUuid && this.targetType == TargetType.UUID) {
      return false;
    }

    boolean dialogNameChanged = !this.getDialogLabel().equals(this.actionDataEntry.command());
    boolean targetTypeChanged =
        (this.targetType == TargetType.UUID) == (this.actionDataEntry.targetUUID() == null);
    boolean targetUuidChanged = false;
    if (this.targetType == TargetType.UUID && this.targetUuidTextField != null) {
      String currentUuid = this.targetUuidTextField.getValue();
      String originalUuid =
          this.actionDataEntry.targetUUID() != null
              ? this.actionDataEntry.targetUUID().toString()
              : "";
      targetUuidChanged = !currentUuid.equals(originalUuid);
    }

    return dialogNameChanged || targetTypeChanged || targetUuidChanged;
  }
}
