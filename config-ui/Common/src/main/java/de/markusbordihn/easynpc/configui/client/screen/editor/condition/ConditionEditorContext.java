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

package de.markusbordihn.easynpc.configui.client.screen.editor.condition;

import de.markusbordihn.easynpc.configui.Constants;
import de.markusbordihn.easynpc.configui.client.screen.EditorScreen;
import de.markusbordihn.easynpc.configui.client.screen.components.ActionsButton;
import de.markusbordihn.easynpc.configui.client.screen.components.DialogButton;
import de.markusbordihn.easynpc.configui.client.screen.editor.action.ActionEditorContext;
import de.markusbordihn.easynpc.configui.data.screen.AdditionalScreenData;
import de.markusbordihn.easynpc.configui.network.NetworkMessageHandlerManager;
import de.markusbordihn.easynpc.configui.network.message.server.ResetExecutionLimitMessage;
import de.markusbordihn.easynpc.data.action.ActionDataEntry;
import de.markusbordihn.easynpc.data.action.ActionDataSet;
import de.markusbordihn.easynpc.data.condition.ConditionDataEntry;
import de.markusbordihn.easynpc.data.condition.ConditionDataSet;
import de.markusbordihn.easynpc.data.condition.ConditionType;
import de.markusbordihn.easynpc.data.configuration.ConfigurationType;
import de.markusbordihn.easynpc.data.dialog.DialogButtonEntry;
import de.markusbordihn.easynpc.data.dialog.DialogDataEntry;
import de.markusbordihn.easynpc.data.visibility.VisibilityConditionSet;
import java.util.UUID;
import net.minecraft.client.gui.components.Button;

public abstract class ConditionEditorContext {

  protected final EditorScreen<?> screen;

  protected ConditionEditorContext(EditorScreen<?> screen) {
    this.screen = screen;
  }

  public static ConditionEditorContext resolve(EditorScreen<?> screen) {
    UUID actionDataEntryId = screen.getActionDataEntryUUID();
    if (actionDataEntryId != null && !Constants.EMPTY_UUID.equals(actionDataEntryId)) {
      return new ActionContext(screen);
    }

    UUID dialogButtonId = screen.getDialogButtonUUID();
    if (dialogButtonId != null && !Constants.EMPTY_UUID.equals(dialogButtonId)) {
      return new DialogButtonContext(screen);
    }

    if (screen.getAdditionalScreenData().getConfigurationType()
        == ConfigurationType.DISPLAY_ATTRIBUTE) {
      return new VisibilityContext(screen);
    }

    return new DialogContext(screen);
  }

  public abstract ConditionDataSet loadConditionDataSet();

  public abstract void saveConditionDataSet(ConditionDataSet conditionDataSet);

  public abstract void openParentEditor();

  public abstract void openConditionListEditor();

  public abstract void openConditionEntryEditor(ConditionDataEntry conditionDataEntry);

  public abstract String breadcrumbLabel();

  public abstract String helpTextKey();

  public abstract ResetExecutionLimitMessage createResetExecutionLimitMessage(boolean allPlayers);

  public Button createBreadcrumbButton(int left, int top, int width) {
    return new DialogButton(
        left, top, width, this.breadcrumbLabel(), onPress -> this.openParentEditor());
  }

  public boolean isSupportedConditionType(ConditionType conditionType) {
    return true;
  }

  private static final class ActionContext extends ConditionEditorContext {

    private final ActionEditorContext actionEditorContext;

    private ActionContext(EditorScreen<?> screen) {
      super(screen);
      this.actionEditorContext = ActionEditorContext.resolve(screen);
    }

    private ActionDataEntry findActionDataEntry() {
      ActionDataSet actionDataSet = this.actionEditorContext.loadActionDataSet();
      if (actionDataSet == null) {
        return null;
      }

      return actionDataSet.getEntryOrDefault(this.screen.getActionDataEntryUUID());
    }

    @Override
    public ConditionDataSet loadConditionDataSet() {
      ActionDataEntry entry = this.findActionDataEntry();
      return entry != null ? entry.conditionDataSet() : new ConditionDataSet();
    }

    @Override
    public void saveConditionDataSet(ConditionDataSet conditionDataSet) {
      ActionDataSet actionDataSet = this.actionEditorContext.loadActionDataSet();
      if (actionDataSet == null) {
        return;
      }

      UUID actionDataEntryId = this.screen.getActionDataEntryUUID();
      actionDataSet.put(
          actionDataEntryId,
          actionDataSet
              .getEntryOrDefault(actionDataEntryId)
              .withConditionDataSet(conditionDataSet));
      this.actionEditorContext.saveActionDataSet(actionDataSet);
    }

    @Override
    public void openParentEditor() {
      ActionDataEntry actionDataEntry = this.findActionDataEntry();
      this.actionEditorContext.openActionEntryEditor(
          actionDataEntry != null ? actionDataEntry : new ActionDataEntry());
    }

    @Override
    public void openConditionListEditor() {
      AdditionalScreenData screenData = this.screen.getAdditionalScreenData();
      NetworkMessageHandlerManager.getServerHandler()
          .openActionConditionDataEditor(
              this.screen.getEasyNPCUUID(),
              this.screen.getActionDataEntryUUID(),
              screenData.getActionEventType(),
              screenData.getConfigurationType(),
              screenData.getEditorType(),
              this.screen.getDialogUUID(),
              this.screen.getDialogButtonUUID(),
              this.screen.getPageIndex());
    }

    @Override
    public void openConditionEntryEditor(ConditionDataEntry conditionDataEntry) {
      AdditionalScreenData screenData = this.screen.getAdditionalScreenData();
      NetworkMessageHandlerManager.getServerHandler()
          .openActionConditionDataEntryEditor(
              this.screen.getEasyNPCUUID(),
              this.screen.getActionDataEntryUUID(),
              screenData.getActionEventType(),
              screenData.getConfigurationType(),
              screenData.getEditorType(),
              this.screen.getDialogUUID(),
              this.screen.getDialogButtonUUID(),
              this.screen.getPageIndex(),
              conditionDataEntry);
    }

    @Override
    public String breadcrumbLabel() {
      return "Actions";
    }

    @Override
    public String helpTextKey() {
      return "condition.help_text.action";
    }

    @Override
    public ResetExecutionLimitMessage createResetExecutionLimitMessage(boolean allPlayers) {
      return ResetExecutionLimitMessage.forAction(
          this.screen.getEasyNPCUUID(), this.screen.getActionDataEntryUUID(), allPlayers);
    }

    @Override
    public Button createBreadcrumbButton(int left, int top, int width) {
      return new ActionsButton(
          left, top, width, this.breadcrumbLabel(), onPress -> this.openParentEditor());
    }
  }

  private static final class DialogButtonContext extends ConditionEditorContext {

    private DialogButtonContext(EditorScreen<?> screen) {
      super(screen);
    }

    @Override
    public ConditionDataSet loadConditionDataSet() {
      DialogButtonEntry buttonData = this.screen.getDialogButtonData();
      return buttonData != null
          ? new ConditionDataSet(buttonData.conditions())
          : new ConditionDataSet();
    }

    @Override
    public void saveConditionDataSet(ConditionDataSet conditionDataSet) {
      DialogButtonEntry buttonData = this.screen.getDialogButtonData();
      if (buttonData == null) {
        return;
      }

      NetworkMessageHandlerManager.getServerHandler()
          .saveDialogButton(
              this.screen.getEasyNPCUUID(),
              this.screen.getDialogUUID(),
              this.screen.getDialogButtonUUID(),
              buttonData.withConditions(conditionDataSet.getConditions()));
    }

    @Override
    public void openParentEditor() {
      NetworkMessageHandlerManager.getServerHandler()
          .openDialogButtonEditor(
              this.screen.getEasyNPCUUID(),
              this.screen.getDialogUUID(),
              this.screen.getDialogButtonUUID());
    }

    @Override
    public void openConditionListEditor() {
      NetworkMessageHandlerManager.getServerHandler()
          .openConditionDataEditor(
              this.screen.getEasyNPCUUID(),
              this.screen.getDialogUUID(),
              this.screen.getDialogButtonUUID());
    }

    @Override
    public void openConditionEntryEditor(ConditionDataEntry conditionDataEntry) {
      NetworkMessageHandlerManager.getServerHandler()
          .openConditionDataEntryEditor(
              this.screen.getEasyNPCUUID(),
              this.screen.getDialogUUID(),
              this.screen.getDialogButtonUUID(),
              conditionDataEntry);
    }

    @Override
    public String breadcrumbLabel() {
      DialogButtonEntry buttonData = this.screen.getDialogButtonData();
      return buttonData != null ? buttonData.getButtonName(21).getString() : "Button";
    }

    @Override
    public String helpTextKey() {
      return "condition.help_text.dialog_button";
    }

    @Override
    public ResetExecutionLimitMessage createResetExecutionLimitMessage(boolean allPlayers) {
      return ResetExecutionLimitMessage.forDialogButton(
          this.screen.getEasyNPCUUID(),
          this.screen.getDialogUUID(),
          this.screen.getDialogButtonUUID(),
          allPlayers);
    }
  }

  private static final class DialogContext extends ConditionEditorContext {

    private DialogContext(EditorScreen<?> screen) {
      super(screen);
    }

    @Override
    public ConditionDataSet loadConditionDataSet() {
      DialogDataEntry dialogData = this.screen.getDialogData();
      return dialogData != null && dialogData.getConditions() != null
          ? new ConditionDataSet(dialogData.getConditions())
          : new ConditionDataSet();
    }

    @Override
    public void saveConditionDataSet(ConditionDataSet conditionDataSet) {
      DialogDataEntry dialogData = this.screen.getDialogData();
      if (dialogData == null) {
        return;
      }

      dialogData.setConditions(conditionDataSet.getConditions());
      NetworkMessageHandlerManager.getServerHandler()
          .saveDialog(this.screen.getEasyNPCUUID(), this.screen.getDialogUUID(), dialogData);
    }

    @Override
    public void openParentEditor() {
      NetworkMessageHandlerManager.getServerHandler()
          .openDialogEditor(this.screen.getEasyNPCUUID(), this.screen.getDialogUUID());
    }

    @Override
    public void openConditionListEditor() {
      NetworkMessageHandlerManager.getServerHandler()
          .openConditionDataEditor(this.screen.getEasyNPCUUID(), this.screen.getDialogUUID());
    }

    @Override
    public void openConditionEntryEditor(ConditionDataEntry conditionDataEntry) {
      NetworkMessageHandlerManager.getServerHandler()
          .openConditionDataEntryEditor(
              this.screen.getEasyNPCUUID(), this.screen.getDialogUUID(), conditionDataEntry);
    }

    @Override
    public String breadcrumbLabel() {
      DialogDataEntry dialogData = this.screen.getDialogData();
      return dialogData != null ? dialogData.getName(21) : "Dialog";
    }

    @Override
    public String helpTextKey() {
      return "condition.help_text.dialog";
    }

    @Override
    public ResetExecutionLimitMessage createResetExecutionLimitMessage(boolean allPlayers) {
      return ResetExecutionLimitMessage.forDialog(
          this.screen.getEasyNPCUUID(), this.screen.getDialogUUID(), allPlayers);
    }
  }

  private static final class VisibilityContext extends ConditionEditorContext {

    private VisibilityContext(EditorScreen<?> screen) {
      super(screen);
    }

    @Override
    public ConditionDataSet loadConditionDataSet() {
      return this.screen.getAdditionalScreenData().getVisibilityConditionSet().toConditionDataSet();
    }

    @Override
    public void saveConditionDataSet(ConditionDataSet conditionDataSet) {
      NetworkMessageHandlerManager.getServerHandler()
          .saveVisibilityConditions(
              this.screen.getEasyNPCUUID(),
              VisibilityConditionSet.fromConditionDataSet(conditionDataSet));
    }

    @Override
    public void openParentEditor() {
      NetworkMessageHandlerManager.getServerHandler()
          .openConfiguration(this.screen.getEasyNPCUUID(), ConfigurationType.DISPLAY_ATTRIBUTE);
    }

    @Override
    public void openConditionListEditor() {
      NetworkMessageHandlerManager.getServerHandler()
          .openVisibilityConditionEditor(this.screen.getEasyNPCUUID());
    }

    @Override
    public void openConditionEntryEditor(ConditionDataEntry conditionDataEntry) {
      NetworkMessageHandlerManager.getServerHandler()
          .openVisibilityConditionEntryEditor(this.screen.getEasyNPCUUID(), conditionDataEntry);
    }

    @Override
    public String breadcrumbLabel() {
      return "Display";
    }

    @Override
    public String helpTextKey() {
      return "condition.help_text.visibility";
    }

    @Override
    public ResetExecutionLimitMessage createResetExecutionLimitMessage(boolean allPlayers) {
      return null;
    }

    @Override
    public boolean isSupportedConditionType(ConditionType conditionType) {
      return !VisibilityConditionSet.UNSUPPORTED_CONDITION_TYPES.contains(conditionType);
    }
  }
}
