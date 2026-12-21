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

package de.markusbordihn.easynpc.configui.client.screen.editor.action;

import de.markusbordihn.easynpc.configui.Constants;
import de.markusbordihn.easynpc.configui.client.screen.EditorScreen;
import de.markusbordihn.easynpc.configui.data.editor.EditorType;
import de.markusbordihn.easynpc.configui.data.screen.AdditionalScreenData;
import de.markusbordihn.easynpc.configui.network.NetworkMessageHandlerManager;
import de.markusbordihn.easynpc.data.action.ActionDataEntry;
import de.markusbordihn.easynpc.data.action.ActionDataSet;
import de.markusbordihn.easynpc.data.action.ActionEventType;
import de.markusbordihn.easynpc.data.configuration.ConfigurationType;
import de.markusbordihn.easynpc.data.dialog.DialogButtonEntry;
import org.apache.logging.log4j.LogManager;
import org.apache.logging.log4j.Logger;

public abstract class ActionEditorContext {

  private static final Logger log = LogManager.getLogger(Constants.LOG_NAME);

  protected final EditorScreen<?> screen;

  protected ActionEditorContext(EditorScreen<?> screen) {
    this.screen = screen;
  }

  public static ActionEditorContext resolve(EditorScreen<?> screen) {
    AdditionalScreenData screenData = screen.getAdditionalScreenData();
    if (screenData.getEditorType() == EditorType.TRADING_OFFER_ACTION) {
      return new TradingOfferContext(screen);
    }

    if (screenData.getEditorType() == EditorType.DIALOG_BUTTON) {
      return new DialogButtonContext(screen);
    }

    if (screenData.getActionEventType() != ActionEventType.NONE) {
      return new ActionEventContext(screen);
    }

    return new UnresolvedContext(screen);
  }

  public abstract ActionDataSet loadActionDataSet();

  public abstract void saveActionDataSet(ActionDataSet actionDataSet);

  public abstract void openParentScreen();

  public abstract void openActionListEditor();

  public abstract void openActionEntryEditor(ActionDataEntry actionDataEntry);

  public String breadcrumbLabel() {
    return "Actions";
  }

  public boolean isDialogButtonContext() {
    return false;
  }

  protected ConfigurationType configurationType() {
    return this.screen.getAdditionalScreenData().getConfigurationType();
  }

  private static final class TradingOfferContext extends ActionEditorContext {

    private TradingOfferContext(EditorScreen<?> screen) {
      super(screen);
    }

    @Override
    public ActionDataSet loadActionDataSet() {
      return this.screen.getAdditionalScreenData().getTradingOfferActionDataSet();
    }

    @Override
    public void saveActionDataSet(ActionDataSet actionDataSet) {
      NetworkMessageHandlerManager.getServerHandler()
          .changeTradingOfferAction(
              this.screen.getEasyNPCUUID(), this.screen.getPageIndex(), actionDataSet);
    }

    @Override
    public void openParentScreen() {
      this.screen.openConfiguration(this.configurationType());
    }

    @Override
    public void openActionListEditor() {
      NetworkMessageHandlerManager.getServerHandler()
          .openTradingOfferActionEditor(
              this.screen.getEasyNPCUUID(), this.screen.getPageIndex(), this.configurationType());
    }

    @Override
    public void openActionEntryEditor(ActionDataEntry actionDataEntry) {
      NetworkMessageHandlerManager.getServerHandler()
          .openTradingOfferActionEntryEditor(
              this.screen.getEasyNPCUUID(),
              this.screen.getPageIndex(),
              this.configurationType(),
              actionDataEntry);
    }

    @Override
    public String breadcrumbLabel() {
      return "Trade #" + (this.screen.getPageIndex() + 1);
    }
  }

  private static final class DialogButtonContext extends ActionEditorContext {

    private DialogButtonContext(EditorScreen<?> screen) {
      super(screen);
    }

    @Override
    public ActionDataSet loadActionDataSet() {
      DialogButtonEntry dialogButtonData = this.screen.getDialogButtonData();
      return dialogButtonData != null ? dialogButtonData.actionDataSet() : null;
    }

    @Override
    public void saveActionDataSet(ActionDataSet actionDataSet) {
      DialogButtonEntry dialogButtonData = this.screen.getDialogButtonData();
      if (dialogButtonData == null) {
        return;
      }

      NetworkMessageHandlerManager.getServerHandler()
          .saveDialogButton(
              this.screen.getEasyNPCUUID(),
              this.screen.getDialogUUID(),
              this.screen.getDialogButtonUUID(),
              dialogButtonData.withActionDataSet(actionDataSet));
    }

    @Override
    public void openParentScreen() {
      NetworkMessageHandlerManager.getServerHandler()
          .openDialogButtonEditor(
              this.screen.getEasyNPCUUID(),
              this.screen.getDialogUUID(),
              this.screen.getDialogButtonUUID());
    }

    @Override
    public void openActionListEditor() {
      NetworkMessageHandlerManager.getServerHandler()
          .openActionDataEditor(
              this.screen.getEasyNPCUUID(),
              EditorType.DIALOG_BUTTON,
              this.screen.getDialogUUID(),
              this.screen.getDialogButtonUUID());
    }

    @Override
    public void openActionEntryEditor(ActionDataEntry actionDataEntry) {
      NetworkMessageHandlerManager.getServerHandler()
          .openActionDataEntryEditor(
              this.screen.getEasyNPCUUID(),
              EditorType.DIALOG_BUTTON,
              this.screen.getDialogUUID(),
              this.screen.getDialogButtonUUID(),
              actionDataEntry);
    }

    @Override
    public boolean isDialogButtonContext() {
      return true;
    }
  }

  private static final class ActionEventContext extends ActionEditorContext {

    private final ActionEventType actionEventType;

    private ActionEventContext(EditorScreen<?> screen) {
      super(screen);
      this.actionEventType = screen.getAdditionalScreenData().getActionEventType();
    }

    @Override
    public ActionDataSet loadActionDataSet() {
      return this.screen
          .getAdditionalScreenData()
          .getActionEventSet()
          .getActionEvents(this.actionEventType);
    }

    @Override
    public void saveActionDataSet(ActionDataSet actionDataSet) {
      NetworkMessageHandlerManager.getServerHandler()
          .actionEventChange(this.screen.getEasyNPCUUID(), this.actionEventType, actionDataSet);
    }

    @Override
    public void openParentScreen() {
      this.screen.openConfiguration(this.configurationType());
    }

    @Override
    public void openActionListEditor() {
      NetworkMessageHandlerManager.getServerHandler()
          .openActionDataEditor(
              this.screen.getEasyNPCUUID(), this.actionEventType, this.configurationType());
    }

    @Override
    public void openActionEntryEditor(ActionDataEntry actionDataEntry) {
      NetworkMessageHandlerManager.getServerHandler()
          .openActionDataEntryEditor(
              this.screen.getEasyNPCUUID(),
              this.actionEventType,
              this.configurationType(),
              actionDataEntry);
    }

    @Override
    public String breadcrumbLabel() {
      return this.actionEventType.name();
    }
  }

  private static final class UnresolvedContext extends ActionEditorContext {

    private UnresolvedContext(EditorScreen<?> screen) {
      super(screen);
    }

    @Override
    public ActionDataSet loadActionDataSet() {
      log.error("No valid action data set found for {}!", this.screen.getEasyNPCUUID());
      return null;
    }

    @Override
    public void saveActionDataSet(ActionDataSet actionDataSet) {
      log.error(
          "Unable to save Action Data Set {} for {}!", actionDataSet, this.screen.getEasyNPCUUID());
    }

    @Override
    public void openParentScreen() {
      log.error("No valid back navigation found for {}!", this.screen.getEasyNPCUUID());
      this.screen.openConfiguration(ConfigurationType.MAIN);
    }

    @Override
    public void openActionListEditor() {
      log.error("No valid navigation found for {}!", this.screen.getEasyNPCUUID());
      this.screen.openConfiguration(ConfigurationType.MAIN);
    }

    @Override
    public void openActionEntryEditor(ActionDataEntry actionDataEntry) {
      log.error(
          "Unable to open action data entry {} for {}!",
          actionDataEntry,
          this.screen.getEasyNPCUUID());
    }
  }
}
