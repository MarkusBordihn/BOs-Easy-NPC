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

package de.markusbordihn.easynpc.configui.client.screen.editor.action;

import de.markusbordihn.easynpc.configui.client.screen.components.ActionsButton;
import de.markusbordihn.easynpc.configui.client.screen.components.DialogButtonButton;
import de.markusbordihn.easynpc.configui.client.screen.editor.DataListEditorScreen;
import de.markusbordihn.easynpc.configui.menu.editor.EditorMenu;
import de.markusbordihn.easynpc.data.action.ActionDataEntry;
import de.markusbordihn.easynpc.data.action.ActionDataSet;
import net.minecraft.client.gui.components.Button;
import net.minecraft.network.chat.Component;
import net.minecraft.world.entity.player.Inventory;

public class ActionDataEditorContainerScreen<T extends EditorMenu> extends DataListEditorScreen<T> {

  private final ActionDataSet actionDataSet;
  private final ActionEditorContext context;

  public ActionDataEditorContainerScreen(T menu, Inventory inventory, Component component) {
    super(menu, inventory, component, ActionDataListEntry.COLUMNS);
    this.context = ActionEditorContext.resolve(this);
    this.actionDataSet = this.context.loadActionDataSet();
  }

  @Override
  public void init() {
    super.init();

    Button previousButton = this.addHomeButton(onPress -> this.context.openParentScreen());
    if (this.context.isDialogButtonContext()) {
      previousButton =
          this.addRenderableWidget(
              new DialogButtonButton(
                  previousButton.getX() + previousButton.getWidth(),
                  this.topPos + NAVIGATION_TOP_OFFSET,
                  NAVIGATION_BUTTON_WIDTH,
                  this.getDialogButtonData().getButtonName(21),
                  onPress -> this.context.openParentScreen()));
    }

    Button actionsButton =
        this.addRenderableWidget(
            new ActionsButton(
                previousButton.getX() + previousButton.getWidth(),
                this.topPos + NAVIGATION_TOP_OFFSET,
                NAVIGATION_BUTTON_WIDTH,
                this.context.breadcrumbLabel(),
                onPress -> this.context.openActionListEditor()));
    actionsButton.active = false;

    this.addNewEntryButton(
        FOOTER_BUTTON_TOP_OFFSET,
        "action.add",
        onPress -> this.context.openActionEntryEditor(new ActionDataEntry()));

    this.addDataList(
        new ActionDataList(
            this.actionDataSet,
            this.minecraft,
            this.getDataListBounds(),
            this::handleMoveUpOrderActionDataEntry,
            this::handleMoveDownOrderActionDataEntry,
            this::handleEditActionDataEntry,
            this::handleDeleteActionDataEntry));
  }

  private void handleDeleteActionDataEntry(ActionDataEntry actionDataEntry) {
    if (!actionDataEntry.isValidAndNotEmpty()) {
      return;
    }

    this.confirmDelete(
        "removeActionDataEntry",
        actionDataEntry.actionDataType().name(),
        () -> {
          this.actionDataSet.remove(actionDataEntry.id());
          this.saveAndReopenActionDataSet();
        });
  }

  private void handleEditActionDataEntry(ActionDataEntry actionDataEntry) {
    log.debug("Editing Action Data Entry {}: {}", actionDataEntry.id(), actionDataEntry);
    this.context.openActionEntryEditor(actionDataEntry);
  }

  private void handleMoveUpOrderActionDataEntry(ActionDataEntry actionDataEntry) {
    log.debug("Moving up Action Data Entry {}: {}", actionDataEntry.id(), actionDataEntry);
    this.actionDataSet.moveUp(actionDataEntry);
    this.saveAndReopenActionDataSet();
  }

  private void handleMoveDownOrderActionDataEntry(ActionDataEntry actionDataEntry) {
    log.debug("Moving down Action Data Entry {}: {}", actionDataEntry.id(), actionDataEntry);
    this.actionDataSet.moveDown(actionDataEntry);
    this.saveAndReopenActionDataSet();
  }

  private void saveAndReopenActionDataSet() {
    this.context.saveActionDataSet(this.actionDataSet);
    this.context.openActionListEditor();
  }
}
