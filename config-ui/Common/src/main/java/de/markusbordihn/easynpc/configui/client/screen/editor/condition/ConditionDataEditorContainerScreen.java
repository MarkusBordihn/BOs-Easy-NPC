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

package de.markusbordihn.easynpc.configui.client.screen.editor.condition;

import de.markusbordihn.easynpc.client.screen.components.Text;
import de.markusbordihn.easynpc.configui.Constants;
import de.markusbordihn.easynpc.configui.client.screen.components.ActionButton;
import de.markusbordihn.easynpc.configui.client.screen.editor.DataListEditorScreen;
import de.markusbordihn.easynpc.configui.menu.editor.EditorMenu;
import de.markusbordihn.easynpc.data.condition.ConditionDataEntry;
import de.markusbordihn.easynpc.data.condition.ConditionDataSet;
import de.markusbordihn.easynpc.data.condition.ConditionType;
import net.minecraft.client.gui.GuiGraphicsExtractor;
import net.minecraft.client.gui.components.Button;
import net.minecraft.network.chat.Component;
import net.minecraft.world.entity.player.Inventory;

public class ConditionDataEditorContainerScreen<T extends EditorMenu>
    extends DataListEditorScreen<T> {

  private final ConditionDataSet conditionDataSet;
  private final ConditionEditorContext context;

  public ConditionDataEditorContainerScreen(T menu, Inventory inventory, Component component) {
    super(menu, inventory, component, ConditionDataListEntry.COLUMNS);
    this.context = ConditionEditorContext.resolve(this);
    this.conditionDataSet = this.context.loadConditionDataSet();
  }

  private void handleDeleteConditionDataEntry(ConditionDataEntry conditionDataEntry) {
    if (conditionDataEntry.getId().equals(Constants.EMPTY_UUID)) {
      return;
    }

    this.confirmDelete(
        "removeConditionDataEntry",
        conditionDataEntry.conditionType().name(),
        () -> {
          this.conditionDataSet.remove(conditionDataEntry.getId());
          this.context.saveConditionDataSet(this.conditionDataSet);
          this.context.openConditionListEditor();
        });
  }

  @Override
  public void init() {
    super.init();

    Button homeButton = this.addHomeButton(onPress -> this.context.openParentEditor());
    Button contextButton =
        this.addRenderableWidget(
            this.context.createBreadcrumbButton(
                homeButton.getX() + homeButton.getWidth(),
                this.topPos + NAVIGATION_TOP_OFFSET,
                NAVIGATION_BUTTON_WIDTH));
    Button conditionsButton =
        this.addRenderableWidget(
            new ActionButton(
                contextButton.getX() + contextButton.getWidth(),
                this.topPos + NAVIGATION_TOP_OFFSET,
                NAVIGATION_BUTTON_WIDTH,
                "Conditions",
                onPress -> {}));
    conditionsButton.active = false;

    this.addNewEntryButton(
        FOOTER_BUTTON_TOP_OFFSET + 5,
        "condition.add",
        onPress ->
            this.context.openConditionEntryEditor(
                new ConditionDataEntry(ConditionType.SCOREBOARD)));

    this.addDataList(
        new ConditionDataList(
            this.conditionDataSet,
            this.minecraft,
            this.getDataListBounds(),
            this.context::openConditionEntryEditor,
            this::handleDeleteConditionDataEntry));
  }

  @Override
  public void extractRenderState(
      GuiGraphicsExtractor guiGraphics, int x, int y, float partialTicks) {
    super.extractRenderState(guiGraphics, x, y, partialTicks);

    Text.drawConfigString(
        guiGraphics,
        this.font,
        "condition.info.and_logic",
        this.leftPos + LIST_LEFT_OFFSET + 5,
        this.topPos + LIST_BOTTOM_OFFSET + 5,
        Constants.FONT_COLOR_DARK_RED);
  }
}
