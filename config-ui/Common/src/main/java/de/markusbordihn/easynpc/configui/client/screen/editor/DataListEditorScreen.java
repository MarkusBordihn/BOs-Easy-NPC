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

package de.markusbordihn.easynpc.configui.client.screen.editor;

import de.markusbordihn.easynpc.client.screen.components.Text;
import de.markusbordihn.easynpc.client.screen.components.TextButton;
import de.markusbordihn.easynpc.configui.Constants;
import de.markusbordihn.easynpc.configui.client.screen.EditorScreen;
import de.markusbordihn.easynpc.configui.client.screen.components.AddButton;
import de.markusbordihn.easynpc.configui.menu.editor.EditorMenu;
import net.minecraft.client.gui.GuiGraphicsExtractor;
import net.minecraft.client.gui.components.Button;
import net.minecraft.client.gui.components.Button.OnPress;
import net.minecraft.network.chat.Component;
import net.minecraft.world.entity.player.Inventory;

public abstract class DataListEditorScreen<T extends EditorMenu> extends EditorScreen<T> {

  protected static final int NAVIGATION_BUTTON_WIDTH = 140;
  protected static final int NAVIGATION_TOP_OFFSET = 3;
  protected static final int LIST_LEFT_OFFSET = 5;
  protected static final int LIST_BOTTOM_OFFSET = 200;
  protected static final int FOOTER_BUTTON_TOP_OFFSET = 210;

  private static final int LIST_TOP_OFFSET = 40;
  private static final int LIST_RIGHT_OFFSET = LIST_LEFT_OFFSET + DataList.ROW_WIDTH;
  private static final int LIST_WIDTH = 314;
  private static final int HEADER_TOP_OFFSET = 25;
  private static final int HEADER_HEIGHT = 18;
  private static final int FOOTER_HEIGHT = 31;
  private static final int COLOR_LIST_BACKGROUND = 0xffeeeeee;
  private static final int COLOR_HEADER_BACKGROUND = 0xffaaaaaa;
  private static final int COLOR_FOOTER_BACKGROUND = 0xffc6c6c6;
  private static final int COLOR_SEPARATOR = 0xff666666;

  private final DataListColumns columns;
  private Button newEntryButton;
  private DataList<?> dataList;

  protected DataListEditorScreen(
      T menu, Inventory inventory, Component component, DataListColumns columns) {
    super(menu, inventory, component);
    this.columns = columns;
  }

  protected Button addHomeButton(OnPress onPress) {
    return this.addRenderableWidget(
        new TextButton(
            this.leftPos + 3, this.topPos + NAVIGATION_TOP_OFFSET, 10, 16, "<", onPress));
  }

  protected void addNewEntryButton(int topOffset, String label, OnPress onPress) {
    this.newEntryButton =
        this.addRenderableWidget(
            new AddButton(this.leftPos + 7, this.topPos + topOffset, 300, label, onPress));
  }

  protected void addDataList(DataList<?> dataList) {
    this.dataList = this.addWidget(dataList);
  }

  protected DataList.Bounds getDataListBounds() {
    return new DataList.Bounds(
        LIST_WIDTH,
        this.leftPos + LIST_LEFT_OFFSET,
        this.topPos + LIST_TOP_OFFSET,
        this.topPos + LIST_BOTTOM_OFFSET,
        DataList.ENTRY_HEIGHT);
  }

  @Override
  public void extractRenderState(
      GuiGraphicsExtractor guiGraphics, int x, int y, float partialTicks) {
    super.extractRenderState(guiGraphics, x, y, partialTicks);

    this.fillListArea(
        guiGraphics, HEADER_TOP_OFFSET + 5, LIST_BOTTOM_OFFSET, COLOR_LIST_BACKGROUND);
    if (this.dataList != null) {
      this.dataList.extractRenderState(guiGraphics, x, y, partialTicks);
    }

    this.renderHeader(guiGraphics);
    this.renderFooter(guiGraphics, x, y, partialTicks);
  }

  private void fillListArea(
      GuiGraphicsExtractor guiGraphics, int topOffset, int bottomOffset, int color) {
    guiGraphics.fill(
        this.leftPos + LIST_LEFT_OFFSET,
        this.topPos + topOffset,
        this.leftPos + LIST_RIGHT_OFFSET,
        this.topPos + bottomOffset,
        color);
  }

  private void renderHeader(GuiGraphicsExtractor guiGraphics) {
    this.fillListArea(
        guiGraphics,
        HEADER_TOP_OFFSET,
        HEADER_TOP_OFFSET + HEADER_HEIGHT,
        COLOR_HEADER_BACKGROUND);

    int headerLeft = this.leftPos + 10;
    int headerTop = this.topPos + HEADER_TOP_OFFSET + 5;
    Text.drawString(
        guiGraphics,
        this.font,
        "ID",
        headerLeft + this.columns.idLeft(),
        headerTop,
        Constants.FONT_COLOR_BLACK);
    Text.drawConfigString(
        guiGraphics,
        this.font,
        "type",
        headerLeft + this.columns.typeLeft(),
        headerTop,
        Constants.FONT_COLOR_BLACK);
    Text.drawConfigString(
        guiGraphics,
        this.font,
        "value",
        headerLeft + this.columns.valueLeft(),
        headerTop,
        Constants.FONT_COLOR_BLACK);
    Text.drawString(
        guiGraphics,
        this.font,
        "Action",
        headerLeft + this.columns.optionsLeft(),
        headerTop,
        Constants.FONT_COLOR_BLACK);

    this.renderHeaderSeparator(guiGraphics, headerLeft + this.columns.typeLeft());
    this.renderHeaderSeparator(guiGraphics, headerLeft + this.columns.valueLeft());
    this.renderHeaderSeparator(guiGraphics, headerLeft + this.columns.optionsLeft());
  }

  private void renderHeaderSeparator(GuiGraphicsExtractor guiGraphics, int columnLeft) {
    int separatorTop = this.topPos + HEADER_TOP_OFFSET;
    guiGraphics.fill(
        columnLeft - 3,
        separatorTop,
        columnLeft - 2,
        separatorTop + HEADER_HEIGHT,
        COLOR_SEPARATOR);
  }

  private void renderFooter(GuiGraphicsExtractor guiGraphics, int x, int y, float partialTicks) {
    this.fillListArea(
        guiGraphics,
        LIST_BOTTOM_OFFSET,
        LIST_BOTTOM_OFFSET + FOOTER_HEIGHT,
        COLOR_FOOTER_BACKGROUND);
    if (this.newEntryButton != null) {
      this.newEntryButton.extractRenderState(guiGraphics, x, y, partialTicks);
    }
  }
}
