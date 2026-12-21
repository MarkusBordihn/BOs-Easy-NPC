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

import de.markusbordihn.easynpc.client.screen.components.DrawBorder;
import de.markusbordihn.easynpc.client.screen.components.Text;
import de.markusbordihn.easynpc.configui.Constants;
import de.markusbordihn.easynpc.configui.client.screen.components.DeleteButton;
import de.markusbordihn.easynpc.configui.client.screen.components.EditButton;
import net.minecraft.client.Minecraft;
import net.minecraft.client.gui.Font;
import net.minecraft.client.gui.GuiGraphicsExtractor;
import net.minecraft.client.gui.components.ObjectSelectionList;
import net.minecraft.client.input.MouseButtonEvent;

public abstract class DataListEntry<E extends DataListEntry<E>>
    extends ObjectSelectionList.Entry<E> {

  protected static final int BUTTON_SPACING = 2;
  protected static final int BUTTON_SIZE = 18;
  protected static final int OPTIONS_BUTTON_OFFSET = 4;

  private static final int FIELD_LEFT_OFFSET = 5;
  private static final int FIELD_TOP_OFFSET = 8;
  private static final int BUTTON_TOP_OFFSET = 3;
  private static final int COLUMN_SEPARATOR_OFFSET = 3;
  private static final int COLOR_SEPARATOR_LINE = 0xffaaaaaa;
  private static final int COLOR_COLUMN_SEPARATOR = 0xff666666;

  protected final Font font;
  protected final EditButton editButton;
  protected final DeleteButton deleteButton;
  private final DataListColumns columns;
  private final int leftPos;
  private int entryIndex;

  protected DataListEntry(
      Minecraft minecraft,
      DataListColumns columns,
      int leftPos,
      int topPos,
      int editButtonLeft,
      Runnable onEdit,
      Runnable onDelete) {
    this.font = minecraft.font;
    this.columns = columns;
    this.leftPos = leftPos;
    this.editButton =
        new EditButton(editButtonLeft, topPos, BUTTON_SIZE, BUTTON_SIZE, onPress -> onEdit.run());
    this.deleteButton =
        new DeleteButton(
            this.editButton.getX() + this.editButton.getWidth() + BUTTON_SPACING,
            topPos,
            onPress -> onDelete.run());
  }

  void setEntryIndex(int entryIndex) {
    this.entryIndex = entryIndex;
  }

  protected abstract String getTypeTranslationKey();

  protected abstract void renderValuePreview(
      GuiGraphicsExtractor guiGraphics, int valueLeft, int valueTop, int mouseX, int mouseY);

  protected void renderButtons(
      GuiGraphicsExtractor guiGraphics,
      int entryId,
      int top,
      int mouseX,
      int mouseY,
      float partialTicks) {
    this.editButton.setY(top);
    this.editButton.extractRenderState(guiGraphics, mouseX, mouseY, partialTicks);
    this.deleteButton.setY(top);
    this.deleteButton.extractRenderState(guiGraphics, mouseX, mouseY, partialTicks);
  }

  @Override
  public boolean mouseClicked(MouseButtonEvent mouseButtonEvent, boolean doubleClick) {
    super.mouseClicked(mouseButtonEvent, doubleClick);
    this.editButton.mouseClicked(mouseButtonEvent, doubleClick);
    this.deleteButton.mouseClicked(mouseButtonEvent, doubleClick);
    return mouseButtonEvent.button() == 0;
  }

  @Override
  public void extractContent(
      GuiGraphicsExtractor guiGraphics,
      int mouseX,
      int mouseY,
      boolean isHovered,
      float partialTicks) {
    int top = this.getY();
    int separatorTop = top + this.getHeight() + 1;
    guiGraphics.fill(
        this.leftPos,
        separatorTop,
        this.leftPos + DataList.ROW_WIDTH,
        separatorTop + 1,
        COLOR_SEPARATOR_LINE);

    int fieldsLeft = this.leftPos + FIELD_LEFT_OFFSET;
    int fieldTop = top + FIELD_TOP_OFFSET;
    Text.drawString(
        guiGraphics,
        this.font,
        String.valueOf(this.entryIndex),
        fieldsLeft + this.columns.idLeft() + 2,
        fieldTop,
        Constants.FONT_COLOR_BLACK);
    Text.drawConfigString(
        guiGraphics,
        this.font,
        this.getTypeTranslationKey(),
        fieldsLeft + this.columns.typeLeft() + 2,
        fieldTop,
        Constants.FONT_COLOR_BLACK);
    this.renderValuePreview(
        guiGraphics, fieldsLeft + this.columns.valueLeft() + 2, fieldTop, mouseX, mouseY);

    this.renderButtons(
        guiGraphics, this.entryIndex, top + BUTTON_TOP_OFFSET, mouseX, mouseY, partialTicks);

    this.renderColumnSeparator(guiGraphics, this.columns.typeLeft(), top);
    this.renderColumnSeparator(guiGraphics, this.columns.valueLeft(), top);
    this.renderColumnSeparator(guiGraphics, this.columns.optionsLeft(), top);
  }

  private void renderColumnSeparator(GuiGraphicsExtractor guiGraphics, int columnLeft, int top) {
    DrawBorder.drawVerticalSeparator(
        guiGraphics,
        this.leftPos + FIELD_LEFT_OFFSET + columnLeft - COLUMN_SEPARATOR_OFFSET,
        top - 1,
        DataList.ENTRY_HEIGHT,
        COLOR_COLUMN_SEPARATOR);
  }
}
