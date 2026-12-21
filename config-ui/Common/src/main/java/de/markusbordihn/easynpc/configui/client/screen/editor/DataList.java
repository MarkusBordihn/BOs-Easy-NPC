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

import net.minecraft.client.Minecraft;
import net.minecraft.client.gui.GuiGraphicsExtractor;
import net.minecraft.client.gui.components.ObjectSelectionList;

public abstract class DataList<E extends DataListEntry<E>> extends ObjectSelectionList<E> {

  public static final int ENTRY_HEIGHT = 21;
  public static final int ROW_WIDTH = 309;

  protected DataList(Minecraft minecraft, Bounds bounds) {
    super(
        minecraft,
        bounds.width(),
        bounds.bottom() - bounds.top(),
        bounds.top(),
        bounds.entryHeight());
    this.setX(bounds.left());
  }

  @Override
  protected int addEntry(E entry) {
    entry.setEntryIndex(this.getItemCount());
    return super.addEntry(entry);
  }

  @Override
  public int getRowWidth() {
    return this.width;
  }

  @Override
  protected int scrollBarX() {
    return this.getX() + this.getWidth() - 6;
  }

  @Override
  protected void extractSelection(GuiGraphicsExtractor guiGraphics, E entry, int color) {}

  @Override
  protected void extractListSeparators(GuiGraphicsExtractor guiGraphics) {}

  @Override
  protected void extractListBackground(GuiGraphicsExtractor guiGraphics) {}

  public record Bounds(int width, int left, int top, int bottom, int entryHeight) {

    public int entryTop(int entryIndex) {
      return this.top + 4 + entryIndex * this.entryHeight;
    }
  }
}
