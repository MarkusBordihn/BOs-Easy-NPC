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
import net.minecraft.client.gui.GuiGraphics;
import net.minecraft.client.gui.components.ObjectSelectionList;

public abstract class DataList<E extends DataListEntry<E>> extends ObjectSelectionList<E> {

  public static final int ENTRY_HEIGHT = 21;
  public static final int ROW_WIDTH = 309;

  private final int leftPos;

  protected DataList(Minecraft minecraft, Bounds bounds) {
    super(
        minecraft,
        bounds.width(),
        bounds.bottom() - bounds.top(),
        bounds.top(),
        bounds.entryHeight());
    this.leftPos = bounds.left();
    this.setRenderHeader(false, 0);
  }

  @Override
  protected int getScrollbarPosition() {
    return this.leftPos + ROW_WIDTH - 1;
  }

  @Override
  protected void renderSelection(
      GuiGraphics guiGraphics, int unused1, int unused2, int unused3, int unused4, int unused5) {}

  @Override
  protected void renderListSeparators(GuiGraphics guiGraphics) {}

  @Override
  protected void renderListBackground(GuiGraphics guiGraphics) {}

  public record Bounds(int width, int left, int top, int bottom, int entryHeight) {

    public int entryTop(int entryIndex) {
      return this.top + 4 + entryIndex * this.entryHeight;
    }
  }
}
