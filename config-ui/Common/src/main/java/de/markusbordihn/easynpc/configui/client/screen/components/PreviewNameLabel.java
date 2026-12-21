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

package de.markusbordihn.easynpc.configui.client.screen.components;

import de.markusbordihn.easynpc.client.screen.components.Text;
import de.markusbordihn.easynpc.utils.TextUtils;
import net.minecraft.client.gui.Font;
import net.minecraft.client.gui.GuiGraphics;

public record PreviewNameLabel(Font font, int previewLeft, int previewTop) {

  private static final float SCALING = 0.7f;
  private static final int LINE_HEIGHT = 10;

  public void renderLine(
      GuiGraphics guiGraphics,
      int line,
      String name,
      int color,
      int maxLength,
      int mouseX,
      int mouseY) {
    guiGraphics.pose().pushPose();
    guiGraphics.pose().translate(0, 0, 100);
    guiGraphics.pose().scale(SCALING, SCALING, SCALING);
    Text.drawLimitedHoverString(
        guiGraphics,
        this.font,
        TextUtils.normalizeString(name),
        Math.round((this.previewLeft - 21f) / SCALING),
        Math.round((this.previewTop - 76f) / SCALING) + line * LINE_HEIGHT,
        color,
        maxLength,
        Math.round(mouseX / SCALING),
        Math.round(mouseY / SCALING));
    guiGraphics.pose().popPose();
  }
}
