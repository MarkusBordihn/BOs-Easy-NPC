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

package de.markusbordihn.easynpc.configui.client.screen.components;

import net.minecraft.client.gui.GuiGraphics;
import net.minecraft.client.gui.components.Button.OnPress;
import net.minecraft.network.chat.Component;

public class DialogButtonButton extends IconButton {

  private static final Icon ICON = new Icon(4, 2, 80, 54);

  private final boolean hasCondition;

  public DialogButtonButton(int left, int top, int width, Component label, OnPress onPress) {
    this(left, top, width, label, false, onPress);
  }

  public DialogButtonButton(
      int left, int top, int width, Component label, boolean hasCondition, OnPress onPress) {
    super(left, top, width, DEFAULT_HEIGHT, label, ICON, onPress);
    this.hasCondition = hasCondition;
  }

  @Override
  public void renderButton(GuiGraphics guiGraphics, int left, int top, float partialTicks) {
    super.renderButton(guiGraphics, left, top, partialTicks);
    if (this.hasCondition) {
      ConditionButton.renderIndicator(
          guiGraphics, this.getX() + this.width - ICON.width() - 2, this.getY() + 2);
    }
  }
}
