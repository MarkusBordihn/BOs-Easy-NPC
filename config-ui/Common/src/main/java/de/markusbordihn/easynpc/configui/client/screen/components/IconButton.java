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

import de.markusbordihn.easynpc.client.screen.components.SpriteButton;
import de.markusbordihn.easynpc.configui.Constants;
import de.markusbordihn.easynpc.network.components.TextComponent;
import net.minecraft.client.gui.components.Button.OnPress;
import net.minecraft.network.chat.Component;

public abstract class IconButton extends SpriteButton {

  protected IconButton(
      int left, int top, int width, int height, String label, Icon icon, OnPress onPress) {
    this(left, top, width, height, TextComponent.getTextComponent(label), icon, onPress);
  }

  protected IconButton(
      int left, int top, int width, int height, Component label, Icon icon, OnPress onPress) {
    super(
        left,
        top,
        width,
        height,
        label,
        Constants.TEXTURE_CONFIGURATION,
        icon.insetX(),
        icon.insetY(),
        icon.textureX(),
        icon.textureY(),
        icon.width(),
        icon.height(),
        onPress);
  }

  protected record Icon(
      int insetX, int insetY, int textureX, int textureY, int width, int height) {

    private static final int DEFAULT_SIZE = 12;
    private static final int TALL_BUTTON_INSET = 2;

    protected Icon(int insetX, int insetY, int textureX, int textureY) {
      this(insetX, insetY, textureX, textureY, DEFAULT_SIZE, DEFAULT_SIZE);
    }

    protected Icon insetForButtonHeight(int buttonHeight) {
      if (buttonHeight <= DEFAULT_HEIGHT) {
        return this;
      }

      return new Icon(
          this.insetX + TALL_BUTTON_INSET,
          this.insetY + TALL_BUTTON_INSET,
          this.textureX,
          this.textureY,
          this.width,
          this.height);
    }
  }
}
