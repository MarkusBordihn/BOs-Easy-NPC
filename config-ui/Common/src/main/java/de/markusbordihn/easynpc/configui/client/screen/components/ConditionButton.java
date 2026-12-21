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

import de.markusbordihn.easynpc.client.screen.components.Graphics;
import de.markusbordihn.easynpc.configui.Constants;
import de.markusbordihn.easynpc.network.components.TextComponent;
import net.minecraft.client.gui.GuiGraphicsExtractor;
import net.minecraft.client.gui.components.Button.OnPress;
import net.minecraft.network.chat.Component;

public class ConditionButton extends IconButton {

  private static final Icon ADD_ICON = new Icon(4, 3, 65, 104);
  private static final Icon EDIT_ICON = new Icon(3, 2, 64, 79);
  private static final Icon INDICATOR_ICON = new Icon(0, 0, 64, 178);

  public ConditionButton(int left, int top, int width, int conditionCount, OnPress onPress) {
    super(
        left,
        top,
        width,
        DEFAULT_HEIGHT,
        getLabel(conditionCount),
        conditionCount > 0 ? EDIT_ICON : ADD_ICON,
        onPress);
  }

  private static Component getLabel(int conditionCount) {
    if (conditionCount <= 0) {
      return TextComponent.getTranslatedConfigText("add_condition");
    } else if (conditionCount == 1) {
      return TextComponent.getTranslatedConfigText("edit_condition");
    }

    return TextComponent.getTranslatedConfigText("edit_conditions", String.valueOf(conditionCount));
  }

  public static void renderIndicator(GuiGraphicsExtractor guiGraphics, int x, int y) {
    Graphics.blit(
        guiGraphics,
        Constants.TEXTURE_CONFIGURATION,
        x,
        y,
        INDICATOR_ICON.textureX(),
        INDICATOR_ICON.textureY(),
        INDICATOR_ICON.width(),
        INDICATOR_ICON.height());
  }
}
