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

import de.markusbordihn.easynpc.configui.Constants;
import de.markusbordihn.easynpc.network.components.TextComponent;
import net.minecraft.client.gui.GuiGraphicsExtractor;
import net.minecraft.client.gui.components.AbstractWidget;
import net.minecraft.client.gui.components.Tooltip;
import net.minecraft.client.gui.narration.NarratedElementType;
import net.minecraft.client.gui.narration.NarrationElementOutput;
import net.minecraft.client.input.MouseButtonEvent;
import net.minecraft.client.renderer.RenderPipelines;
import net.minecraft.network.chat.Component;

public class LabelIcon extends AbstractWidget {

  private static final int DEFAULT_SIZE = 12;
  private final int spriteX;
  private final int spriteY;

  public LabelIcon(int left, int top, int spriteX, int spriteY, Component tooltip) {
    super(left, top, DEFAULT_SIZE, DEFAULT_SIZE, tooltip);
    this.spriteX = spriteX;
    this.spriteY = spriteY;
    this.setTooltip(Tooltip.create(tooltip));
  }

  public LabelIcon(int left, int top, int spriteX, int spriteY, String tooltipTranslationKey) {
    this(
        left, top, spriteX, spriteY, TextComponent.getTranslatedConfigText(tooltipTranslationKey));
  }

  protected boolean usesActiveSprite() {
    return this.active;
  }

  @Override
  protected void extractWidgetRenderState(
      GuiGraphicsExtractor guiGraphics, int mouseX, int mouseY, float partialTicks) {
    guiGraphics.blit(
        RenderPipelines.GUI_TEXTURED,
        Constants.TEXTURE_CONFIGURATION,
        this.getX(),
        this.getY(),
        this.spriteX,
        this.usesActiveSprite() ? this.spriteY : this.spriteY + DEFAULT_SIZE,
        this.width,
        this.height,
        256,
        256);
  }

  @Override
  protected void updateWidgetNarration(NarrationElementOutput narrationElementOutput) {
    narrationElementOutput.add(NarratedElementType.HINT, this.getMessage());
  }

  @Override
  public boolean mouseClicked(MouseButtonEvent mouseButtonEvent, boolean doubleClick) {
    return false;
  }
}
