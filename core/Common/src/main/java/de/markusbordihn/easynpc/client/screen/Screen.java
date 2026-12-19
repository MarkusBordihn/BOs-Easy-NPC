/*
 * Copyright 2022 Markus Bordihn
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

package de.markusbordihn.easynpc.client.screen;

import com.mojang.blaze3d.platform.InputConstants;
import com.mojang.blaze3d.platform.Window;
import de.markusbordihn.easynpc.Constants;
import de.markusbordihn.easynpc.client.screen.components.CloseButton;
import de.markusbordihn.easynpc.client.screen.components.OverlayWidget;
import de.markusbordihn.easynpc.client.screen.components.Text;
import de.markusbordihn.easynpc.data.screen.AdditionalScreenDataInterface;
import de.markusbordihn.easynpc.data.screen.ScreenData;
import de.markusbordihn.easynpc.entity.easynpc.EasyNPC;
import de.markusbordihn.easynpc.menu.ScreenMenuInterface;
import java.util.UUID;
import net.minecraft.client.Minecraft;
import net.minecraft.client.gui.GuiGraphicsExtractor;
import net.minecraft.client.gui.components.Button;
import net.minecraft.client.gui.components.events.GuiEventListener;
import net.minecraft.client.gui.screens.inventory.MenuAccess;
import net.minecraft.client.input.KeyEvent;
import net.minecraft.client.input.MouseButtonEvent;
import net.minecraft.network.chat.Component;
import net.minecraft.world.entity.player.Inventory;
import net.minecraft.world.inventory.AbstractContainerMenu;
import org.apache.logging.log4j.LogManager;
import org.apache.logging.log4j.Logger;
import org.lwjgl.sdl.SDLMouse;

public class Screen<
        T extends AbstractContainerMenu & ScreenMenuInterface<D>,
        D extends AdditionalScreenDataInterface>
    extends net.minecraft.client.gui.screens.Screen implements MenuAccess<T>, ScreenInterface<D> {

  protected static final Logger log = LogManager.getLogger(Constants.LOG_NAME);
  private static final int UPDATE_TICKS = 8;
  protected static double formerMouseX = -1;
  protected static double formerMouseY = -1;
  protected final Minecraft minecraftInstance;
  protected final T menu;
  protected final int imageWidth;
  protected final int imageHeight;
  protected float xMouse;
  protected float yMouse;
  protected int rightPos;
  protected int bottomPos;
  protected boolean renderBackground = true;
  protected boolean deferOverlayRendering = false;
  protected boolean showCloseButton = true;
  protected boolean renderDefaultScreenBackground = true;
  protected Button closeButton = null;
  protected boolean compactMode = false;
  protected int titleLabelX;
  protected int titleLabelY;
  protected int leftPos;
  protected int topPos;
  private int updateTicker = 0;
  private boolean containerClosed = false;

  protected Screen(T menu, Inventory inventory, Component component) {
    this(menu, inventory, component, 318, 243);
  }

  protected Screen(T menu, Inventory inventory, Component component, int width, int height) {
    super(component);

    this.imageWidth = width;
    this.imageHeight = height;

    this.menu = menu;

    this.minecraftInstance = Minecraft.getInstance();
  }

  protected static void resetFormerMousePosition() {
    setFormerMousePosition(-1, -1);
  }

  protected static void setFormerMousePosition(double x, double y) {
    formerMouseX = x;
    formerMouseY = y;
  }

  @Override
  public UUID getEasyNPCUUID() {
    return this.menu.getNpcUUID();
  }

  @Override
  public EasyNPC<?> getEasyNPC() {
    return this.menu.getEasyNPC();
  }

  @Override
  public ScreenData getScreenData() {
    return this.menu.getScreenData();
  }

  @Override
  public D getAdditionalScreenData() {
    return this.menu.getAdditionalScreenData();
  }

  @Override
  public boolean isPauseScreen() {
    return false;
  }

  @Override
  protected void init() {
    super.init();

    this.compactMode = this.height < 260;

    this.titleLabelX = 7;
    this.titleLabelY = -9;
    this.topPos = (this.height - this.imageHeight) / 2 + (this.compactMode ? 2 : 10);
    this.leftPos = (this.width - this.imageWidth) / 2;
    this.rightPos = this.leftPos + this.imageWidth;
    this.bottomPos = this.topPos + this.imageHeight;

    // MouseHandler#releaseMouse only centers the cursor while the window is active.
    if (formerMouseX > 0 && formerMouseY > 0 && this.minecraftInstance.isWindowActive()) {
      SDLMouse.SDL_WarpMouseInWindow(
          this.minecraftInstance.getWindow().handle(), (float) formerMouseX, (float) formerMouseY);
    }
    resetFormerMousePosition();

    if (this.showCloseButton) {
      this.closeButton =
          this.addRenderableWidget(
              new CloseButton(this.rightPos - 10, this.topPos + 1, onPress -> this.onClose()));
    }
  }

  @Override
  public boolean mouseClicked(MouseButtonEvent mouseButtonEvent, boolean doubleClick) {
    Window window = Minecraft.getInstance().getWindow();
    setFormerMousePosition(
        mouseButtonEvent.x() * window.getScreenWidth() / window.getGuiScaledWidth(),
        mouseButtonEvent.y() * window.getScreenHeight() / window.getGuiScaledHeight());
    return super.mouseClicked(mouseButtonEvent, doubleClick);
  }

  @Override
  public void extractRenderState(GuiGraphicsExtractor guiGraphics) {
    int x = guiGraphics.mouseX();
    int y = guiGraphics.mouseY();
    float partialTicks = guiGraphics.partialTicks();
    this.xMouse = x;
    this.yMouse = y;
    super.extractRenderState(guiGraphics);
    if (!this.deferOverlayRendering) {
      this.extractOverlayRenderState(guiGraphics, x, y, partialTicks);
    }
  }

  protected void extractOverlayRenderState(
      GuiGraphicsExtractor guiGraphics, int x, int y, float partialTicks) {
    boolean stratumStarted = false;
    for (GuiEventListener child : this.children()) {
      if (!(child instanceof OverlayWidget overlayWidget) || !overlayWidget.hasOverlay()) {
        continue;
      }

      if (!stratumStarted) {
        guiGraphics.nextStratum();
        stratumStarted = true;
      }
      overlayWidget.renderOverlay(guiGraphics, x, y, partialTicks);
    }
  }

  @Override
  public void extractBackground(GuiGraphicsExtractor guiGraphics) {
    int x = guiGraphics.mouseX();
    int y = guiGraphics.mouseY();
    float partialTicks = guiGraphics.partialTicks();
    if (this.renderBackground) {
      super.extractBackground(guiGraphics);
    }
    this.renderBg(guiGraphics, partialTicks, x, y);
    this.renderLabels(guiGraphics, x, y);
  }

  protected void renderBg(
      GuiGraphicsExtractor guiGraphics, float partialTicks, int mouseX, int mouseY) {
    if (this.renderDefaultScreenBackground) {
      this.renderDefaultScreenBg(guiGraphics, this.leftPos, this.topPos, this.compactMode);
    }
  }

  protected void renderLabels(GuiGraphicsExtractor guiGraphics, int x, int y) {
    Text.drawString(
        guiGraphics,
        this.font,
        this.title,
        this.leftPos + this.titleLabelX,
        this.topPos + this.titleLabelY,
        4210752);
  }

  protected void updateTick() {}

  protected int getUpdateTickInterval() {
    return UPDATE_TICKS;
  }

  @Override
  public final void tick() {
    super.tick();
    if (this.minecraft.player.isAlive()
        && !this.minecraft.player.isRemoved()
        && this.updateTicker++ % this.getUpdateTickInterval() == 0) {
      this.updateTick();
    }
  }

  @Override
  public void onClose() {
    resetFormerMousePosition();
    if (!this.containerClosed && this.minecraft != null && this.minecraft.player != null) {
      this.containerClosed = true;
      this.minecraft.player.closeContainer();
    }
    super.onClose();
  }

  @Override
  public void removed() {
    if (!this.containerClosed
        && this.minecraft != null
        && this.minecraft.player != null
        && !this.isSwitchingToAnotherEasyNPCScreen(null)) {
      resetFormerMousePosition();
      this.containerClosed = true;
      this.minecraft.player.closeContainer();
    }

    super.removed();
  }

  @Override
  public boolean keyPressed(KeyEvent keyEvent) {
    int keyCode = keyEvent.input();
    boolean isConsumedKey =
        keyCode == InputConstants.KEY_RETURN
            || keyCode == InputConstants.KEY_NUMPADENTER
            || keyCode == InputConstants.KEY_I;
    if (!isConsumedKey && keyCode != InputConstants.KEY_E) {
      return super.keyPressed(keyEvent);
    }

    return isConsumedKey;
  }

  @Override
  public T getMenu() {
    return this.menu;
  }
}
