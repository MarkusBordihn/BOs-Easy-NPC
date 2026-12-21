/*
 * Copyright 2023 Markus Bordihn
 *
 * Permission is hereby granted, free of charge, to any person obtaining a copy of this software
 * and associated documentation files (the "Software"), to deal in the Software without restriction,
 * including without limitation the rights to use, copy, modify, merge, publish, distribute,
 * sublicense, and/or sell copies of the Software, and to permit persons to whom the Software is
 * furnished to do so, subject to the following conditions:
 *
 * The above copyright notice and this permission notice shall be included in all copies or
 * substantial portions of the Software.
 *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR IMPLIED, INCLUDING
 * BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND
 * NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM,
 * DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
 * OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.
 */

package de.markusbordihn.easynpc.configui.client.screen;

import de.markusbordihn.easynpc.client.screen.Screen;
import de.markusbordihn.easynpc.client.screen.components.Text;
import de.markusbordihn.easynpc.configui.data.screen.AdditionalScreenData;
import de.markusbordihn.easynpc.configui.menu.ConfigUIMenu;
import de.markusbordihn.easynpc.network.components.TextComponent;
import net.minecraft.client.gui.GuiGraphicsExtractor;
import net.minecraft.client.gui.screens.ConfirmScreen;
import net.minecraft.client.multiplayer.ClientLevel;
import net.minecraft.client.player.LocalPlayer;
import net.minecraft.network.chat.CommonComponents;
import net.minecraft.network.chat.Component;
import net.minecraft.world.entity.player.Inventory;

public class EditorScreen<T extends ConfigUIMenu> extends Screen<T, AdditionalScreenData>
    implements ScreenInterface {

  protected final ClientLevel clientLevel;
  protected final LocalPlayer localPlayer;

  public EditorScreen(T menu, Inventory inventory, Component component) {
    super(menu, inventory, component, 328, 243);

    this.localPlayer = this.minecraftInstance.player;
    this.clientLevel = this.minecraftInstance.level;
  }

  protected void confirmDelete(String translationKey, String entryName, Runnable deleteAction) {
    if (this.minecraft == null) {
      return;
    }

    this.minecraft.setScreenAndShow(
        new ConfirmScreen(
            confirmed -> {
              if (confirmed) {
                deleteAction.run();
              } else {
                this.minecraft.setScreenAndShow(this);
              }
            },
            TextComponent.getTranslatedConfigText(translationKey + ".deleteQuestion"),
            TextComponent.getTranslatedConfigText(translationKey + ".deleteWarning", entryName),
            TextComponent.getTranslatedConfigText(translationKey + ".deleteButton"),
            CommonComponents.GUI_CANCEL));
  }

  @Override
  protected void renderLabels(GuiGraphicsExtractor guiGraphics, int x, int y) {
    if (!this.compactMode) {
      Text.drawString(
          guiGraphics,
          this.font,
          this.title,
          this.leftPos + this.titleLabelX,
          this.topPos + this.titleLabelY,
          4210752);
    }
  }
}
