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

package de.markusbordihn.easynpc.configui.client.screen.configuration.skin;

import de.markusbordihn.easynpc.configui.Constants;
import de.markusbordihn.easynpc.configui.client.renderer.screen.EntityConfigScreenRenderer;
import de.markusbordihn.easynpc.configui.client.screen.components.PreviewNameLabel;
import de.markusbordihn.easynpc.configui.client.screen.components.SkinSelectionButton;
import de.markusbordihn.easynpc.configui.menu.configuration.ConfigurationMenu;
import de.markusbordihn.easynpc.configui.network.NetworkMessageHandlerManager;
import de.markusbordihn.easynpc.data.profession.Profession;
import de.markusbordihn.easynpc.data.render.EntityRenderConfig;
import de.markusbordihn.easynpc.data.render.EntityRenderOverrides;
import de.markusbordihn.easynpc.data.skin.SkinDataEntry;
import de.markusbordihn.easynpc.data.skin.SkinType;
import de.markusbordihn.easynpc.entity.easynpc.data.ProfessionDataCapable;
import de.markusbordihn.easynpc.entity.easynpc.data.SkinDataCapable;
import de.markusbordihn.easynpc.entity.easynpc.data.VariantDataCapable;
import java.util.ArrayList;
import net.minecraft.client.gui.GuiGraphicsExtractor;
import net.minecraft.client.gui.components.Button;
import net.minecraft.network.chat.Component;
import net.minecraft.world.entity.npc.villager.Villager;
import net.minecraft.world.entity.player.Inventory;

public class DefaultSkinConfigurationScreen<T extends ConfigurationMenu>
    extends SkinConfigurationScreen<T> {

  protected int numOfVariants = 0;

  public DefaultSkinConfigurationScreen(T menu, Inventory inventory, Component component) {
    super(menu, inventory, component);
    this.maxSkinsPerPage = 10;
  }

  private void renderSkins(GuiGraphicsExtractor guiGraphics, int mouseX, int mouseY) {
    if (this.getEasyNPCEntity() == null) {
      return;
    }

    int skinPosition = 0;
    this.skinButtons = new ArrayList<>();
    VariantDataCapable<?> variantData = this.getEasyNPC().getEasyNPCVariantData();

    for (int i = this.skinStartIndex;
        i < this.numOfSkins && i < this.skinStartIndex + this.maxSkinsPerPage;
        i++) {
      int variantIndex = i;
      if (variantIndex >= variantData.getSkinVariantTypes().length) {
        variantIndex = variantIndex % variantData.getSkinVariantTypes().length;
      }

      Enum<?> variant = variantData.getSkinVariantTypes()[variantIndex];
      int left =
          this.leftPos
              + (skinPosition > 4 ? -(SKIN_PREVIEW_WIDTH * 4) - 28 : 32)
              + (skinPosition * (SKIN_PREVIEW_WIDTH));
      int top = this.contentTopPos + 102 + (skinPosition > 4 ? 84 : 0);

      this.renderSkinEntity(guiGraphics, left, top, variant, null);

      PreviewNameLabel nameLabel = new PreviewNameLabel(this.font, left, top);
      String variantName = variant.name();
      if (this.getEasyNPCEntity() instanceof Villager
          && variantName.contains("_")
          && !variantName.equals("DEFAULT")) {
        String[] parts = variantName.split("_", 2);
        nameLabel.renderLine(
            guiGraphics, 0, parts[0], Constants.FONT_COLOR_DARK_GREEN, 14, mouseX, mouseY);
        nameLabel.renderLine(
            guiGraphics, 1, parts[1], Constants.FONT_COLOR_BLACK, 13, mouseX, mouseY);
      } else {
        nameLabel.renderLine(
            guiGraphics, 0, variantName, Constants.FONT_COLOR_DARK_GREEN, 14, mouseX, mouseY);
      }

      skinPosition++;
    }
  }

  private void renderSkinEntity(
      GuiGraphicsExtractor guiGraphics, int x, int y, Enum<?> variantType, Profession profession) {

    Button skinButton =
        new SkinSelectionButton(
            x - 24,
            y - 81,
            button -> {
              if (profession != null) {
                NetworkMessageHandlerManager.getServerHandler()
                    .changeProfession(this.getEasyNPCUUID(), profession);
              }
              NetworkMessageHandlerManager.getServerHandler()
                  .setSkin(
                      this.getEasyNPCUUID(), SkinDataEntry.createDefaultSkin(variantType.name()));
            });

    SkinDataCapable<?> skinData = this.getEasyNPC().getEasyNPCSkinData();
    VariantDataCapable<?> variantData = this.getEasyNPC().getEasyNPCVariantData();
    ProfessionDataCapable<?> professionData = this.getEasyNPC().getEasyNPCProfessionData();
    skinButton.active =
        !(skinData.getSkinType() == SkinType.DEFAULT
            && variantData.getSkinVariantType().equals(variantType)
            && (profession == null || professionData.getProfession().equals(profession)));

    EntityConfigScreenRenderer.renderEntity(
        guiGraphics,
        this.getEasyNPC(),
        EntityRenderConfig.withOverrides(
            x + 4, y - 30, 30, EntityRenderOverrides.withVariant(variantType, profession)),
        this.xMouse,
        this.yMouse);

    this.skinButtons.add(skinButton);
  }

  @Override
  public void init() {
    super.init();

    this.defaultSkinButton.active = false;

    this.setDescriptionText("default_skin.text");

    VariantDataCapable<?> variantData = this.getEasyNPC().getEasyNPCVariantData();
    this.numOfVariants = variantData.getSkinVariantTypes().length;
    this.numOfSkins = this.numOfVariants;

    log.debug("Found {} predefined variant combinations.", this.numOfSkins);

    this.addDisableSkinLayersCheckbox(this.contentTopPos + 192);

    this.defineSkinNavigationButtons();
  }

  @Override
  public void extractRenderState(GuiGraphicsExtractor guiGraphics) {
    int x = guiGraphics.mouseX();
    int y = guiGraphics.mouseY();
    super.extractRenderState(guiGraphics);

    this.renderDescriptionText(guiGraphics, this.contentLeftPos + 5, this.contentTopPos + 5);

    this.renderSkins(guiGraphics, x, y);
  }

  @Override
  protected void renderSkinSelectionBackground(GuiGraphicsExtractor guiGraphics) {
    this.renderPreviewBackground(guiGraphics, this.contentTopPos + 20);
  }
}
