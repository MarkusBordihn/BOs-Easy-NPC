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

package de.markusbordihn.easynpc.configui.client.screen.configuration;

import com.mojang.blaze3d.platform.InputConstants;
import de.markusbordihn.easynpc.client.screen.Screen;
import de.markusbordihn.easynpc.client.screen.components.Text;
import de.markusbordihn.easynpc.client.screen.components.TextButton;
import de.markusbordihn.easynpc.configui.client.screen.ScreenInterface;
import de.markusbordihn.easynpc.configui.data.screen.AdditionalScreenData;
import de.markusbordihn.easynpc.configui.menu.ConfigUIMenu;
import de.markusbordihn.easynpc.data.configuration.ConfigurationType;
import de.markusbordihn.easynpc.data.render.RenderType;
import de.markusbordihn.easynpc.entity.easynpc.EasyNPC;
import de.markusbordihn.easynpc.entity.easynpc.data.ConfigurationDataCapable;
import de.markusbordihn.easynpc.entity.easynpc.data.OwnerDataCapable;
import de.markusbordihn.easynpc.entity.easynpc.data.RenderDataCapable;
import de.markusbordihn.easynpc.network.components.TextComponent;
import java.util.Collections;
import java.util.List;
import java.util.UUID;
import net.minecraft.client.gui.GuiGraphicsExtractor;
import net.minecraft.client.gui.components.Button;
import net.minecraft.client.gui.components.Tooltip;
import net.minecraft.client.input.KeyEvent;
import net.minecraft.client.multiplayer.ClientPacketListener;
import net.minecraft.client.multiplayer.PlayerInfo;
import net.minecraft.nbt.CompoundTag;
import net.minecraft.network.chat.Component;
import net.minecraft.util.FormattedCharSequence;
import net.minecraft.world.entity.player.Inventory;

public class ConfigurationScreen<T extends ConfigUIMenu> extends Screen<T, AdditionalScreenData>
    implements ScreenInterface {

  protected Button homeButton = null;
  protected int buttonLeftPos;
  protected int buttonTopPos;
  protected int contentLeftPos;
  protected int contentTopPos;
  protected int numberOfDescriptionTextLines = 1;
  protected List<FormattedCharSequence> descriptionTextComponents = Collections.emptyList();
  private int nextTabButtonLeft;

  public ConfigurationScreen(T menu, Inventory inventory, Component component) {
    super(menu, inventory, component, 328, 243);
  }

  protected void renderDescriptionText(
      GuiGraphicsExtractor guiGraphics, int descriptionLeft, int descriptionTop) {
    if (!this.descriptionTextComponents.isEmpty() && this.numberOfDescriptionTextLines > 0) {
      for (int line = 0; line < this.numberOfDescriptionTextLines; ++line) {
        FormattedCharSequence formattedCharSequence = this.descriptionTextComponents.get(line);
        Text.drawString(
            guiGraphics,
            this.font,
            formattedCharSequence,
            descriptionLeft,
            descriptionTop + (line * (this.font.lineHeight + 2)));
      }
    }
  }

  protected void setDescriptionText(String textId) {
    this.setDescriptionText(TextComponent.getTranslatedConfigText(textId));
  }

  protected void setDescriptionText(Component component) {
    this.descriptionTextComponents = this.font.split(component, this.imageWidth - 20);
    this.numberOfDescriptionTextLines = this.descriptionTextComponents.size();
  }

  @Override
  public void init() {
    super.init();

    this.buttonLeftPos = this.leftPos + 13;
    this.buttonTopPos = this.topPos + 3;
    this.contentLeftPos = this.leftPos + 7;
    this.contentTopPos = this.topPos + 23;

    this.homeButton =
        this.addRenderableWidget(
            new TextButton(
                this.leftPos + 3,
                this.buttonTopPos,
                10,
                "<",
                onPress -> this.openConfiguration(ConfigurationType.MAIN)));
    this.nextTabButtonLeft = this.buttonLeftPos;
  }

  protected Button addTabButton(int width, String label, ConfigurationType configurationType) {
    Button tabButton =
        this.addRenderableWidget(
            new TextButton(
                this.nextTabButtonLeft,
                this.buttonTopPos,
                width,
                label,
                onPress -> this.openConfiguration(configurationType)));
    this.nextTabButtonLeft += width;
    return tabButton;
  }

  protected void renderPreviewBackground(GuiGraphicsExtractor guiGraphics, int top) {
    int bottom = this.contentTopPos + 190;
    guiGraphics.fill(this.contentLeftPos, top, this.contentLeftPos + 302, bottom, 0xff000000);
    guiGraphics.fill(
        this.contentLeftPos + 1, top + 1, this.contentLeftPos + 301, bottom - 1, 0xffaaaaaa);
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

  public void showMainScreen() {
    this.openConfiguration(ConfigurationType.MAIN);
  }

  protected String getOwnerName() {
    OwnerDataCapable<?> ownerData = this.getOwnerData();
    if (ownerData == null || !ownerData.hasNPCOwner()) {
      return "";
    }

    String ownerName = ownerData.getNPCOwnerName();
    if (!ownerName.isEmpty()) {
      return ownerName;
    }

    UUID ownerUUID = ownerData.getOwnerUUID();
    ClientPacketListener connection = this.minecraft.getConnection();
    PlayerInfo playerInfo = connection != null ? connection.getPlayerInfo(ownerUUID) : null;
    if (playerInfo == null) {
      return ownerUUID.toString();
    }

    return playerInfo.getProfile().name();
  }

  @Override
  public boolean keyPressed(KeyEvent keyEvent) {
    if (keyEvent.key() == InputConstants.KEY_LEFT && keyEvent.hasAltDown()) {
      this.showMainScreen();
      return true;
    }

    return super.keyPressed(keyEvent);
  }

  protected boolean isConfigurationBlockedByPermission(ConfigurationType configurationType) {
    AdditionalScreenData additionalScreenData = this.getAdditionalScreenData();
    if (additionalScreenData == null) {
      return false;
    }

    CompoundTag data = additionalScreenData.getData();
    if (data == null || !data.contains("BlockedConfigurations")) {
      return false;
    }

    for (String entry : data.getString("BlockedConfigurations").orElse("").split(",")) {
      if (entry.equals(configurationType.name())) {
        return true;
      }
    }

    return false;
  }

  protected void blockButtonWithoutPermission(Button button, ConfigurationType configurationType) {
    if (button == null || !this.isConfigurationBlockedByPermission(configurationType)) {
      return;
    }

    this.blockButtonWithReason(button, "menu.tooltip.no_permission");
  }

  protected void blockButtonWithReason(Button button, String reasonTranslationKey) {
    if (button == null) {
      return;
    }

    button.active = false;
    button.setTooltip(Tooltip.create(TextComponent.getTranslatedConfigText(reasonTranslationKey)));
  }

  protected boolean supportsConfigurationType(ConfigurationType configurationType) {
    EasyNPC<?> easyNPC = this.getEasyNPC();
    if (easyNPC == null) {
      return false;
    }

    ConfigurationDataCapable<?> configurationData = easyNPC.getEasyNPCConfigurationData();
    if (configurationData == null) {
      return true;
    }

    if (!configurationData.supportsConfigurationType(configurationType)) {
      return false;
    }

    RenderDataCapable<?> renderData = easyNPC.getEasyNPCRenderData();
    RenderType renderType =
        renderData != null && renderData.getRenderDataEntry() != null
            ? renderData.getRenderDataEntry().getRenderType()
            : RenderType.DEFAULT;
    if (renderType == RenderType.DEFAULT) {
      return true;
    }

    // Easy Model Entities NPCs support pose editing and scaling; the renderer applies the pose
    // (rotation and position) and the root scale to the model.
    if (renderType == RenderType.EASY_MODEL_ENTITY
        && (configurationType == ConfigurationType.POSE
            || configurationType == ConfigurationType.SCALING)) {
      return true;
    }

    return configurationType != ConfigurationType.POSE
        && configurationType != ConfigurationType.SCALING
        && configurationType != ConfigurationType.SKIN;
  }

  protected boolean isExperimentalConfigurationType(ConfigurationType configurationType) {
    EasyNPC<?> easyNPC = this.getEasyNPC();
    if (easyNPC == null) {
      return false;
    }

    ConfigurationDataCapable<?> configurationData = easyNPC.getEasyNPCConfigurationData();
    if (configurationData == null) {
      return false;
    }

    return configurationData.isExperimentalConfigurationType(configurationType);
  }

  protected boolean hasExperimentalConfigurationTypes() {
    EasyNPC<?> easyNPC = this.getEasyNPC();
    if (easyNPC == null) {
      return false;
    }

    ConfigurationDataCapable<?> configurationData = easyNPC.getEasyNPCConfigurationData();
    if (configurationData == null) {
      return false;
    }

    return configurationData.hasExperimentalConfigurationTypes();
  }
}
