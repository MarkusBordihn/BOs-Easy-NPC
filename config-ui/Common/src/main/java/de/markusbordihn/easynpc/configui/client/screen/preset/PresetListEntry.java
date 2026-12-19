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

package de.markusbordihn.easynpc.configui.client.screen.preset;

import de.markusbordihn.easynpc.client.renderer.screen.EntityScreenRenderer;
import de.markusbordihn.easynpc.client.screen.components.DrawBorder;
import de.markusbordihn.easynpc.client.screen.components.DrawBox;
import de.markusbordihn.easynpc.client.screen.components.Text;
import de.markusbordihn.easynpc.configui.Constants;
import de.markusbordihn.easynpc.data.preset.PresetData;
import de.markusbordihn.easynpc.data.preset.PresetMetadata;
import de.markusbordihn.easynpc.data.preset.PresetType;
import de.markusbordihn.easynpc.data.render.EntityRenderConfig;
import de.markusbordihn.easynpc.entity.easynpc.EasyNPC;
import de.markusbordihn.easynpc.handler.PresetHandler;
import de.markusbordihn.easynpc.io.ClientDefaultPresetDataFiles;
import de.markusbordihn.easynpc.io.LocalPresetDataFiles;
import de.markusbordihn.easynpc.security.PresetFeaturePreview;
import de.markusbordihn.easynpc.utils.UUIDUtils;
import java.util.UUID;
import net.minecraft.client.Minecraft;
import net.minecraft.client.gui.GuiGraphicsExtractor;
import net.minecraft.client.gui.components.ObjectSelectionList;
import net.minecraft.client.input.MouseButtonEvent;
import net.minecraft.nbt.CompoundTag;
import net.minecraft.network.chat.Component;
import net.minecraft.resources.Identifier;
import net.minecraft.server.MinecraftServer;
import net.minecraft.world.entity.Entity;
import net.minecraft.world.phys.Vec3;
import org.apache.logging.log4j.LogManager;
import org.apache.logging.log4j.Logger;

public class PresetListEntry extends ObjectSelectionList.Entry<PresetListEntry> {

  protected static final Logger log = LogManager.getLogger(Constants.LOG_NAME);
  private static final int PREVIEW_BOX_SIZE = 24;
  private static final String OWN_NAMESPACE = de.markusbordihn.easynpc.Constants.MOD_ID;

  private final Identifier preset;
  private final PresetMetadata metadata;
  private final PresetType presetType;
  private final PresetBrowserScreen screen;
  private final String displayName;
  private final String typeAndCategoryLine;
  private final String versionLine;
  private PresetData presetData;
  private PresetFeaturePreview securityPreview;
  private EasyNPC<?> previewNPC;
  private UUID storedEntityUUID;
  private UUID storedPresetUUID;
  private Vec3 storedPosition;

  public PresetListEntry(
      Identifier preset,
      PresetMetadata metadata,
      PresetType presetType,
      PresetBrowserScreen screen) {
    this.preset = preset;
    this.metadata = metadata;
    this.presetType = presetType;
    this.screen = screen;
    this.loadPresetData();
    this.loadStoredIdentity();
    this.displayName = LocalPresetDataFiles.getPresetDisplayName(preset, metadata);
    this.typeAndCategoryLine = presetType.name() + " - " + metadata.category();
    this.versionLine = this.createVersionLine();
  }

  private String createVersionLine() {
    String versionLine = this.metadata.version();
    if (!OWN_NAMESPACE.equals(this.preset.getNamespace())) {
      versionLine = versionLine + "  @" + this.preset.getNamespace();
    }
    if (this.storedEntityUUID != null) {
      versionLine = versionLine + "  #" + UUIDUtils.shortId(this.storedEntityUUID);
    }
    return versionLine;
  }

  private void loadStoredIdentity() {
    PresetData identitySource = this.presetData;
    if (identitySource == null || !identitySource.hasData()) {
      CompoundTag identityTag = this.screen.getPresetIdentityFromSync(this.preset);
      if (identityTag == null) {
        return;
      }

      identitySource =
          new PresetData(
              this.preset.getPath(),
              null,
              identityTag,
              this.preset,
              this.presetType,
              this.metadata);
    }

    this.storedEntityUUID = identitySource.getEntityUUID();
    this.storedPresetUUID = identitySource.getPresetUUID();
    this.storedPosition = identitySource.getPosition();
  }

  private void loadPresetData() {
    try {
      if (this.presetType == PresetType.LOCAL) {
        this.presetData = LocalPresetDataFiles.loadPresetData(this.preset);

        if (this.presetData != null && this.presetData.hasValidData()) {
          this.securityPreview = this.screen.createSecurityPreview(this.presetData);
          this.loadPreviewNPC();
        } else {
          log.warn("Invalid PresetData for LOCAL preset: {}", this.preset);
        }
        return;
      }

      if (this.presetType == PresetType.DEFAULT) {
        this.presetData = ClientDefaultPresetDataFiles.loadDefaultPresetData(this.preset);

        if (this.presetData != null && this.presetData.hasValidData()) {
          this.securityPreview = this.screen.createSecurityPreview(this.presetData);
          this.loadPreviewNPC();
        } else {
          log.warn("Invalid PresetData for DEFAULT preset: {}", this.preset);
        }
        return;
      }

      MinecraftServer server = Minecraft.getInstance().getSingleplayerServer();

      if (server != null) {
        this.presetData = PresetHandler.loadPreset(this.preset, this.presetType, server);
        if (this.presetData != null && this.presetData.hasValidData()) {
          this.securityPreview = this.screen.createSecurityPreview(this.presetData);
          this.loadPreviewNPC();
        } else {
          log.warn("Invalid PresetData for: {}", this.preset);
        }
      } else {
        CompoundTag syncedTag = this.screen.getPresetDataFromSync(this.preset, this.presetType);
        if (syncedTag != null) {
          this.presetData = PresetData.fromCompoundTag(this.preset, this.presetType, syncedTag);
          if (this.presetData != null && this.presetData.hasValidData()) {
            this.securityPreview = this.screen.createSecurityPreview(this.presetData);
            this.loadPreviewNPC();
          } else {
            log.warn("Invalid synced PresetData for: {}", this.preset);
          }
        } else {
          log.debug(
              "Preset preview not available on dedicated server for: {} (spawning will still work)",
              this.preset);
        }
      }
    } catch (Exception e) {
      log.error("Failed to load preset data for {}: {}", this.preset, e.getMessage());
    }
  }

  private void loadPreviewNPC() {
    try {
      Minecraft minecraft = Minecraft.getInstance();
      if (minecraft.level == null || this.presetData == null) {
        return;
      }

      Entity entity =
          this.presetData
              .entityType()
              .create(minecraft.level, net.minecraft.world.entity.EntitySpawnReason.LOAD);
      if (entity instanceof EasyNPC<?> easyNPC) {
        // Use PresetDataCapable to import preset data instead of entity.load()
        if (easyNPC.getEasyNPCPresetData() != null) {
          easyNPC.getEasyNPCPresetData().importPresetData(this.presetData.data());
        }
        this.previewNPC = easyNPC;
      } else if (entity != null) {
        log.warn("Preset {} is not an EasyNPC entity", this.preset);
      }
    } catch (Exception e) {
      log.error("Failed to create preview NPC for {}: {}", this.preset, e.getMessage());
    }
  }

  public void cleanup() {
    if (this.previewNPC != null && this.previewNPC.getEntity() != null) {
      this.previewNPC.getEntity().discard();
      this.previewNPC = null;
    }
  }

  public Identifier getPreset() {
    return this.preset;
  }

  public PresetMetadata getMetadata() {
    return this.metadata;
  }

  public PresetType getPresetType() {
    return this.presetType;
  }

  public PresetData getPresetData() {
    return this.presetData;
  }

  public PresetFeaturePreview getSecurityPreview() {
    return this.securityPreview;
  }

  public EasyNPC<?> getPreviewNPC() {
    return this.previewNPC;
  }

  public UUID getStoredEntityUUID() {
    return this.storedEntityUUID;
  }

  public UUID getStoredPresetUUID() {
    return this.storedPresetUUID;
  }

  public Vec3 getStoredPosition() {
    return this.storedPosition;
  }

  public boolean hasStoredIdentity() {
    return this.storedEntityUUID != null;
  }

  @Override
  public void extractContent(GuiGraphicsExtractor guiGraphics, boolean isMouseOver) {
    int mouseX = guiGraphics.mouseX();
    int mouseY = guiGraphics.mouseY();

    int top = this.getY();
    int left = screen.getPresetListWidget().getX() + 5;
    int width = screen.getPresetListWidget().getRowWidth();
    int height = this.getHeight();

    guiGraphics.fill(
        left - 1,
        top,
        left + width,
        top + height,
        this.screen.isSelected(this.preset) ? 0x80FFFFFF : isMouseOver ? 0x40FFFFFF : 0);

    int previewBoxX = left + 1;
    int previewBoxY = top + 3;

    this.renderPreviewBox(guiGraphics, previewBoxX, previewBoxY, mouseX, mouseY);
    this.renderPresetInfo(guiGraphics, left, top);
  }

  private void renderPreviewBox(
      GuiGraphicsExtractor guiGraphics, int x, int y, int mouseX, int mouseY) {
    DrawBox.draw(guiGraphics, x, y, PREVIEW_BOX_SIZE, PREVIEW_BOX_SIZE);
    DrawBorder.draw(guiGraphics, x, y, PREVIEW_BOX_SIZE, PREVIEW_BOX_SIZE);

    if (this.previewNPC != null) {
      EntityScreenRenderer.renderEntityRaw(
          guiGraphics,
          this.previewNPC,
          EntityRenderConfig.guiScaled(x + 12, y + PREVIEW_BOX_SIZE - 12, 10, 0.0f, 0.0f),
          mouseX,
          mouseY);
    }
  }

  private void renderPresetInfo(GuiGraphicsExtractor guiGraphics, int left, int top) {
    int scaledX = left + 28;
    int scaledY = top + 2;
    int lineHeight = 10;

    Text.drawString(
        guiGraphics, this.screen.getFont(), this.displayName, scaledX, scaledY, 0x000000);

    Text.drawString(
        guiGraphics,
        this.screen.getFont(),
        this.typeAndCategoryLine,
        scaledX,
        scaledY + lineHeight,
        0x3F3F3F);

    Text.drawString(
        guiGraphics,
        this.screen.getFont(),
        this.versionLine,
        scaledX,
        scaledY + lineHeight * 2,
        0x3F3F3F);
  }

  @Override
  public Component getNarration() {
    return Component.literal(this.displayName);
  }

  @Override
  public boolean mouseClicked(MouseButtonEvent mouseButtonEvent, boolean doubleClick) {
    this.screen.selectEntry(this);
    return true;
  }
}
