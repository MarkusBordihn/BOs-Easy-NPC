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
 * DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT
 * OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.
 */

package de.markusbordihn.easynpc.configui.client.screen.configuration.pose;

import de.markusbordihn.easynpc.client.screen.components.RangeSliderButton;
import de.markusbordihn.easynpc.client.screen.components.Text;
import de.markusbordihn.easynpc.configui.client.renderer.screen.EntityConfigScreenRenderer;
import de.markusbordihn.easynpc.configui.client.screen.components.Checkbox;
import de.markusbordihn.easynpc.configui.menu.configuration.ConfigurationMenu;
import de.markusbordihn.easynpc.configui.network.NetworkMessageHandlerManager;
import de.markusbordihn.easynpc.data.model.ModelPartType;
import de.markusbordihn.easynpc.data.model.ModelPose;
import de.markusbordihn.easynpc.data.render.EntityRenderConfig;
import java.util.EnumMap;
import java.util.Map;
import net.minecraft.client.gui.GuiGraphics;
import net.minecraft.network.chat.Component;
import net.minecraft.world.entity.player.Inventory;

public abstract class ModelPartPoseConfigurationScreen<T extends ConfigurationMenu>
    extends PoseConfigurationScreen<T> {

  private static final int SLIDER_COLUMN_SPACING = 200;
  private static final int SLIDERS_PER_ROW = 2;

  private final EnumMap<ModelPartType, RangeSliderButton> sliders =
      new EnumMap<>(ModelPartType.class);
  private final int sliderTopOffset;
  private final int sliderRowSpacing;
  private final int previewScale;
  private final int previewPitchTopOffset;

  protected ModelPartPoseConfigurationScreen(
      T menu,
      Inventory inventory,
      Component component,
      int sliderTopOffset,
      int sliderRowSpacing,
      int previewScale,
      int previewPitchTopOffset) {
    super(menu, inventory, component);
    this.sliderTopOffset = sliderTopOffset;
    this.sliderRowSpacing = sliderRowSpacing;
    this.previewScale = previewScale;
    this.previewPitchTopOffset = previewPitchTopOffset;
  }

  protected abstract RangeSliderButton createModelPartSliders(
      int left, int top, ModelPartType modelPartType);

  protected void addVisibilityCheckbox(int left, int top, ModelPartType modelPartType) {
    this.addRenderableWidget(
        new Checkbox(
            left + 3,
            top,
            "",
            this.modelData.getModelPartVisibility(modelPartType),
            checkbox ->
                NetworkMessageHandlerManager.getServerHandler()
                    .modelVisibilityChange(
                        this.getEasyNPCUUID(), modelPartType, checkbox.selected())));
  }

  @Override
  public void init() {
    super.init();

    int sliderLeftPos = this.contentLeftPos - 3;
    int sliderTopPos = this.contentTopPos + this.sliderTopOffset;
    int partsOnRow = 0;
    for (ModelPartType modelPartType : this.modelData.getModelType().getPrimaryModelParts()) {
      this.sliders.put(
          modelPartType, this.createModelPartSliders(sliderLeftPos, sliderTopPos, modelPartType));

      sliderLeftPos += SLIDER_COLUMN_SPACING;
      partsOnRow++;
      if (partsOnRow >= SLIDERS_PER_ROW) {
        partsOnRow = 0;
        sliderLeftPos = this.contentLeftPos - 3;
        sliderTopPos += this.sliderRowSpacing;
      }
    }

    this.createAnimationBehaviorButton(this.contentLeftPos + 119, this.bottomPos - 26);

    this.createFollowCursorToggleButton(this.contentLeftPos + 149, this.topPos + 45);

    this.createLockRotationCheckbox(this.contentLeftPos + 125, this.topPos + 28);

    this.unlockRotationWhenLeavingNamedPose();
  }

  private void unlockRotationWhenLeavingNamedPose() {
    if (this.lockRotationCheckbox == null
        || !this.lockRotationCheckbox.selected()
        || this.modelData.getModelPose() != ModelPose.DEFAULT) {
      return;
    }

    this.lockRotationCheckbox.setSelected(false);
    NetworkMessageHandlerManager.getServerHandler()
        .modelRotationChange(
            this.getEasyNPCUUID(),
            ModelPartType.ROOT,
            this.modelData.getModelRootData().rotation().withLocked(false));
  }

  @Override
  public void render(GuiGraphics guiGraphics, int x, int y, float partialTicks) {
    super.render(guiGraphics, x, y, partialTicks);

    EntityConfigScreenRenderer.renderEntity(
        guiGraphics,
        this.getEasyNPC(),
        EntityRenderConfig.customPose(
            this.contentLeftPos + 157,
            this.contentTopPos + 165,
            this.previewScale,
            this.getPreviewRotationYaw(this.contentLeftPos + 150 - this.xMouse),
            this.getPreviewRotationPitch(
                this.contentTopPos + this.previewPitchTopOffset - this.yMouse)));

    for (Map.Entry<ModelPartType, RangeSliderButton> slider : this.sliders.entrySet()) {
      if (slider.getValue() != null) {
        Text.drawConfigString(
            guiGraphics,
            this.font,
            "pose." + slider.getKey().name().toLowerCase(),
            slider.getValue().getX() + 20,
            slider.getValue().getY() - 12);
      }
    }
  }

  @Override
  protected void renderBg(GuiGraphics guiGraphics, float partialTicks, int mouseX, int mouseY) {
    super.renderBg(guiGraphics, partialTicks, mouseX, mouseY);

    int backgroundTopPos = this.contentTopPos + 30;
    guiGraphics.fill(
        this.contentLeftPos + 109,
        backgroundTopPos,
        this.contentLeftPos + 206,
        this.contentTopPos + 178,
        0xff000000);
    guiGraphics.fill(
        this.contentLeftPos + 110,
        backgroundTopPos + 1,
        this.contentLeftPos + 205,
        this.contentTopPos + 177,
        0xffaaaaaa);

    Text.drawConfigString(
        guiGraphics, this.font, "animation", this.contentLeftPos + 134, this.bottomPos - 37);
  }
}
