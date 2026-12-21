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

package de.markusbordihn.easynpc.configui.client.screen.configuration.position;

import de.markusbordihn.easynpc.client.screen.components.Text;
import de.markusbordihn.easynpc.client.screen.components.TextButton;
import de.markusbordihn.easynpc.client.screen.components.TextField;
import de.markusbordihn.easynpc.configui.client.screen.components.Checkbox;
import de.markusbordihn.easynpc.configui.client.screen.configuration.main.MainConfigurationScreen;
import de.markusbordihn.easynpc.configui.menu.configuration.ConfigurationMenu;
import de.markusbordihn.easynpc.configui.network.NetworkMessageHandlerManager;
import de.markusbordihn.easynpc.data.attribute.EntityAttributes;
import de.markusbordihn.easynpc.data.attribute.EnvironmentalAttributeType;
import de.markusbordihn.easynpc.utils.ValueUtils;
import net.minecraft.client.gui.GuiGraphicsExtractor;
import net.minecraft.client.gui.components.Button;
import net.minecraft.client.gui.components.EditBox;
import net.minecraft.core.BlockPos;
import net.minecraft.network.chat.Component;
import net.minecraft.world.entity.player.Inventory;
import net.minecraft.world.phys.Vec3;

public class DefaultPositionConfigurationScreen<T extends ConfigurationMenu>
    extends PositionConfigurationScreen<T> {

  private static final float POSITION_STEPS = 0.5f;
  private static final int HOME_POSITION_BUTTON_WIDTH = 140;
  protected Checkbox positionFreefallCheckbox;
  protected Button setHomePositionButton;
  private PositionAxis positionX;
  private PositionAxis positionY;
  private PositionAxis positionZ;

  public DefaultPositionConfigurationScreen(T menu, Inventory inventory, Component component) {
    super(menu, inventory, component);
    this.showCloseButton = true;
    this.renderBackground = false;
  }

  @Override
  public void init() {
    super.init();

    this.defaultPositionButton.active = false;

    Vec3 entityPosition = this.getEasyNPCEntity().position();
    int positionTopPos = this.contentTopPos + 10;
    this.positionX =
        new PositionAxis(
            "Position X", this.contentLeftPos + 15, positionTopPos, entityPosition.x);
    this.positionY =
        new PositionAxis(
            "Position Y", this.contentLeftPos + 111, positionTopPos, entityPosition.y);
    this.positionZ =
        new PositionAxis(
            "Position Z", this.contentLeftPos + 207, positionTopPos, entityPosition.z);

    EntityAttributes attributeData =
        this.getEasyNPC().getEasyNPCAttributeData().getEntityAttributes();
    this.addRenderableWidget(
        new Checkbox(
            this.contentLeftPos + 15,
            positionTopPos + 20,
            "no_gravity",
            attributeData.getEnvironmentalAttributes().noGravity(),
            checkbox -> {
              NetworkMessageHandlerManager.getServerHandler()
                  .environmentalAttributeChange(
                      this.getEasyNPCUUID(),
                      EnvironmentalAttributeType.NO_GRAVITY,
                      checkbox.selected());

              if (checkbox.selected() && this.positionFreefallCheckbox.selected()) {
                this.positionFreefallCheckbox.setSelected(false);
                NetworkMessageHandlerManager.getServerHandler()
                    .environmentalAttributeChange(
                        this.getEasyNPCUUID(), EnvironmentalAttributeType.FREEFALL, false);
              }

              this.positionFreefallCheckbox.active = !checkbox.selected();
            }));

    this.positionFreefallCheckbox =
        this.addRenderableWidget(
            new Checkbox(
                this.contentLeftPos + 200,
                positionTopPos + 20,
                "free_fall",
                attributeData.getEnvironmentalAttributes().freefall(),
                checkbox ->
                    NetworkMessageHandlerManager.getServerHandler()
                        .environmentalAttributeChange(
                            this.getEasyNPCUUID(),
                            EnvironmentalAttributeType.FREEFALL,
                            checkbox.selected())));

    this.positionFreefallCheckbox.active = !attributeData.getEnvironmentalAttributes().noGravity();

    this.setHomePositionButton =
        this.addRenderableWidget(
            new TextButton(
                this.contentLeftPos,
                positionTopPos + 55,
                HOME_POSITION_BUTTON_WIDTH,
                "set_home_position",
                button ->
                    NetworkMessageHandlerManager.getServerHandler()
                        .homePositionChange(
                            this.getEasyNPCUUID(), this.getEasyNPCEntity().blockPosition())));
    this.addRenderableWidget(
        new TextButton(
            this.setHomePositionButton.getX() + HOME_POSITION_BUTTON_WIDTH + 3,
            positionTopPos + 55,
            HOME_POSITION_BUTTON_WIDTH,
            "reset_home_position",
            button ->
                NetworkMessageHandlerManager.getServerHandler()
                    .homePositionChange(this.getEasyNPCUUID(), BlockPos.ZERO)));
  }

  private String getHomePositionLabel() {
    return MainConfigurationScreen.getHomePositionLabel(
        this.getEasyNPC().getEasyNPCNavigationData());
  }

  @Override
  public void extractRenderState(
      GuiGraphicsExtractor guiGraphics, int x, int y, float partialTicks) {
    super.extractRenderState(guiGraphics, x, y, partialTicks);

    this.positionX.renderLabel(guiGraphics);
    this.positionY.renderLabel(guiGraphics);
    this.positionZ.renderLabel(guiGraphics);

    Text.drawString(
        guiGraphics,
        this.font,
        this.getHomePositionLabel(),
        this.setHomePositionButton.getX(),
        this.setHomePositionButton.getY() - 12);
  }

  private class PositionAxis {

    private final String label;
    private final EditBox valueBox;
    private double value;

    private PositionAxis(String label, int left, int top, double value) {
      DefaultPositionConfigurationScreen<T> screen = DefaultPositionConfigurationScreen.this;
      this.label = label;
      this.value = value;
      this.valueBox = screen.addRenderableWidget(new TextField(screen.font, left, top, 60));
      this.valueBox.setMaxLength(8);
      this.valueBox.setValue(String.valueOf(value));
      this.valueBox.setResponder(this::onValueChanged);
      screen.addRenderableWidget(
          new TextButton(left - 15, top, 15, "-", button -> this.move(-POSITION_STEPS)));
      screen.addRenderableWidget(
          new TextButton(
              left + this.valueBox.getWidth() + 1,
              top,
              15,
              "+",
              button -> this.move(POSITION_STEPS)));
    }

    private void move(float offset) {
      this.valueBox.setValue(String.valueOf(this.value + offset));
    }

    private void onValueChanged(String text) {
      DefaultPositionConfigurationScreen<T> screen = DefaultPositionConfigurationScreen.this;
      this.value = ValueUtils.getDoubleValue(text);
      NetworkMessageHandlerManager.getServerHandler()
          .positionChange(
              screen.getEasyNPCUUID(),
              new Vec3(screen.positionX.value, screen.positionY.value, screen.positionZ.value));
    }

    private void renderLabel(GuiGraphicsExtractor guiGraphics) {
      Text.drawString(
          guiGraphics,
          DefaultPositionConfigurationScreen.this.font,
          this.label,
          this.valueBox.getX() + 5,
          this.valueBox.getY() - 10);
    }
  }
}
