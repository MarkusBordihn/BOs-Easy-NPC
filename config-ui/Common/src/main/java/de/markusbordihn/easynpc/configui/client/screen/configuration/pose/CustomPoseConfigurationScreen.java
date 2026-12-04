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
 * DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM, OUT
 * OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.
 */

package de.markusbordihn.easynpc.configui.client.screen.configuration.pose;

import de.markusbordihn.easynpc.client.screen.components.RangeSliderButton;
import de.markusbordihn.easynpc.configui.menu.configuration.ConfigurationMenu;
import de.markusbordihn.easynpc.data.model.ModelPartType;
import net.minecraft.network.chat.Component;
import net.minecraft.world.entity.player.Inventory;

public class CustomPoseConfigurationScreen<T extends ConfigurationMenu>
    extends ModelPartPoseConfigurationScreen<T> {

  public CustomPoseConfigurationScreen(T menu, Inventory inventory, Component component) {
    super(menu, inventory, component, 16, 73, 45, 100);
  }

  @Override
  protected RangeSliderButton createModelPartSliders(
      int left, int top, ModelPartType modelPartType) {
    RangeSliderButton rotationSlider = this.createRotationSlider(left, top, modelPartType);
    RangeSliderButton scaleSlider =
        this.createScaleSlider(left, top + rotationSlider.getHeight(), modelPartType);
    RangeSliderButton positionSlider =
        this.createPositionSlider(
            left, top + rotationSlider.getHeight() + scaleSlider.getHeight(), modelPartType);
    this.addVisibilityCheckbox(
        rotationSlider.getX(), top - positionSlider.getHeight(), modelPartType);
    return rotationSlider;
  }

  @Override
  public void init() {
    super.init();

    this.customPoseButton.active = false;
  }
}
