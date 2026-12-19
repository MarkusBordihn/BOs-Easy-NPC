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

package de.markusbordihn.easynpc.configui.clienttest;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.By;
import org.junit.jupiter.api.Assumptions;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

class ConfigurationNavigationClientTest extends ClientTestBase {

  private static final String CLOSE_BUTTON_CLASS =
      "de.markusbordihn.easynpc.client.screen.components.CloseButton";
  private static final String SLOT_WIDGET_CLASS =
      "net.minecraft.client.gui.components.inventory.SlotWidget";
  private static final double CLOSE_BUTTON_TO_HELMET_SLOT_WIDGET_Y = 39;

  @Test
  @DisplayName("Main configuration screen renders")
  void mainConfigurationScreenRenders() {
    openMainConfiguration(spawnTestNpc());

    client.saveScreenshot("main");
  }

  @ParameterizedTest(name = "{0}")
  @ValueSource(strings = {"equipment", "inventory", "position", "rotation", "scaling"})
  @DisplayName("Main configuration button without sub pages opens and renders its screen")
  void buttonOpensConfigurationScreen(String buttonLabel) {
    openMainConfiguration(spawnTestNpc());

    By button = configurationButton(buttonLabel);
    Assumptions.assumeTrue(isEnabledWidget(button), buttonLabel + " is not available for this NPC");

    String openedScreenId = clickAndAwaitScreenChange(button);
    assertTrue(
        openedScreenId.startsWith("de.markusbordihn.easynpc."),
        buttonLabel + " opened " + openedScreenId);
    client.saveScreenshot(buttonLabel);
  }

  @Test
  @DisplayName("Equipment slots line up with the screen background")
  void equipmentSlotsLineUpWithScreenBackground() {
    openMainConfiguration(spawnTestNpc());
    clickAndAwaitScreenChange(configurationButton("equipment"));

    double closeButtonY =
        client.findWidget(By.className(CLOSE_BUTTON_CLASS)).orElseThrow().get("bounds").number("y");
    double topSlotY =
        client.findWidgets(By.className(SLOT_WIDGET_CLASS)).stream()
            .mapToDouble(widget -> widget.get("bounds").number("y"))
            .min()
            .orElseThrow();
    assertEquals(closeButtonY + CLOSE_BUTTON_TO_HELMET_SLOT_WIDGET_Y, topSlotY);
  }
}
