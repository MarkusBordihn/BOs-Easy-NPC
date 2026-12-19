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

package de.markusbordihn.easynpc.configui.clienttest;

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.By;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;

class DefaultPoseClientTest extends ClientTestBase {

  private static final By RESET_BUTTON = configurationButton("pose.reset");
  private static final By SWIMMING_BUTTON = By.text("Swimming");

  @Test
  @DisplayName("Reset makes the previous vanilla pose selectable again")
  void resetMakesPreviousPoseSelectable() {
    openMainConfiguration(spawnTestNpc());
    openSubPage("pose", "default", "DefaultPoseConfigurationScreen");
    client.click(SWIMMING_BUTTON);
    assertFalse(isEnabledWidget(SWIMMING_BUTTON), "The selected pose can be selected again");

    client.click(RESET_BUTTON);

    assertTrue(isEnabledWidget(SWIMMING_BUTTON), "The previous pose is still grayed out");
    assertFalse(isEnabledWidget(RESET_BUTTON), "Reset is still available without a pose");
    client.saveScreenshot("reset");
  }
}
