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

package de.markusbordihn.easynpc.clienttest;

import static org.junit.jupiter.api.Assertions.assertTrue;

import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.Until;
import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.data.CompareOptions;
import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.data.Parameters;
import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.data.api.CaptureCrop;
import java.time.Duration;
import org.junit.jupiter.api.AfterAll;
import org.junit.jupiter.api.BeforeAll;

abstract class ViewingPlatformTestBase extends ClientTestBase {

  static final int VIEW_Y = 101;
  static final long SETTLED_TICKS = 5;
  private static final int PLATFORM_Y = VIEW_Y - 1;
  private static final Parameters PLATFORM_FROM = blockPosition(-3, PLATFORM_Y, -1);
  private static final Parameters PLATFORM_TO = blockPosition(3, PLATFORM_Y, 6);
  private static final long PLATFORM_LIGHTING_TICKS = 40;
  private static final double VISIBLE_CHANGE_RATIO = 0.0005;
  private static final Duration RENDER_TIMEOUT = Duration.ofSeconds(10);

  private static Parameters blockPosition(int x, int y, int z) {
    return Parameters.of().with("x", x).with("y", y).with("z", z);
  }

  // GameClient.fill and GameClient.placeStructure clear their blocks again after every test.
  private static void fillPlatform(String block) {
    Parameters platform =
        Parameters.of().with("from", PLATFORM_FROM).with("to", PLATFORM_TO).with("block", block);
    assertTrue(
        client.control().worldFill(platform).applied(),
        "Unable to fill the viewing platform with " + block);
  }

  private static void standOnPlatform() {
    client.teleport(0.5, VIEW_Y, 0.5, 0, 0);
  }

  @BeforeAll
  static void buildPlatform() {
    awaitWorldSetupCapability();
    fillPlatform("minecraft:smooth_stone");
    standOnPlatform();
    client.await(Until.ticksElapsed(PLATFORM_LIGHTING_TICKS));
  }

  @AfterAll
  static void removePlatform() {
    if (client.isOpen()) {
      fillPlatform("minecraft:air");
    }
  }

  static String retainEmptyPlatformFrame() {
    standOnPlatform();
    return retainSceneFrame(PLATFORM_Y);
  }

  static CaptureCrop awaitRenderedBounds(String emptyPlatformFrame, CompareOptions options) {
    client.await(Until.ticksElapsed(SETTLED_TICKS));
    return client
        .compare(
            emptyPlatformFrame,
            options.withAwaitChangedRatioAbove(VISIBLE_CHANGE_RATIO, RENDER_TIMEOUT))
        .comparison()
        .changedBounds()
        .orElseThrow();
  }
}
