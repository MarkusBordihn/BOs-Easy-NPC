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

package de.markusbordihn.easynpc.clienttest;

import static org.junit.jupiter.api.Assertions.assertEquals;

import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.Until;
import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.data.CompareOptions;
import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.data.EntitySpawn;
import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.data.Parameters;
import java.util.Locale;
import java.util.UUID;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;

class LookAtNameTagClientTest extends ViewingPlatformTestBase {

  private static final String NPC_TYPE = "easy_npc:humanoid";
  private static final long NAME_TAG_RENDER_TICKS = 20;
  private static final long MINIMUM_NAME_TAG_HEIGHT_PIXELS = 5;
  private static final CompareOptions MODEL_COMPARE = CompareOptions.DEFAULT.withTolerance(32);

  private static long changedAreaTop(double x, double z, String nameVisibility, String label) {
    String emptyPlatformFrame = retainEmptyPlatformFrame();
    UUID npcUUID =
        client.spawnEntity(
            EntitySpawn.of(NPC_TYPE, x, VIEW_Y, z)
                .withRotation(180, 0)
                .withNoAi(true)
                .withNbt(
                    "{CustomName:'{\"text\":\"Resident\"}',"
                        + "DisplayAttribute:[{Type:\"NAME_VISIBILITY\",Text:\""
                        + nameVisibility
                        + "\"}]}"));
    Parameters npcParameters = Parameters.of("uuid", npcUUID.toString());
    client.await(Until.entityPresent(npcParameters.with("type", NPC_TYPE)));
    client.await(Until.ticksElapsed(NAME_TAG_RENDER_TICKS));
    long top =
        client
            .compare(emptyPlatformFrame, MODEL_COMPARE)
            .comparison()
            .changedBounds()
            .orElseThrow()
            .y();
    client.saveScreenshot(label + "_" + nameVisibility.toLowerCase(Locale.ROOT));
    client.removeEntity(npcUUID);
    client.await(Until.entityAbsent(Parameters.of("uuid", npcUUID.toString())));
    return top;
  }

  private static void assertLookAtNameTag(
      boolean isNameTagExpected, double x, double z, String label) {
    long topWithoutNameTag = changedAreaTop(x, z, "NEVER", label);
    long topWithLookAt = changedAreaTop(x, z, "LOOK_AT", label);

    assertEquals(
        isNameTagExpected,
        topWithoutNameTag - topWithLookAt >= MINIMUM_NAME_TAG_HEIGHT_PIXELS,
        "Changed area starts at " + topWithLookAt + ", without name tag at " + topWithoutNameTag);
  }

  @ParameterizedTest(name = "{0}")
  @CsvSource({"in_sight,0.5,4.5,true", "beside_sight,2.5,4.5,false", "too_far,0.5,10.5,false"})
  @DisplayName("Name tag only shows for the NPC the player looks at within range")
  void nameTagShowsOnlyForLookedAtNPC(String label, double x, double z, boolean isNameTagExpected) {
    assertLookAtNameTag(isNameTagExpected, x, z, label);
  }

  @Test
  @DisplayName("Name tag follows the looked at NPC while the game time is frozen")
  void nameTagFollowsLookDuringTickFreeze() {
    client.runCommand("tick freeze");
    try {
      assertLookAtNameTag(true, 0.5, 4.5, "frozen_first_npc");
      assertLookAtNameTag(true, 0.5, 4.5, "frozen_second_npc");
    } finally {
      client.runCommand("tick unfreeze");
    }
  }
}
