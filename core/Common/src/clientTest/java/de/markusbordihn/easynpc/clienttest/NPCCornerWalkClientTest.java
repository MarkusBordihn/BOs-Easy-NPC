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

import static org.junit.jupiter.api.Assertions.assertTrue;

import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.Until;
import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.data.Parameters;
import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.data.TestArea;
import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.data.api.Entity;
import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.data.api.Position;
import java.time.Duration;
import java.util.ArrayList;
import java.util.List;
import java.util.UUID;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;

class NPCCornerWalkClientTest extends ClientTestBase {

  private static final String NPC_TYPE = "easy_npc:humanoid";
  private static final String FLOOR_BLOCK = "minecraft:smooth_stone";
  private static final int PLATFORM_Y = 100;
  private static final int VIEW_Y = PLATFORM_Y + 1;
  private static final TestArea EAST_LEG = TestArea.between(2, PLATFORM_Y, 6, 9, PLATFORM_Y, 8);
  private static final double PLAYER_X = 8.5;
  private static final double PLAYER_Z = 7.5;
  private static final float PLAYER_FACING_WEST_YAW = 90.0F;
  private static final float PLAYER_PITCH = 25.0F;
  private static final long IDLE_TICKS = 60;
  private static final long STOPPING_TICKS = 20;
  private static final long STANDING_TICKS = 100;
  private static final double ARRIVED_DISTANCE = 3.0;
  private static final double FALL_TOLERANCE = 0.5;
  private static final double TELEPORT_STEP_DISTANCE = 3.0;
  private static final double MAXIMUM_WALKED_BLOCKS_PER_TICK = 0.5;
  private static final double MAX_TOTAL_TURN_DEGREES = 270.0;
  private static final double MAX_STANDING_DRIFT = 0.5;
  private static final Duration WALK_TIMEOUT = Duration.ofSeconds(10);

  private UUID npcUUID;

  private static double wrapDegrees(double degrees) {
    return ((degrees % 360) + 540) % 360 - 180;
  }

  private static double horizontalDistance(Position from, Position to) {
    return Math.hypot(to.x() - from.x(), to.z() - from.z());
  }

  private static double maximumStepDistance(long elapsedServerTicks) {
    return Math.max(
        TELEPORT_STEP_DISTANCE, elapsedServerTicks * MAXIMUM_WALKED_BLOCKS_PER_TICK);
  }

  private static double totalTurnDegrees(List<Entity> samples) {
    double totalTurn = 0;
    for (int i = 1; i < samples.size(); i++) {
      totalTurn +=
          Math.abs(
              wrapDegrees(samples.get(i).rotation().yaw() - samples.get(i - 1).rotation().yaw()));
    }
    return totalTurn;
  }

  @BeforeEach
  void standAtEndOfCorner() {
    awaitWorldSetupCapability();
    placeScene("walkway", -1, PLATFORM_Y, -1);
    client.fill(EAST_LEG, FLOOR_BLOCK);
    client.teleport(PLAYER_X, VIEW_Y, PLAYER_Z, PLAYER_FACING_WEST_YAW, PLAYER_PITCH);
  }

  @Test
  @DisplayName("Following NPC walks around a corner without cutting it and then stands still")
  void followingNPCWalksAroundCorner() {
    client.runCommand("summon " + NPC_TYPE + " 0.5 " + VIEW_Y + " 0.5");
    this.npcUUID =
        UUID.fromString(
            client.awaitEntity(entityTypeInSearchRadius(NPC_TYPE), entity -> true).uuid());
    client.await(Until.ticksElapsed(IDLE_TICKS));

    List<Entity> walkSamples = new ArrayList<>();
    List<Long> walkSampleTicks = new ArrayList<>();
    client.runCommand("easy_npc objective " + this.npcUUID + " set follow player @s");
    client.awaitEntity(
            this.npcParameters(),
            entity -> {
              walkSamples.add(entity);
              walkSampleTicks.add(serverGameTick());
              return entity.distance() <= ARRIVED_DISTANCE;
            },
            WALK_TIMEOUT);
    client.saveScreenshot("npc_walked_around_corner");

    for (int i = 1; i < walkSamples.size(); i++) {
      Position position = walkSamples.get(i).position();
      assertTrue(
          position.y() >= VIEW_Y - FALL_TOLERANCE,
          "NPC fell off the corner at " + position);
      assertTrue(
          horizontalDistance(walkSamples.get(i - 1).position(), position)
              < maximumStepDistance(walkSampleTicks.get(i) - walkSampleTicks.get(i - 1)),
          "NPC teleported instead of walking, reached " + position);
    }
    double totalTurn = totalTurnDegrees(walkSamples);
    assertTrue(
        totalTurn <= MAX_TOTAL_TURN_DEGREES,
        "NPC turned "
            + totalTurn
            + " degrees in total on its way, yaw samples: "
            + walkSamples.stream().map(sample -> Math.round(sample.rotation().yaw())).toList());

    client.await(Until.ticksElapsed(STOPPING_TICKS));
    Entity stoppedNPC = client.awaitEntity(this.npcParameters(), entity -> true);
    client.await(Until.ticksElapsed(STANDING_TICKS));
    Entity standingNPC = client.awaitEntity(this.npcParameters(), entity -> true);
    client.saveScreenshot("npc_stands_after_corner");
    assertTrue(
        horizontalDistance(stoppedNPC.position(), standingNPC.position()) <= MAX_STANDING_DRIFT,
        "NPC kept moving from "
            + stoppedNPC.position()
            + " to "
            + standingNPC.position()
            + " after it arrived");
  }

  @AfterEach
  void removeNPC() {
    if (this.npcUUID != null) {
      client.runCommand("easy_npc delete " + this.npcUUID);
    }
  }

  private Parameters npcParameters() {
    return entityInSearchRadius(NPC_TYPE, this.npcUUID);
  }
}
