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

import static org.junit.jupiter.api.Assertions.assertAll;
import static org.junit.jupiter.api.Assertions.assertTrue;

import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.Until;
import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.data.CompareOptions;
import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.data.EntitySpawn;
import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.data.Parameters;
import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.data.ScreenshotOptions.CropRegion;
import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.data.api.CaptureComparison;
import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.data.api.CaptureCrop;
import java.util.EnumMap;
import java.util.Map;
import java.util.UUID;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;

class PoseSilhouetteClientTest extends ClientTestBase {

  private static final int PLATFORM_Y = 100;
  private static final int VIEW_Y = PLATFORM_Y + 1;
  private static final long SETTLED_TICKS = 5;
  private static final long POSE_RENDER_TICKS = 20;
  private static final long PLATFORM_LIGHTING_TICKS = 40;
  private static final String HUMANOID_TYPE = "easy_npc:humanoid";
  private static final EntitySpawn SHADOWLESS_FLOATING_NPC_SPAWN =
      EntitySpawn.of(HUMANOID_TYPE, 0.5, VIEW_Y + 2.0, 5.5);
  private static final String FROZEN_FLOATING_NPC_DATA =
      "DisplayAttribute:[{Type:\"NAME_VISIBILITY\",Text:\"NEVER\"}],"
          + "EntityAttribute:{NoGravity:1b},AnimationData:{Behavior:\"NONE\"}";
  private static final String ZERO_ROTATION_POSE_DATA = "ModelData:{Pose:\"CUSTOM\"}";
  private static final String T_POSE_DATA =
      "ModelData:{Pose:\"CUSTOM\",Rotation:{RightArm:[0f,0f,1.57f],LeftArm:[0f,0f,-1.57f]}}";
  private static final String Y_POSE_DATA =
      "ModelData:{Pose:\"CUSTOM\",Rotation:{RightArm:[0f,0f,2.36f],LeftArm:[0f,0f,-2.36f]}}";
  private static final String X_POSE_DATA =
      "ModelData:{Pose:\"CUSTOM\",Rotation:{RightArm:[0f,0f,2.36f],LeftArm:[0f,0f,-2.36f],"
          + "RightLeg:[0f,0f,0.5f],LeftLeg:[0f,0f,-0.5f]}}";
  private static final String SLEEPING_POSE_ID = "easy_npc:pose/humanoid/sleeping";

  private static final CompareOptions SILHOUETTE_COMPARE =
      CompareOptions.DEFAULT.withTolerance(32).withMinimumClusterSize(20);

  private static final double SPREAD_LIMB_MINIMUM_FACTOR = 1.5;
  private static final double UNCHANGED_BAND_MAXIMUM_FACTOR = 1.3;
  private static final double LOWERED_MAXIMUM_HEIGHT_FACTOR = 0.95;
  private static final double LYING_MAXIMUM_HEIGHT_FACTOR = 0.6;
  private static final double STANDING_MAXIMUM_DIFFERENCE = 0.1;
  private static final double CHANGED_MINIMUM_DIFFERENCE = 0.1;

  private static void prepareView() {
    awaitWorldSetupCapability();
    placeScene("viewing_platform", -3, PLATFORM_Y, -1);
    client.teleport(0.5, VIEW_Y, 0.5, 0, 0);
    client.await(Until.ticksElapsed(PLATFORM_LIGHTING_TICKS));
  }

  private static CropRegion searchRegionAbovePlatform(String emptyFrame) {
    CaptureComparison fullFrame = client.compare(emptyFrame).comparison();
    int width = (int) fullFrame.spaceWidth();
    int height = (int) fullFrame.spaceHeight();
    return new CropRegion(width / 4, 0, width / 2, height * 2 / 3);
  }

  private static CaptureComparison changesWithin(String baselineFrame, CropRegion region) {
    return client
        .compare(
            baselineFrame,
            SILHOUETTE_COMPARE.withRegion(region.x(), region.y(), region.width(), region.height()))
        .comparison();
  }

  private static UUID spawnFrozenFloatingNPC(String poseData) {
    String npcData =
        poseData.isEmpty() ? FROZEN_FLOATING_NPC_DATA : FROZEN_FLOATING_NPC_DATA + "," + poseData;
    UUID npcUUID =
        client.spawnEntity(
            SHADOWLESS_FLOATING_NPC_SPAWN
                .withRotation(180, 0)
                .withNoAi(true)
                .withNbt("{" + npcData + "}"));
    awaitNPCPresent(npcUUID);
    return npcUUID;
  }

  private static void awaitNPCPresent(UUID npcUUID) {
    client.await(
        Until.entityPresent(
            Parameters.of("type", HUMANOID_TYPE).with("uuid", npcUUID.toString())));
  }

  private static void setPose(String poseId, UUID npcUUID) {
    client.runCommand("easy_npc pose set " + poseId + " " + npcUUID);
    awaitPoseRendered();
  }

  private static void awaitPoseRendered() {
    client.await(Until.settled(SETTLED_TICKS));
    client.await(Until.ticksElapsed(POSE_RENDER_TICKS));
  }

  private static void removeNPC(UUID npcUUID) {
    client.removeEntity(npcUUID);
    client.await(Until.entityAbsent(Parameters.of("uuid", npcUUID.toString())));
  }

  private static Silhouette captureCustomPose(
      String emptyFrame, CropRegion searchRegion, String poseData, String label) {
    UUID npcUUID = spawnFrozenFloatingNPC(poseData);
    awaitPoseRendered();
    Silhouette silhouette = Silhouette.measure(emptyFrame, searchRegion);
    client.saveScreenshot(label);
    removeNPC(npcUUID);
    return silhouette;
  }

  private static double differenceRatio(
      String referenceFrame, Silhouette reference, CropRegion searchRegion) {
    return (double) changesWithin(referenceFrame, searchRegion).changedPixels()
        / Math.max(1, reference.pixels());
  }

  private static void assertSpreadBand(
      String label, Silhouette posed, Silhouette standing, Band band) {
    long posedWidth = posed.bandWidth(band);
    long standingWidth = standing.bandWidth(band);
    assertTrue(
        posedWidth >= standingWidth * SPREAD_LIMB_MINIMUM_FACTOR,
        label + " band is " + posedWidth + " px wide, standing " + standingWidth + " px");
  }

  private static void assertUnchangedBand(
      String label, Silhouette posed, Silhouette standing, Band band) {
    long posedWidth = posed.bandWidth(band);
    long standingWidth = standing.bandWidth(band);
    assertTrue(
        posedWidth <= standingWidth * UNCHANGED_BAND_MAXIMUM_FACTOR,
        label + " band is " + posedWidth + " px wide, standing " + standingWidth + " px");
  }

  @Test
  @DisplayName("Custom T, Y and X poses render their silhouettes")
  void customPosesRenderTheirSilhouettes() {
    prepareView();
    String emptyFrame = client.retainFrame();
    CropRegion searchRegion = searchRegionAbovePlatform(emptyFrame);
    Silhouette standing =
        captureCustomPose(emptyFrame, searchRegion, ZERO_ROTATION_POSE_DATA, "custom_standing");
    Silhouette tPose = captureCustomPose(emptyFrame, searchRegion, T_POSE_DATA, "custom_t");
    Silhouette yPose = captureCustomPose(emptyFrame, searchRegion, Y_POSE_DATA, "custom_y");
    Silhouette xPose = captureCustomPose(emptyFrame, searchRegion, X_POSE_DATA, "custom_x");

    assertAll(
        () -> assertSpreadBand("T arms", tPose, standing, Band.SHOULDERS),
        () -> assertUnchangedBand("T head", tPose, standing, Band.HEAD),
        () -> assertUnchangedBand("T feet", tPose, standing, Band.FEET),
        () -> assertSpreadBand("Y arms", yPose, standing, Band.HEAD),
        () -> assertUnchangedBand("Y feet", yPose, standing, Band.FEET),
        () -> assertSpreadBand("X arms", xPose, standing, Band.HEAD),
        () -> assertSpreadBand("X legs", xPose, standing, Band.FEET));
  }

  @ParameterizedTest(name = "{0}")
  @CsvSource({
    "easy_npc:pose/humanoid/standing, STANDING",
    "easy_npc:pose/humanoid/crouching, LOWERED",
    "easy_npc:pose/humanoid/chilling, LOWERED",
    "easy_npc:pose/humanoid/rest, LOWERED",
    "easy_npc:pose/humanoid/sitting, LOWERED",
    "easy_npc:pose/humanoid/sleeping, LYING",
    "easy_npc:pose/humanoid/waving, CHANGED",
    "easy_npc:pose/humanoid/guarding, CHANGED",
    "easy_npc:pose/humanoid/leaning, CHANGED",
    "minecraft:standing, STANDING",
    "minecraft:crouching, LOWERED",
    "minecraft:sleeping, LYING",
    "minecraft:swimming, LYING"
  })
  @DisplayName("Pose command renders the expected silhouette")
  void poseCommandRendersExpectedSilhouette(String poseId, ExpectedShape expectedShape) {
    prepareView();
    String poseName = poseId.substring(poseId.lastIndexOf('/') + 1).replace(':', '_');
    String emptyFrame = client.retainFrame();
    CropRegion searchRegion = searchRegionAbovePlatform(emptyFrame);
    UUID standingNPC = spawnFrozenFloatingNPC(ZERO_ROTATION_POSE_DATA);
    awaitPoseRendered();
    Silhouette standing = Silhouette.measure(emptyFrame, searchRegion);
    String standingFrame = client.retainFrame();
    client.saveScreenshot(poseName + "_reference");
    removeNPC(standingNPC);

    UUID posedNPC = spawnFrozenFloatingNPC("");
    setPose(poseId, posedNPC);
    Silhouette posed = Silhouette.measure(emptyFrame, searchRegion);
    double difference = differenceRatio(standingFrame, standing, searchRegion);
    client.saveScreenshot(poseName);
    removeNPC(posedNPC);

    double heightFactor = (double) posed.height() / standing.height();
    String measured =
        poseId + " difference " + difference + " height factor " + heightFactor + " " + posed;
    switch (expectedShape) {
      case STANDING -> assertTrue(difference <= STANDING_MAXIMUM_DIFFERENCE, measured);
      case CHANGED -> assertTrue(difference >= CHANGED_MINIMUM_DIFFERENCE, measured);
      case LOWERED -> assertTrue(heightFactor <= LOWERED_MAXIMUM_HEIGHT_FACTOR, measured);
      case LYING -> assertTrue(heightFactor <= LYING_MAXIMUM_HEIGHT_FACTOR, measured);
    }
  }

  @Test
  @DisplayName("Pose set by command survives reopening the world")
  void commandPoseSurvivesReopeningTheWorld() {
    prepareView();
    String emptyFrame = client.retainFrame();
    CropRegion searchRegion = searchRegionAbovePlatform(emptyFrame);
    UUID npcUUID = spawnFrozenFloatingNPC("");
    awaitPoseRendered();
    Silhouette standing = Silhouette.measure(emptyFrame, searchRegion);
    setPose(SLEEPING_POSE_ID, npcUUID);
    Silhouette sleeping = Silhouette.measure(emptyFrame, searchRegion);
    String sleepingFrame = client.retainFrame();

    client.reopenWorld();
    awaitNPCPresent(npcUUID);
    client.await(Until.chunksRendered());
    awaitPoseRendered();
    Silhouette reopened = Silhouette.measure(emptyFrame, searchRegion);
    double difference = differenceRatio(sleepingFrame, sleeping, searchRegion);
    client.saveScreenshot("sleeping_after_reopen");
    removeNPC(npcUUID);

    double heightFactor = (double) reopened.height() / standing.height();
    String measured = "difference " + difference + " height factor " + heightFactor;
    assertAll(
        () -> assertTrue(heightFactor <= LYING_MAXIMUM_HEIGHT_FACTOR, measured),
        () -> assertTrue(difference <= STANDING_MAXIMUM_DIFFERENCE, measured));
  }

  enum ExpectedShape {
    STANDING,
    CHANGED,
    LOWERED,
    LYING
  }

  enum Band {
    HEAD(0.0, 0.2),
    SHOULDERS(0.2, 0.45),
    FEET(0.8, 1.0);

    private final double start;
    private final double end;

    Band(double start, double end) {
      this.start = start;
      this.end = end;
    }

    private long widthWithin(String emptyFrame, CaptureCrop bounds) {
      long firstRow = bounds.y() + (long) Math.floor(this.start * bounds.height());
      long lastRow =
          Math.min(
              bounds.y() + bounds.height() - 1,
              bounds.y() + (long) Math.ceil(this.end * bounds.height()) - 1);
      CropRegion band =
          new CropRegion(
              (int) bounds.x(), (int) firstRow, (int) bounds.width(), (int) (lastRow - firstRow + 1));
      return changesWithin(emptyFrame, band).changedBounds().map(CaptureCrop::width).orElse(0L);
    }
  }

  private record Silhouette(CaptureCrop bounds, long pixels, Map<Band, Long> bandWidths) {

    private static Silhouette measure(String emptyFrame, CropRegion searchRegion) {
      CaptureComparison npcChanges = changesWithin(emptyFrame, searchRegion);
      CaptureCrop bounds =
          npcChanges
              .changedBounds()
              .orElseThrow(() -> new AssertionError("No NPC silhouette was rendered"));
      Map<Band, Long> bandWidths = new EnumMap<>(Band.class);
      for (Band band : Band.values()) {
        bandWidths.put(band, band.widthWithin(emptyFrame, bounds));
      }
      return new Silhouette(bounds, npcChanges.changedPixels(), bandWidths);
    }

    private long height() {
      return this.bounds.height();
    }

    private long bandWidth(Band band) {
      return this.bandWidths.get(band);
    }

    @Override
    public String toString() {
      return "silhouette "
          + this.bounds.width()
          + "x"
          + this.bounds.height()
          + " at "
          + this.bounds.x()
          + ","
          + this.bounds.y()
          + " bands "
          + this.bandWidths;
    }
  }
}
