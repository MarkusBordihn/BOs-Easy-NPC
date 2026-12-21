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

import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.GameClient.TemporaryChange;
import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.Until;
import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.data.CompareOptions;
import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.data.EntitySpawn;
import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.data.GameMode;
import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.data.Parameters;
import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.data.ScreenshotOptions;
import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.data.ScreenshotOptions.Space;
import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.data.TestArea;
import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.data.Weather;
import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.data.api.CaptureCrop;
import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.data.api.Entity;
import java.util.ArrayList;
import java.util.List;
import java.util.Locale;
import java.util.UUID;
import java.util.concurrent.TimeUnit;
import java.util.function.Supplier;
import java.util.stream.Stream;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Timeout;
import org.junit.jupiter.api.condition.EnabledIfEnvironmentVariable;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.MethodSource;

@EnabledIfEnvironmentVariable(named = "EASY_NPC_SKIN_SHOWCASE", matches = "true")
class SkinShowcaseClientTest extends ClientTestBase {

  private static final List<ShowcaseModel> SHOWCASE_MODELS =
      List.of(
          new ShowcaseModel(
              "humanoid_slim", List.of("MAGE_01", "KAWORRU"), List.of("BLACKSMITH_01")),
          new ShowcaseModel("orc", List.of("ORC_WARRIOR", "ORC_SHAMAN"), List.of("ORC_FROST")),
          new ShowcaseModel(
              "fairy", List.of(), List.of("GREEN", "RED", "BLUE", "VIOLET", "AUTUMN")));

  private static final String FLOOR_BLOCK = "minecraft:smooth_stone";
  private static final String WALL_BLOCK = "minecraft:light_gray_concrete";
  private static final String AIR_BLOCK = "minecraft:air";
  private static final int FLOOR_Y = 100;
  private static final int VIEW_Y = FLOOR_Y + 1;
  private static final int STAGE_HALF_WIDTH = 14;
  private static final int STAGE_FRONT_Z = -8;
  private static final int WALL_Z = 6;
  private static final int WALL_TOP_Y = FLOOR_Y + 12;
  private static final TestArea STAGE_FLOOR =
      TestArea.between(-STAGE_HALF_WIDTH, FLOOR_Y, STAGE_FRONT_Z, STAGE_HALF_WIDTH, FLOOR_Y, WALL_Z);
  private static final TestArea STAGE_AIR =
      TestArea.between(
          -STAGE_HALF_WIDTH, VIEW_Y, STAGE_FRONT_Z, STAGE_HALF_WIDTH, WALL_TOP_Y, WALL_Z - 1);
  private static final TestArea STAGE_WALL =
      TestArea.between(-STAGE_HALF_WIDTH, VIEW_Y, WALL_Z, STAGE_HALF_WIDTH, WALL_TOP_Y, WALL_Z);
  private static final double NPC_X = 0.5;
  private static final double NPC_Z = 3.5;
  private static final float FACING_PLAYER_YAW = 180.0F;
  private static final float FACING_WALL_YAW = 0.0F;
  private static final float FRONT_LEFT_THREE_QUARTER_YAW = 225.0F;
  private static final float PLAYER_FACING_WALL_YAW = 0.0F;
  private static final double PLAYER_EYE_HEIGHT = 1.62;
  private static final double PROBE_DISTANCE = 6.0;
  private static final double PROBE_EYE_Y = VIEW_Y + 1.0;
  private static final double VERTICAL_FIELD_OF_VIEW_DEGREES = 70.0;
  private static final int GUI_WIDTH = 1280 / 2;
  private static final int GUI_HEIGHT = 720 / 2;
  private static final double FRAME_HEIGHT_FILL = 0.8;
  private static final double FRAME_WIDTH_FILL = 0.8;
  private static final double LINEUP_MINIMUM_SPACING = 1.25;
  private static final double LINEUP_GAP = 0.5;
  private static final long DAY_TIME_NOON = 6000;
  private static final long RENDER_TICKS = 20;
  private static final int FRAMING_REFINEMENTS = 2;
  private static final int ANIMATION_BOUNDS_SAMPLES = 7;
  private static final long ANIMATION_SAMPLE_TICKS = 3;
  private static final CompareOptions NPC_COMPARE = CompareOptions.DEFAULT.withTolerance(24);
  private static final ScreenshotOptions FULL_WINDOW_SCREENSHOT =
      ScreenshotOptions.DEFAULT.withSpace(Space.WINDOW);
  private static final String HIDDEN_NAME_TAG_DATA =
      "DisplayAttribute:[{Type:\"NAME_VISIBILITY\",Text:\"NEVER\"}]";
  private static final String DEFAULT_SKIN_DATA = "SkinData:{Type:\"DEFAULT\"}";

  private static List<ShowcaseModel> showcaseModels() {
    return SHOWCASE_MODELS;
  }

  private static void buildStage() {
    awaitWorldSetupCapability();
    client.teleport(NPC_X, VIEW_Y, NPC_Z - PROBE_DISTANCE, PLAYER_FACING_WALL_YAW, 0);
    client.await(Until.settled(RENDER_TICKS));
    client.fill(STAGE_AIR, AIR_BLOCK);
    client.fill(STAGE_FLOOR, FLOOR_BLOCK);
    client.fill(STAGE_WALL, WALL_BLOCK);
  }

  private static void hideInterface() {
    client.renderSettings(
        Parameters.of()
            .with("gui", false)
            .with("hud", false)
            .with("crosshair", false)
            .with("hand", false)
            .with("chat", false)
            .with("nameTags", false)
            .with("toasts", false)
            .with("autosaveIndicator", false));
  }

  private static Entity spawnShowcaseNPC(ShowcaseModel model, String variant, double x, float yaw) {
    String npcData =
        String.join(
            ",", HIDDEN_NAME_TAG_DATA, DEFAULT_SKIN_DATA, "VariantType:\"" + variant + "\"");
    UUID npcUUID =
        client.spawnEntity(
            EntitySpawn.of(model.entityId(), x, VIEW_Y, NPC_Z)
                .withRotation(yaw, 0)
                .withNoAi(true)
                .withNbt("{" + npcData + "}"));
    return client.awaitEntity(entityInSearchRadius(model.entityId(), npcUUID), entity -> true);
  }

  private static void removeAndAwaitAbsent(Entity entity) {
    client.removeEntity(UUID.fromString(entity.uuid()));
    client.await(Until.entityAbsent(Parameters.of("uuid", entity.uuid())));
  }

  private static void placeCamera(CameraPose pose) {
    client.teleport(
        pose.eyeX(),
        pose.eyeY() - PLAYER_EYE_HEIGHT,
        NPC_Z - pose.distanceToNPCs(),
        PLAYER_FACING_WALL_YAW,
        0);
    client.await(Until.settled(RENDER_TICKS));
  }

  private static CaptureCrop changedBounds(String emptyStageFrame) {
    return client.compare(emptyStageFrame, NPC_COMPARE).comparison().changedBounds().orElseThrow();
  }

  private static GuiBounds measureNPCBounds(String emptyStageFrame) {
    GuiBounds npcBounds = GuiBounds.of(changedBounds(emptyStageFrame));
    for (int sample = 1; sample < ANIMATION_BOUNDS_SAMPLES; sample++) {
      client.await(Until.ticksElapsed(ANIMATION_SAMPLE_TICKS));
      npcBounds = npcBounds.union(changedBounds(emptyStageFrame));
    }
    return npcBounds;
  }

  private static MeasuredNPCs spawnAndMeasure(
      CameraPose pose, Supplier<List<Entity>> npcSpawner) {
    placeCamera(pose);
    String emptyStageFrame = client.retainFrame();
    List<Entity> npcs = npcSpawner.get();
    client.await(Until.settled(RENDER_TICKS));
    return new MeasuredNPCs(npcs, measureNPCBounds(emptyStageFrame));
  }

  private static double saveFramedScreenshot(String label, Supplier<List<Entity>> npcSpawner) {
    MeasuredNPCs probedNPCs = spawnAndMeasure(CameraPose.PROBE, npcSpawner);
    probedNPCs.remove();
    double npcWidth = probedNPCs.bounds().width() * CameraPose.PROBE.blocksPerGuiPixel();
    CameraPose pose = CameraPose.PROBE.framing(probedNPCs.bounds());
    for (int refinement = 1; refinement < FRAMING_REFINEMENTS; refinement++) {
      MeasuredNPCs refinedNPCs = spawnAndMeasure(pose, npcSpawner);
      refinedNPCs.remove();
      pose = pose.framing(refinedNPCs.bounds());
    }

    MeasuredNPCs framedNPCs = spawnAndMeasure(pose, npcSpawner);
    client.saveScreenshot(label, FULL_WINDOW_SCREENSHOT);
    framedNPCs.remove();
    assertTrue(
        framedNPCs.bounds().isInsideFrame(),
        label + " NPCs at " + framedNPCs.bounds() + " touch the edge of the frame");
    return npcWidth;
  }

  private static double saveCloseUp(
      ShowcaseModel model, String variant, String viewName, float yaw) {
    return saveFramedScreenshot(
        "skin_" + variant.toLowerCase(Locale.ROOT) + "_" + viewName,
        () -> List.of(spawnShowcaseNPC(model, variant, NPC_X, yaw)));
  }

  private static void saveLineup(ShowcaseModel model, double npcWidth) {
    List<String> variants =
        Stream.concat(model.existingVariants().stream(), model.newVariants().stream()).toList();
    double spacing = Math.max(LINEUP_MINIMUM_SPACING, npcWidth + LINEUP_GAP);
    saveFramedScreenshot(
        "skin_" + model.name() + "_lineup",
        () -> {
          List<Entity> lineupNPCs = new ArrayList<>();
          for (int i = 0; i < variants.size(); i++) {
            double leftToRightX = NPC_X - (i - (variants.size() - 1) / 2.0) * spacing;
            lineupNPCs.add(
                spawnShowcaseNPC(model, variants.get(i), leftToRightX, FACING_PLAYER_YAW));
          }
          return lineupNPCs;
        });
  }

  @ParameterizedTest(name = "{0}")
  @MethodSource("showcaseModels")
  @DisplayName("Skin variants of one model render as close-ups and side by side")
  @Timeout(value = 4, unit = TimeUnit.MINUTES)
  void skinVariantsRenderForReview(ShowcaseModel model) {
    try (TemporaryChange landing = client.setGameMode(GameMode.SURVIVAL);
        TemporaryChange spectator = client.setGameMode(GameMode.SPECTATOR);
        TemporaryChange noMobSpawning = client.setGameRule("doMobSpawning", false);
        TemporaryChange noDaylightCycle = client.setGameRule("doDaylightCycle", false);
        TemporaryChange noWeatherCycle = client.setGameRule("doWeatherCycle", false);
        TemporaryChange noon = client.setDayTime(DAY_TIME_NOON);
        TemporaryChange clearWeather = client.setWeather(Weather.CLEAR)) {
      buildStage();
      hideInterface();
      double widestNPCWidth = 0;
      for (String variant : model.existingVariants()) {
        widestNPCWidth =
            Math.max(widestNPCWidth, saveCloseUp(model, variant, "front", FACING_PLAYER_YAW));
      }
      for (String variant : model.newVariants()) {
        widestNPCWidth =
            Math.max(widestNPCWidth, saveCloseUp(model, variant, "front", FACING_PLAYER_YAW));
        saveCloseUp(model, variant, "back", FACING_WALL_YAW);
        saveCloseUp(model, variant, "side", FRONT_LEFT_THREE_QUARTER_YAW);
      }
      saveLineup(model, widestNPCWidth);
    }
  }

  private record GuiBounds(long minX, long minY, long maxX, long maxY) {

    private static GuiBounds of(CaptureCrop crop) {
      return new GuiBounds(crop.x(), crop.y(), crop.x() + crop.width(), crop.y() + crop.height());
    }

    private GuiBounds union(CaptureCrop crop) {
      GuiBounds other = of(crop);
      return new GuiBounds(
          Math.min(this.minX, other.minX),
          Math.min(this.minY, other.minY),
          Math.max(this.maxX, other.maxX),
          Math.max(this.maxY, other.maxY));
    }

    private long width() {
      return this.maxX - this.minX;
    }

    private long height() {
      return this.maxY - this.minY;
    }

    private double centerX() {
      return (this.minX + this.maxX) / 2.0;
    }

    private double centerY() {
      return (this.minY + this.maxY) / 2.0;
    }

    private boolean isInsideFrame() {
      return this.minX > 0 && this.minY > 0 && this.maxX < GUI_WIDTH && this.maxY < GUI_HEIGHT;
    }
  }

  private record MeasuredNPCs(List<Entity> npcs, GuiBounds bounds) {

    private void remove() {
      this.npcs.forEach(SkinShowcaseClientTest::removeAndAwaitAbsent);
    }
  }

  private record CameraPose(double eyeX, double eyeY, double distanceToNPCs) {

    private static final CameraPose PROBE = new CameraPose(NPC_X, PROBE_EYE_Y, PROBE_DISTANCE);

    private double blocksPerGuiPixel() {
      double frameHeightInBlocks =
          2 * this.distanceToNPCs * Math.tan(Math.toRadians(VERTICAL_FIELD_OF_VIEW_DEGREES / 2));
      return frameHeightInBlocks / GUI_HEIGHT;
    }

    private CameraPose framing(GuiBounds npcBounds) {
      double framingScale =
          Math.max(
              npcBounds.height() / (FRAME_HEIGHT_FILL * GUI_HEIGHT),
              npcBounds.width() / (FRAME_WIDTH_FILL * GUI_WIDTH));
      return new CameraPose(
          this.eyeX - (npcBounds.centerX() - GUI_WIDTH / 2.0) * this.blocksPerGuiPixel(),
          this.eyeY - (npcBounds.centerY() - GUI_HEIGHT / 2.0) * this.blocksPerGuiPixel(),
          this.distanceToNPCs * framingScale);
    }
  }

  private record ShowcaseModel(
      String name, List<String> existingVariants, List<String> newVariants) {

    private String entityId() {
      return "easy_npc:" + this.name;
    }

    @Override
    public String toString() {
      return this.name;
    }
  }
}
