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
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.By;
import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.GameClient.TemporaryChange;
import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.Until;
import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.data.CompareOptions;
import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.data.EntitySpawn;
import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.data.Parameters;
import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.data.api.CaptureComparison;
import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.data.api.CaptureCrop;
import de.markusbordihn.clientruntimeinterfacetoolkit.testrunner.data.api.Position;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import java.util.UUID;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.DisplayName;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;

class DialogScreenClientTest extends ClientTestBase {

  private static final String TEST_TAG = "easynpc_clienttest";
  private static final String TEST_NPC_SELECTOR = "@e[tag=" + TEST_TAG + ",limit=1]";
  private static final List<String> TEST_NPC_TYPES =
      List.of("easy_npc:humanoid", "easy_npc:villager");
  private static final int TEST_NPC_RADIUS = 16;
  private static final String DIALOG_SCREEN_ID =
      "de.markusbordihn.easynpc.client.screen.dialog.dialogscreenwrapper";
  private static final String BANK_TELLER_PRESET =
      "easy_npc:default_preset/villager/bank_teller.npc.snbt";
  private static final String BANK_OBJECTIVE = "easy_npc_bank";
  private static final String BANK_TELLER_FIVE_EMERALDS = "5 Emeralds";
  private static final int TYPEWRITER_REVEAL_TICKS = 40;
  private static final String MISSING_TEXTURE = "easy_npc:textures/missing_portrait.png";
  private static final String BLANK_TEXTURE = "easy_npc:textures/entity/blank.png";
  private static final CompareOptions PORTRAIT_COMPARE =
      CompareOptions.DEFAULT.withTolerance(32).withMinimumClusterSize(20);
  private static final long MINIMUM_PORTRAIT_PIXELS = 400;
  private static final Map<String, String> retainedDialogFrames = new HashMap<>();

  @Test
  @DisplayName("Dialog button resolves @npc and closes the dialog on click")
  void dialogButtonResolvesNpcNameAndCloses() {
    client.runCommand(
        "summon easy_npc:humanoid ~ ~ ~3 {Tags:[\""
            + TEST_TAG
            + "\"],CustomName:\"Tester\",DialogData:{Type:\"STANDARD\",DialogDataSet:[{"
            + "Label:\"default\",Texts:[{Text:\"Hi\"}],Buttons:[{Name:\"Talk to @npc\","
            + "Label:\"talk\",Actions:[{Type:\"CLOSE_DIALOG\"}]}]}]}}");
    client.runCommand(
        "easy_npc dialog open " + TEST_NPC_SELECTOR + " @s",
        Until.screen(DIALOG_SCREEN_ID),
        Until.widgetPresent(By.text("Talk to Tester")));

    client.saveScreenshot("dialog");
    client.clickAndAwait(By.text("Talk to Tester"), Until.noScreen());
  }

  @Test
  @DisplayName("Missing avatar image falls back to the placeholder head on the avatar side")
  void missingAvatarImageShowsPlaceholder() {
    String blankFrame = this.dialogFrame(avatarOptions("TEXTURE", BLANK_TEXTURE, "LEFT"));
    this.openDialogWithAvatarOptions(avatarOptions("TEXTURE", MISSING_TEXTURE, "LEFT"));

    assertPortraitOnSide(portraitRowChanges(blankFrame), "LEFT");
    client.saveScreenshot("dialog_avatar_missing_texture");
    client.clickAndAwait(By.text("Close"), Until.noScreen());
  }

  @ParameterizedTest(name = "{0} {1} on the {2} side")
  @CsvSource({
    "ITEM, minecraft:diamond, RIGHT, dialog_avatar_item_right",
    "ITEM, minecraft:grass_block, LEFT, dialog_avatar_block_left",
    "TEXTURE, minecraft:textures/item/emerald.png, LEFT, dialog_avatar_texture_left",
    "TEXTURE, minecraft:textures/item/emerald.png, RIGHT, dialog_avatar_texture_right"
  })
  void portraitReplacesThePlaceholderOnItsSide(
      String avatarType, String avatarSource, String avatarSide, String screenshotName) {
    String blankFrame = this.dialogFrame(avatarOptions("TEXTURE", BLANK_TEXTURE, avatarSide));
    String placeholderFrame =
        this.dialogFrame(avatarOptions("TEXTURE", MISSING_TEXTURE, avatarSide));
    this.openDialogWithAvatarOptions(avatarOptions(avatarType, avatarSource, avatarSide));

    assertPortraitOnSide(portraitRowChanges(blankFrame), avatarSide);
    CaptureComparison againstPlaceholder = portraitRowChanges(placeholderFrame);
    assertTrue(
        againstPlaceholder.changedPixels() >= MINIMUM_PORTRAIT_PIXELS,
        avatarSource + " still shows the placeholder: " + againstPlaceholder);
    client.saveScreenshot(screenshotName);
    client.clickAndAwait(By.text("Close"), Until.noScreen());
  }

  @ParameterizedTest(name = "NPC model on the {0} side")
  @CsvSource({"LEFT, dialog_avatar_entity_left", "RIGHT, dialog_avatar_entity_right"})
  void npcModelAvatarRendersOnItsSide(String avatarSide, String screenshotName) {
    String blankFrame = this.dialogFrame(avatarOptions("TEXTURE", BLANK_TEXTURE, avatarSide));
    this.openDialogWithAvatarOptions("AvatarType:\"ENTITY\",AvatarSide:\"" + avatarSide + "\"");

    assertPortraitOnSide(portraitRowChanges(blankFrame), avatarSide);
    client.saveScreenshot(screenshotName);
    client.clickAndAwait(By.text("Close"), Until.noScreen());
  }

  private static String avatarOptions(String avatarType, String avatarSource, String avatarSide) {
    return "AvatarType:\""
        + avatarType
        + "\",AvatarSource:\""
        + avatarSource
        + "\",AvatarSide:\""
        + avatarSide
        + "\"";
  }

  private static CaptureComparison portraitRowChanges(String baselineFrame) {
    CaptureComparison fullFrame = client.compare(baselineFrame, PORTRAIT_COMPARE).comparison();
    int width = (int) fullFrame.spaceWidth();
    int height = (int) fullFrame.spaceHeight();
    return client
        .compare(
            baselineFrame, PORTRAIT_COMPARE.withRegion(0, height * 3 / 10, width, height * 3 / 10))
        .comparison();
  }

  private static void assertPortraitOnSide(CaptureComparison portraitChanges, String avatarSide) {
    CaptureCrop bounds =
        portraitChanges
            .changedBounds()
            .orElseThrow(() -> new AssertionError("Nothing changed at the portrait position"));
    double screenCenter = portraitChanges.spaceWidth() / 2;
    boolean onExpectedSide =
        "RIGHT".equals(avatarSide)
            ? bounds.x() > screenCenter
            : bounds.x() + bounds.width() < screenCenter;
    assertAll(
        () ->
            assertTrue(
                portraitChanges.changedPixels() >= MINIMUM_PORTRAIT_PIXELS,
                "The portrait is too small: " + portraitChanges),
        () ->
            assertTrue(
                onExpectedSide,
                "The portrait is not on the " + avatarSide + " side: " + portraitChanges));
  }

  private String dialogFrame(String avatarOptions) {
    return retainedDialogFrames.computeIfAbsent(avatarOptions, this::retainDialogFrame);
  }

  private String retainDialogFrame(String avatarOptions) {
    this.openDialogWithAvatarOptions(avatarOptions);
    String frame = client.retainFrame();
    client.clickAndAwait(By.text("Close"), Until.noScreen());
    removeTestNPCs();
    return frame;
  }

  // Entity#kill leaves smoke particles behind, which drift into the compared frames.
  private static void removeTestNPCs() {
    TEST_NPC_TYPES.forEach(npcType -> client.clearEntities(npcType, TEST_NPC_RADIUS));
  }

  private void openDialogWithAvatarOptions(String avatarOptions) {
    Position playerPosition = client.playerPosition();
    UUID npcUUID =
        client.spawnEntity(
            EntitySpawn.of(
                    "easy_npc:humanoid",
                    playerPosition.x(),
                    playerPosition.y(),
                    playerPosition.z() + 3)
                .withNbt(
                    "{Tags:[\""
                        + TEST_TAG
                        + "\"],DialogData:{Type:\"STANDARD\",DialogDataSet:[{Label:\"default\","
                        + "Options:{"
                        + avatarOptions
                        + "},Texts:[{Text:\"Have a look at this portrait.\"}],"
                        + "Buttons:[{Name:\"Close\",Label:\"close\","
                        + "Actions:[{Type:\"CLOSE_DIALOG\"}]}]}]}}"));
    client.await(Until.entityPresent(Parameters.of("uuid", npcUUID.toString())));
    client.runCommand(
        "easy_npc dialog open " + TEST_NPC_SELECTOR + " @s",
        Until.screen(DIALOG_SCREEN_ID),
        Until.widgetPresent(By.text("Close")));
    client.await(Until.ticksElapsed(TYPEWRITER_REVEAL_TICKS));
  }

  @Test
  @DisplayName(
      "Bank Teller preset locks only the withdraw button, not the deposit button of the same label")
  void equalButtonLabelsLockPerDialog() {
    awaitWorldSetupCapability();
    client.clearInventory();
    client.giveItem("minecraft:emerald", 5);
    try (TemporaryChange bankObjective =
        client.addScoreboardObjective(BANK_OBJECTIVE, BANK_OBJECTIVE)) {
      client.runCommand("easy_npc preset import_new default " + BANK_TELLER_PRESET + " ~ ~ ~3");
      client.runCommand("tag @e[type=easy_npc:villager,sort=nearest,limit=1] add " + TEST_TAG);

      client.runCommand(
          "easy_npc dialog open " + TEST_NPC_SELECTOR + " @s deposit",
          Until.screen(DIALOG_SCREEN_ID),
          Until.widgetPresent(By.text(BANK_TELLER_FIVE_EMERALDS)));
      client.saveScreenshot("dialog_deposit");
      assertTrue(
          isEnabledWidget(By.text(BANK_TELLER_FIVE_EMERALDS)),
          "The deposit button is locked although the player carries 5 emeralds");

      client.closeScreen();
      client.await(Until.noScreen());
      client.runCommand(
          "easy_npc dialog open " + TEST_NPC_SELECTOR + " @s withdraw",
          Until.screen(DIALOG_SCREEN_ID),
          Until.widgetPresent(By.text(BANK_TELLER_FIVE_EMERALDS)));
      client.saveScreenshot("dialog_withdraw");
      assertFalse(
          isEnabledWidget(By.text(BANK_TELLER_FIVE_EMERALDS)),
          "The withdraw button is not locked although the player has no balance");

      client.closeScreen();
      client.await(Until.noScreen());
    }
  }

  @AfterEach
  void resetScene() {
    removeTestNPCs();
    client.clearInventory();
  }
}
