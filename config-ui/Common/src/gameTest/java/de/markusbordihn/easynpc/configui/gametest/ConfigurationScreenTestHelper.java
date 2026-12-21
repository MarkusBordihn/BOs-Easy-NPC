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

package de.markusbordihn.easynpc.configui.gametest;

import de.markusbordihn.easynpc.configui.data.screen.AdditionalScreenData;
import de.markusbordihn.easynpc.configui.menu.MenuManager;
import de.markusbordihn.easynpc.configui.menu.configuration.ConfigurationMenu;
import de.markusbordihn.easynpc.configui.menu.configuration.ConfigurationMenuHandler;
import de.markusbordihn.easynpc.data.action.ActionDataEntry;
import de.markusbordihn.easynpc.data.action.ActionDataSet;
import de.markusbordihn.easynpc.data.action.ActionDataType;
import de.markusbordihn.easynpc.data.action.ActionEventType;
import de.markusbordihn.easynpc.data.configuration.ConfigurationType;
import de.markusbordihn.easynpc.data.screen.ScreenData;
import de.markusbordihn.easynpc.entity.easynpc.EasyNPC;
import de.markusbordihn.easynpc.gametest.GameTestHelpers;
import java.util.UUID;
import net.minecraft.gametest.framework.GameTestHelper;
import net.minecraft.server.level.ServerPlayer;
import net.minecraft.world.MenuProvider;
import net.minecraft.world.entity.EntityType;
import net.minecraft.world.entity.PathfinderMob;
import net.minecraft.world.inventory.MenuType;
import net.minecraft.world.phys.Vec3;

public class ConfigurationScreenTestHelper {

  private ConfigurationScreenTestHelper() {}

  public static UUID mockOpenConfigurationScreen(
      ServerPlayer serverPlayer,
      ConfigurationType configurationType,
      EasyNPC<?> easyNPC,
      MenuType<? extends ConfigurationMenu> menuType) {
    MenuProvider menuProvider =
        ConfigurationMenuHandler.getMenuProvider(
            configurationType,
            easyNPC,
            menuType,
            ConfigurationMenuHandler.getScreenData(configurationType, easyNPC, serverPlayer, 0));
    UUID menuId = MenuManager.registerMenu(easyNPC.getEntityUUID(), menuProvider, serverPlayer);
    MenuManager.openMenu(menuId, serverPlayer);
    return menuId;
  }

  public static void testConfigurationScreen(
      GameTestHelper helper,
      EntityType<? extends PathfinderMob> npcEntityType,
      ConfigurationType configurationType,
      MenuType<? extends ConfigurationMenu> menuType) {
    ServerPlayer serverPlayer = GameTestHelpers.mockServerPlayer(helper, new Vec3(1, 2, 1));
    EasyNPC<?> easyNPC = GameTestHelpers.mockEasyNPC(helper, npcEntityType, new Vec3(2, 2, 2));

    if (serverPlayer.hasContainerOpen()) {
      serverPlayer.closeContainer();
    }

    UUID menuId = mockOpenConfigurationScreen(serverPlayer, configurationType, easyNPC, menuType);
    GameTestHelpers.assertNotNull(helper, "Menu ID is null!", menuId);

    GameTestHelpers.assertTrue(
        helper,
        "Configuration Screen " + menuType + " is not open!",
        serverPlayer.containerMenu instanceof ConfigurationMenu);
    GameTestHelpers.assertEquals(
        helper,
        "Wrong Configuration type! Expected: "
            + menuType
            + " but got: "
            + serverPlayer.containerMenu.getType(),
        menuType,
        serverPlayer.containerMenu.getType());

    helper.succeed();
  }

  public static void testIntervalActionScreenReceivesExistingActions(
      GameTestHelper helper, EntityType<? extends PathfinderMob> npcEntityType) {
    ServerPlayer serverPlayer = GameTestHelpers.mockServerPlayer(helper, new Vec3(1, 2, 1));
    EasyNPC<?> easyNPC = GameTestHelpers.mockEasyNPC(helper, npcEntityType, new Vec3(2, 2, 2));
    ActionDataSet actionDataSet = new ActionDataSet();
    actionDataSet.add(new ActionDataEntry(ActionDataType.COMMAND, "/say interval"));
    easyNPC
        .getEasyNPCActionEventData()
        .getActionEventSet()
        .setActionEvent(ActionEventType.ON_INTERVAL_NORMAL, actionDataSet);

    ScreenData screenData =
        ConfigurationMenuHandler.getScreenData(
            ConfigurationType.INTERVAL_ACTION, easyNPC, serverPlayer, 0);

    GameTestHelpers.assertTrue(
        helper,
        "Interval action screen data is missing the existing actions!",
        AdditionalScreenData.getActionEventSet(screenData.additionalData())
            .hasActionEvent(ActionEventType.ON_INTERVAL_NORMAL));
    helper.succeed();
  }
}
