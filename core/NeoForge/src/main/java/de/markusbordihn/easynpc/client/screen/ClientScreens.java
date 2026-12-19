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

package de.markusbordihn.easynpc.client.screen;

import de.markusbordihn.easynpc.Constants;
import de.markusbordihn.easynpc.client.screen.dialog.DialogScreenWrapper;
import de.markusbordihn.easynpc.client.screen.inventory.NPCInventoryScreen;
import de.markusbordihn.easynpc.menu.ModMenuTypes;
import net.minecraft.client.core.registries.ClientRegistries;
import net.minecraft.client.gui.screens.MenuScreens;
import net.minecraft.client.gui.screens.Screen;
import net.minecraft.client.gui.screens.inventory.MenuAccess;
import net.minecraft.world.inventory.AbstractContainerMenu;
import net.minecraft.world.inventory.MenuType;
import net.neoforged.bus.api.IEventBus;
import net.neoforged.neoforge.registries.DeferredHolder;
import net.neoforged.neoforge.registries.DeferredRegister;
import org.apache.logging.log4j.LogManager;
import org.apache.logging.log4j.Logger;

public class ClientScreens {

  protected static final Logger log = LogManager.getLogger(Constants.LOG_NAME);
  private static final DeferredRegister<MenuScreens.ScreenConstructor<?, ?>> MENU_SCREENS =
      DeferredRegister.create(ClientRegistries.MENU_SCREEN, Constants.MOD_ID);

  protected ClientScreens() {}

  public static void registerScreens(IEventBus modEventBus) {
    log.info("{} Client Screens ...", Constants.LOG_REGISTER_PREFIX);

    register(ModMenuTypes.DIALOG_MENU, DialogScreenWrapper::new);
    register(ModMenuTypes.NPC_INVENTORY_MENU, NPCInventoryScreen::new);
    MENU_SCREENS.register(modEventBus);
  }

  private static <M extends AbstractContainerMenu, U extends Screen & MenuAccess<M>> void register(
      DeferredHolder<MenuType<?>, ? extends MenuType<? extends M>> menuType,
      MenuScreens.ScreenConstructor<M, U> screenConstructor) {
    MENU_SCREENS.register(menuType.getId().getPath(), () -> screenConstructor);
  }
}
