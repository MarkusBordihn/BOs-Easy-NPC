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

package de.markusbordihn.easynpc.configui;

import cpw.mods.modlauncher.Launcher;
import cpw.mods.modlauncher.api.IEnvironment;
import de.markusbordihn.easynpc.configui.client.screen.ClientScreens;
import de.markusbordihn.easynpc.configui.commands.manager.CommandManager;
import de.markusbordihn.easynpc.configui.item.ModItems;
import de.markusbordihn.easynpc.configui.menu.MenuHandler;
import de.markusbordihn.easynpc.configui.menu.MenuManager;
import de.markusbordihn.easynpc.configui.menu.ModMenuTypes;
import de.markusbordihn.easynpc.configui.network.ClientNetworkMessageHandler;
import de.markusbordihn.easynpc.configui.network.NetworkHandlerManager;
import de.markusbordihn.easynpc.configui.network.NetworkMessageHandlerManager;
import de.markusbordihn.easynpc.configui.tabs.ModTabs;
import de.markusbordihn.easynpc.debug.DebugManager;
import de.markusbordihn.easynpc.network.NetworkHandler;
import de.markusbordihn.easynpc.network.NetworkHandlerManagerType;
import java.util.Optional;
import net.minecraft.server.level.ServerPlayer;
import net.minecraftforge.api.distmarker.Dist;
import net.minecraftforge.event.BuildCreativeModeTabContentsEvent;
import net.minecraftforge.event.RegisterCommandsEvent;
import net.minecraftforge.event.entity.player.PlayerEvent;
import net.minecraftforge.eventbus.api.bus.BusGroup;
import net.minecraftforge.fml.common.Mod;
import net.minecraftforge.fml.event.lifecycle.FMLCommonSetupEvent;
import net.minecraftforge.fml.javafmlmod.FMLJavaModLoadingContext;
import net.minecraftforge.fml.loading.FMLEnvironment;
import net.minecraftforge.fml.loading.FMLPaths;
import org.apache.logging.log4j.LogManager;
import org.apache.logging.log4j.Logger;

@Mod(Constants.MOD_ID)
public class ConfigUIMain {

  private static final Logger log = LogManager.getLogger(Constants.LOG_NAME);

  public ConfigUIMain(FMLJavaModLoadingContext context) {
    final BusGroup modBusGroup = context.getModBusGroup();

    log.info("Initializing {} (Forge) ...", Constants.MOD_NAME);

    log.info("{} Debug Manager ...", Constants.LOG_REGISTER_PREFIX);
    Optional<String> version =
        Launcher.INSTANCE.environment().getProperty(IEnvironment.Keys.VERSION.get());
    if (version.isPresent() && "MOD_DEV".equals(version.get())) {
      DebugManager.setDevelopmentEnvironment(true);
    }
    DebugManager.checkForDebugLogging(Constants.LOG_NAME);

    log.info("{} Constants ...", Constants.LOG_REGISTER_PREFIX);
    Constants.GAME_DIR = FMLPaths.GAMEDIR.get();
    Constants.CONFIG_DIR = FMLPaths.CONFIGDIR.get();

    log.info("{} Items ...", Constants.LOG_REGISTER_PREFIX);
    ModItems.ITEMS.register(modBusGroup);

    log.info("{} Menu Types ...", Constants.LOG_REGISTER_PREFIX);
    ModMenuTypes.MENU_TYPES.register(modBusGroup);

    if (FMLEnvironment.dist == Dist.CLIENT) {
      ClientScreens.registerScreens(modBusGroup);
    }

    log.info("{} Menu Handler ...", Constants.LOG_REGISTER_PREFIX);
    MenuManager.registerMenuHandler(new MenuHandler());
    PlayerEvent.PlayerLoggedOutEvent.BUS.addListener(
        (final PlayerEvent.PlayerLoggedOutEvent event) -> {
          if (event.getEntity() instanceof ServerPlayer serverPlayer) {
            MenuManager.cleanupPlayerMenus(serverPlayer);
          }
        });

    log.info("{} Network Handler ...", Constants.LOG_REGISTER_PREFIX);
    NetworkMessageHandlerManager.registerClientHandler(new ClientNetworkMessageHandler());

    FMLCommonSetupEvent.getBus(modBusGroup).addListener(this::commonSetup);

    RegisterCommandsEvent.BUS.addListener(this::registerCommands);

    log.info("{} Creative Mode Tabs ...", Constants.LOG_REGISTER_PREFIX);
    BuildCreativeModeTabContentsEvent.BUS.addListener(this::onBuildCreativeModeTabContentsEvent);
  }

  private void onBuildCreativeModeTabContentsEvent(final BuildCreativeModeTabContentsEvent event) {
    ModTabs.handleCreativeModeTabRegister(event);
  }

  private void commonSetup(final FMLCommonSetupEvent event) {
    event.enqueueWork(() -> {
      NetworkHandlerManager.registerHandler(
          new NetworkHandler(
              Constants.MOD_ID,
              NetworkHandlerManager::isClientNetworkHandler,
              NetworkHandlerManager::isServerNetworkHandler));
      NetworkHandlerManager.registerNetworkMessages(NetworkHandlerManagerType.BOTH);
    });
  }

  private void registerCommands(final RegisterCommandsEvent event) {
    CommandManager.registerCommands(event.getDispatcher());
  }
}
