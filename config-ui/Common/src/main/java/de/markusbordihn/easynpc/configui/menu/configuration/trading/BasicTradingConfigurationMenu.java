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

package de.markusbordihn.easynpc.configui.menu.configuration.trading;

import de.markusbordihn.easynpc.configui.handler.TradingContainerHandler;
import de.markusbordihn.easynpc.data.trading.TradingSettings;
import de.markusbordihn.easynpc.entity.easynpc.data.TradingDataCapable;
import net.minecraft.nbt.CompoundTag;
import net.minecraft.world.Container;
import net.minecraft.world.SimpleContainer;
import net.minecraft.world.entity.player.Inventory;
import net.minecraft.world.inventory.MenuType;

public class BasicTradingConfigurationMenu extends TradingConfigurationMenu {

  public static final int TRADING_START_POSITION_X = 22;
  public static final int TRADING_START_POSITION_Y = 30;
  public static final int TRADING_START_POSITION_SECOND_ROW_X = TRADING_START_POSITION_X + 165;

  public BasicTradingConfigurationMenu(
      final MenuType<?> menuType, final int containerId, final Inventory playerInventory) {
    this(menuType, containerId, playerInventory, new CompoundTag());
  }

  public BasicTradingConfigurationMenu(
      final MenuType<?> menuType,
      int containerId,
      final Inventory playerInventory,
      final CompoundTag data) {
    this(
        menuType,
        containerId,
        playerInventory,
        new SimpleContainer(TradingSettings.BASIC_TRADING_OFFERS * SLOTS_PER_TRADING_OFFER),
        data);
  }

  public BasicTradingConfigurationMenu(
      final MenuType<?> menuType,
      final int windowId,
      final Inventory playerInventory,
      final Container tradingContainer,
      final CompoundTag data) {
    super(
        menuType,
        windowId,
        playerInventory,
        tradingContainer,
        TradingSettings.BASIC_TRADING_OFFERS,
        data);

    int slotPositionX = TRADING_START_POSITION_X;
    int slotPositionY = TRADING_START_POSITION_Y;
    for (int tradingOffer = 0;
        tradingOffer < TradingSettings.BASIC_TRADING_OFFERS;
        tradingOffer++) {
      if (tradingOffer == 6) {
        slotPositionX = TRADING_START_POSITION_SECOND_ROW_X;
        slotPositionY = TRADING_START_POSITION_Y;
      }

      this.addTradingOfferSlots(
          tradingOffer,
          slotPositionX,
          slotPositionX + TRADING_SLOT_SIZE * 2,
          slotPositionX + TRADING_SLOT_SIZE * 4 + 10,
          slotPositionY);
      slotPositionY += TRADING_SLOT_SIZE + 1;
    }

    this.addPlayerInventorySlots(playerInventory, 8, 156, 216);
  }

  @Override
  protected void saveTradingOffers(TradingDataCapable<?> tradingData) {
    TradingContainerHandler.setBasicTradingOffers(tradingData, this.tradingContainer);
  }
}
