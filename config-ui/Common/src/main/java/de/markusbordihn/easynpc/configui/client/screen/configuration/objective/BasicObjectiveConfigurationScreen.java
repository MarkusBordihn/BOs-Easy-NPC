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

package de.markusbordihn.easynpc.configui.client.screen.configuration.objective;

import de.markusbordihn.easynpc.configui.menu.configuration.ConfigurationMenu;
import de.markusbordihn.easynpc.data.objective.ObjectiveType;
import net.minecraft.network.chat.Component;
import net.minecraft.world.entity.player.Inventory;

public class BasicObjectiveConfigurationScreen<T extends ConfigurationMenu>
    extends ObjectiveConfigurationScreen<T> {

  public BasicObjectiveConfigurationScreen(T menu, Inventory inventory, Component component) {
    super(menu, inventory, component);
  }

  @Override
  public void init() {
    super.init();

    this.basicObjectiveButton.active = false;

    int firstColumn = this.contentLeftPos + 5;
    int secondColumn = this.contentLeftPos + 145;

    int rowTop = this.contentTopPos + 5;
    this.addObjectiveCheckbox(firstColumn, rowTop, ObjectiveType.RANDOM_STROLL, 0.8D);

    rowTop += SPACE_BETWEEN_ENTRIES;
    this.addObjectiveCheckbox(firstColumn, rowTop, ObjectiveType.WATER_AVOIDING_RANDOM_STROLL);

    rowTop += SPACE_BETWEEN_ENTRIES;
    this.addObjectiveCheckbox(firstColumn, rowTop, ObjectiveType.MOVE_THROUGH_VILLAGE);

    rowTop += SPACE_BETWEEN_ENTRIES;
    this.addObjectiveCheckbox(firstColumn, rowTop, ObjectiveType.MOVE_BACK_TO_VILLAGE);
    this.addObjectiveCheckbox(secondColumn, rowTop, ObjectiveType.MOVE_BACK_TO_HOME);

    rowTop += SPACE_BETWEEN_ENTRIES;
    this.addObjectiveCheckbox(firstColumn, rowTop, ObjectiveType.RANDOM_STROLL_IN_VILLAGE);
    this.addObjectiveCheckbox(secondColumn, rowTop, ObjectiveType.RANDOM_STROLL_AROUND_HOME);

    rowTop += SPACE_BETWEEN_ENTRIES;
    this.addObjectiveCheckbox(firstColumn, rowTop, ObjectiveType.RANDOM_SWIMMING);

    rowTop += SPACE_BETWEEN_ENTRIES;
    this.addObjectiveCheckbox(firstColumn, rowTop, ObjectiveType.PANIC, 1.0D);

    rowTop += SPACE_BETWEEN_ENTRIES;
    this.addObjectiveCheckbox(firstColumn, rowTop, ObjectiveType.AVOID_SUN, 0.8D);
  }
}
