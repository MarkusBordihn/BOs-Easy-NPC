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

import de.markusbordihn.easynpc.configui.client.screen.components.Checkbox;
import de.markusbordihn.easynpc.configui.menu.configuration.ConfigurationMenu;
import de.markusbordihn.easynpc.data.objective.ObjectiveDataEntry;
import de.markusbordihn.easynpc.data.objective.ObjectiveType;
import net.minecraft.network.chat.Component;
import net.minecraft.world.entity.player.Inventory;

public class FollowObjectiveConfigurationScreen<T extends ConfigurationMenu>
    extends ObjectiveConfigurationScreen<T> {

  public FollowObjectiveConfigurationScreen(T menu, Inventory inventory, Component component) {
    super(menu, inventory, component);
  }

  @Override
  public void init() {
    super.init();

    this.followObjectiveButton.active = false;

    int objectiveEntriesTop = this.contentTopPos + 5;
    int objectiveEntriesLeft = this.contentLeftPos + 5;

    String ownerName = this.getOwnerName();
    boolean hasFollowOwnerObjective =
        this.objectiveDataSet.hasObjective(ObjectiveType.FOLLOW_OWNER);
    if (!ownerName.isEmpty() || hasFollowOwnerObjective) {
      this.addRenderableWidget(
          new Checkbox(
              objectiveEntriesLeft,
              objectiveEntriesTop,
              ObjectiveType.FOLLOW_OWNER.getObjectiveName(),
              ownerName.isEmpty() ? "-" : ownerName,
              hasFollowOwnerObjective,
              checkbox ->
                  this.sendOwnerObjectiveChange(ObjectiveType.FOLLOW_OWNER, checkbox.selected())));
      objectiveEntriesTop += SPACE_BETWEEN_ENTRIES;
    }

    new ObjectiveTargetRow(
        objectiveEntriesTop,
        ObjectiveType.FOLLOW_PLAYER,
        TARGET_NAME_MAX_LENGTH,
        ObjectiveDataEntry::getTargetPlayerName,
        ObjectiveDataEntry::setTargetPlayerName);

    objectiveEntriesTop += SPACE_BETWEEN_ENTRIES;
    new ObjectiveTargetRow(
        objectiveEntriesTop,
        ObjectiveType.FOLLOW_ENTITY_BY_UUID,
        TARGET_UUID_MAX_LENGTH,
        ObjectiveConfigurationScreen::getTargetEntityUUID,
        this::setTargetEntityUUID);

    objectiveEntriesTop += SPACE_BETWEEN_ENTRIES;
    new ObjectiveTargetRow(
        objectiveEntriesTop,
        ObjectiveType.FOLLOW_ITEM,
        TARGET_NAME_MAX_LENGTH,
        ObjectiveDataEntry::getTargetItemTag,
        ObjectiveDataEntry::setTargetItemTag);

    objectiveEntriesTop += SPACE_BETWEEN_ENTRIES;
    this.addObjectiveCheckbox(
        objectiveEntriesLeft, objectiveEntriesTop, ObjectiveType.FOLLOW_NEAREST_PLAYER);
  }
}
