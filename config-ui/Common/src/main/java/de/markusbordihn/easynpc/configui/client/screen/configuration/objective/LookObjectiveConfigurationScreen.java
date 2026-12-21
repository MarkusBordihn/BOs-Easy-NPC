/*
 * Copyright 2023 Markus Bordihn
 *
 * Permission is hereby granted, free of charge, to any person obtaining a copy of this software and
 * associated documentation files (the "Software"), to deal in the Software without restriction,
 * including without limitation the rights to use, copy, modify, merge, publish, distribute,
 * sublicense, and/or sell copies of the Software, and to permit persons to whom the Software is
 * furnished to do so, subject to the looking conditions:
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

public class LookObjectiveConfigurationScreen<T extends ConfigurationMenu>
    extends ObjectiveConfigurationScreen<T> {

  public LookObjectiveConfigurationScreen(T menu, Inventory inventory, Component component) {
    super(menu, inventory, component);
  }

  @Override
  public void init() {
    super.init();

    this.lookObjectiveButton.active = false;

    int objectiveEntriesTop = this.contentTopPos + 5;
    int objectiveEntriesLeft = this.contentLeftPos + 5;

    this.addObjectiveCheckbox(
        objectiveEntriesLeft, objectiveEntriesTop, ObjectiveType.LOOK_AT_RESET);

    objectiveEntriesTop += SPACE_BETWEEN_ENTRIES;
    this.addObjectiveCheckbox(
        objectiveEntriesLeft, objectiveEntriesTop, ObjectiveType.LOOK_RANDOM_AROUND);

    boolean hasLookAtOwnerObjective =
        this.objectiveDataSet.hasObjective(ObjectiveType.LOOK_AT_OWNER);
    if (!this.getOwnerName().isEmpty() || hasLookAtOwnerObjective) {
      objectiveEntriesTop += SPACE_BETWEEN_ENTRIES;
      this.addRenderableWidget(
          new Checkbox(
              objectiveEntriesLeft,
              objectiveEntriesTop,
              ObjectiveType.LOOK_AT_OWNER.getObjectiveName(),
              hasLookAtOwnerObjective,
              checkbox ->
                  this.sendOwnerObjectiveChange(ObjectiveType.LOOK_AT_OWNER, checkbox.selected())));
    }

    objectiveEntriesTop += SPACE_BETWEEN_ENTRIES;
    this.addObjectiveCheckbox(
        objectiveEntriesLeft, objectiveEntriesTop, ObjectiveType.LOOK_AT_PLAYER);

    objectiveEntriesTop += SPACE_BETWEEN_ENTRIES;
    this.addObjectiveCheckbox(objectiveEntriesLeft, objectiveEntriesTop, ObjectiveType.LOOK_AT_MOB);

    objectiveEntriesTop += SPACE_BETWEEN_ENTRIES;
    this.addObjectiveCheckbox(
        objectiveEntriesLeft, objectiveEntriesTop, ObjectiveType.LOOK_AT_ANIMAL);

    objectiveEntriesTop += SPACE_BETWEEN_ENTRIES;
    new LookAtEntityRow(objectiveEntriesTop);

    objectiveEntriesTop += SPACE_BETWEEN_ENTRIES;
    new ObjectiveTargetRow(
        objectiveEntriesTop,
        ObjectiveType.LOOK_AT_ITEM,
        TARGET_NAME_MAX_LENGTH,
        ObjectiveDataEntry::getTargetItemTag,
        ObjectiveDataEntry::setTargetItemTag);
  }

  private class LookAtEntityRow extends ObjectiveTargetRow {

    private LookAtEntityRow(int top) {
      super(
          top,
          ObjectiveType.LOOK_AT_ENTITY_BY_UUID,
          TARGET_UUID_MAX_LENGTH,
          ObjectiveConfigurationScreen::getTargetEntityUUID,
          LookObjectiveConfigurationScreen.this::setTargetEntityUUID);
    }

    @Override
    protected boolean isSaveEnabled() {
      return this.checkbox.selected();
    }

    @Override
    protected void onTargetValueChanged(String targetValue) {
      this.saveButton.active = !targetValue.isEmpty();
    }
  }
}
