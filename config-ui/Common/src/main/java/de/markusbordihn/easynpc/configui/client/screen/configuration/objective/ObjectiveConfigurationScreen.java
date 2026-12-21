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

import de.markusbordihn.easynpc.client.screen.components.TextField;
import de.markusbordihn.easynpc.configui.client.screen.components.Checkbox;
import de.markusbordihn.easynpc.configui.client.screen.components.SaveButton;
import de.markusbordihn.easynpc.configui.client.screen.configuration.ConfigurationScreen;
import de.markusbordihn.easynpc.configui.menu.configuration.ConfigurationMenu;
import de.markusbordihn.easynpc.configui.network.NetworkMessageHandlerManager;
import de.markusbordihn.easynpc.data.configuration.ConfigurationType;
import de.markusbordihn.easynpc.data.objective.ObjectiveDataEntry;
import de.markusbordihn.easynpc.data.objective.ObjectiveDataSet;
import de.markusbordihn.easynpc.data.objective.ObjectiveType;
import java.util.UUID;
import java.util.function.BiConsumer;
import java.util.function.Function;
import net.minecraft.client.gui.components.Button;
import net.minecraft.network.chat.Component;
import net.minecraft.world.entity.player.Inventory;

public class ObjectiveConfigurationScreen<T extends ConfigurationMenu>
    extends ConfigurationScreen<T> {

  protected static final int SPACE_BETWEEN_ENTRIES = 20;
  protected static final int TARGET_NAME_MAX_LENGTH = 32;
  protected static final int TARGET_UUID_MAX_LENGTH = 36;
  protected final ObjectiveDataSet objectiveDataSet;
  protected Button basicObjectiveButton;
  protected Button followObjectiveButton;
  protected Button attackObjectiveButton;
  protected Button targetObjectiveButton;
  protected Button fleeObjectiveButton;
  protected Button lookObjectiveButton;

  public ObjectiveConfigurationScreen(T menu, Inventory inventory, Component component) {
    super(menu, inventory, component);
    this.objectiveDataSet = this.getObjectiveDataSet();
  }

  protected static String getTargetEntityUUID(ObjectiveDataEntry objectiveDataEntry) {
    return objectiveDataEntry.getTargetEntityUUID() != null
        ? objectiveDataEntry.getTargetEntityUUID().toString()
        : "";
  }

  protected void setTargetEntityUUID(ObjectiveDataEntry objectiveDataEntry, String value) {
    try {
      objectiveDataEntry.setTargetEntityUUID(value.isEmpty() ? null : UUID.fromString(value));
    } catch (IllegalArgumentException e) {
      log.error("Unable to parse UUID {} for {}", value, this.getEasyNPCUUID());
    }
  }

  protected Checkbox addObjectiveCheckbox(int left, int top, ObjectiveType objectiveType) {
    return this.addObjectiveCheckbox(left, top, objectiveType, 0.6D);
  }

  protected Checkbox addObjectiveCheckbox(
      int left, int top, ObjectiveType objectiveType, double speedModifier) {
    return this.addRenderableWidget(
        new Checkbox(
            left,
            top,
            objectiveType.getObjectiveName(),
            this.objectiveDataSet.hasObjective(objectiveType),
            checkbox -> {
              ObjectiveDataEntry objectiveDataEntry =
                  this.objectiveDataSet.getOrCreateObjective(objectiveType);
              objectiveDataEntry.setSpeedModifier(speedModifier);
              this.sendObjectiveChange(objectiveDataEntry, checkbox.selected());
            }));
  }

  protected void sendOwnerObjectiveChange(ObjectiveType objectiveType, boolean enabled) {
    ObjectiveDataEntry objectiveDataEntry = new ObjectiveDataEntry(objectiveType);
    objectiveDataEntry.setTargetOwnerUUID(this.getOwnerData().getOwnerUUID());
    this.sendObjectiveChange(objectiveDataEntry, enabled);
  }

  protected void sendObjectiveChange(ObjectiveDataEntry objectiveDataEntry, boolean enabled) {
    if (enabled) {
      NetworkMessageHandlerManager.getServerHandler()
          .addOrUpdateObjective(this.getEasyNPCUUID(), objectiveDataEntry);
    } else {
      NetworkMessageHandlerManager.getServerHandler()
          .removeObjective(this.getEasyNPCUUID(), objectiveDataEntry);
    }
  }

  @Override
  public void init() {
    super.init();

    this.basicObjectiveButton = this.addTabButton(50, "basic", ConfigurationType.BASIC_OBJECTIVE);
    this.followObjectiveButton =
        this.addTabButton(50, "follow", ConfigurationType.FOLLOW_OBJECTIVE);
    this.attackObjectiveButton =
        this.addTabButton(50, "attack", ConfigurationType.ATTACK_OBJECTIVE);
    this.targetObjectiveButton =
        this.addTabButton(50, "target", ConfigurationType.TARGET_OBJECTIVE);
    this.fleeObjectiveButton = this.addTabButton(50, "flee", ConfigurationType.FLEE_OBJECTIVE);
    this.lookObjectiveButton = this.addTabButton(50, "look", ConfigurationType.LOOK_OBJECTIVE);
  }

  protected class ObjectiveTargetRow {

    protected final Checkbox checkbox;
    protected final TextField targetField;
    protected final SaveButton saveButton;
    private final ObjectiveType objectiveType;
    private final BiConsumer<ObjectiveDataEntry, String> targetValueSetter;
    private String savedTargetValue;

    protected ObjectiveTargetRow(
        int top,
        ObjectiveType objectiveType,
        int targetMaxLength,
        Function<ObjectiveDataEntry, String> targetValueGetter,
        BiConsumer<ObjectiveDataEntry, String> targetValueSetter) {
      ObjectiveConfigurationScreen<T> screen = ObjectiveConfigurationScreen.this;
      boolean hasObjective = screen.objectiveDataSet.hasObjective(objectiveType);
      String targetValue =
          hasObjective
              ? targetValueGetter.apply(screen.objectiveDataSet.getObjective(objectiveType))
              : null;
      this.objectiveType = objectiveType;
      this.targetValueSetter = targetValueSetter;
      this.savedTargetValue = targetValue != null ? targetValue : "";

      this.checkbox =
          screen.addRenderableWidget(
              new Checkbox(
                  screen.contentLeftPos + 5,
                  top,
                  objectiveType.getObjectiveName(),
                  hasObjective,
                  changedCheckbox -> this.onCheckboxChanged(changedCheckbox.selected())));
      this.targetField =
          screen.addRenderableWidget(
              new TextField(screen.font, screen.contentLeftPos + 145, top, 140));
      this.targetField.setMaxLength(targetMaxLength);
      this.targetField.setEditable(hasObjective);
      this.targetField.setValue(this.savedTargetValue);
      this.saveButton =
          screen.addRenderableWidget(
              new SaveButton(
                  this.targetField.getX() + this.targetField.getWidth() + 5,
                  top - 1,
                  onPress -> this.saveTargetValue()));
      this.saveButton.active = false;
      this.targetField.setResponder(this::onTargetValueChanged);
    }

    protected boolean isSaveEnabled() {
      return this.checkbox.selected() && !this.targetField.getValue().equals(this.savedTargetValue);
    }

    protected void onTargetValueChanged(String targetValue) {
      this.saveButton.active = this.isSaveEnabled();
    }

    private void onCheckboxChanged(boolean selected) {
      this.targetField.setEditable(selected);
      this.saveButton.active = this.isSaveEnabled();
      if (!selected || !this.targetField.getValue().isEmpty()) {
        ObjectiveConfigurationScreen.this.sendObjectiveChange(
            this.createObjectiveDataEntry(), selected);
      }
    }

    private void saveTargetValue() {
      ObjectiveConfigurationScreen.this.sendObjectiveChange(this.createObjectiveDataEntry(), true);
      this.savedTargetValue = this.targetField.getValue();
      this.saveButton.active = this.isSaveEnabled();
    }

    private ObjectiveDataEntry createObjectiveDataEntry() {
      ObjectiveDataEntry objectiveDataEntry = new ObjectiveDataEntry(this.objectiveType);
      this.targetValueSetter.accept(objectiveDataEntry, this.targetField.getValue());
      return objectiveDataEntry;
    }
  }
}
