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

package de.markusbordihn.easynpc.configui.client.screen.editor.condition;

import de.markusbordihn.easynpc.client.screen.components.Text;
import de.markusbordihn.easynpc.configui.Constants;
import de.markusbordihn.easynpc.configui.client.screen.editor.DataListColumns;
import de.markusbordihn.easynpc.configui.client.screen.editor.DataListEntry;
import de.markusbordihn.easynpc.data.condition.ConditionDataEntry;
import de.markusbordihn.easynpc.data.condition.ConditionOperationType;
import de.markusbordihn.easynpc.data.condition.ConditionType;
import de.markusbordihn.easynpc.data.condition.HandItemType;
import de.markusbordihn.easynpc.network.components.TextComponent;
import java.util.function.Consumer;
import net.minecraft.client.Minecraft;
import net.minecraft.client.gui.GuiGraphicsExtractor;
import net.minecraft.network.chat.Component;

public class ConditionDataListEntry extends DataListEntry<ConditionDataListEntry> {

  public static final DataListColumns COLUMNS = new DataListColumns(0, 22, 110, 250);

  private static final int VALUE_MAX_LENGTH = 21;

  private final ConditionDataEntry conditionDataEntry;
  private final ConditionType conditionType;

  public ConditionDataListEntry(
      Minecraft minecraft,
      ConditionDataEntry conditionDataEntry,
      int leftPos,
      int topPos,
      Consumer<ConditionDataEntry> onEdit,
      Consumer<ConditionDataEntry> onDelete) {
    super(
        minecraft,
        COLUMNS,
        leftPos,
        topPos,
        leftPos + COLUMNS.optionsLeft() + OPTIONS_BUTTON_OFFSET,
        () -> onEdit.accept(conditionDataEntry),
        () -> onDelete.accept(conditionDataEntry));
    this.conditionDataEntry = conditionDataEntry;
    this.conditionType = conditionDataEntry.conditionType();
  }

  @Override
  public Component getNarration() {
    return TextComponent.getText(this.conditionType.name() + ":" + this.conditionDataEntry.name());
  }

  @Override
  protected String getTypeTranslationKey() {
    return "conditionType." + this.conditionType.name().toLowerCase();
  }

  @Override
  protected void renderValuePreview(
      GuiGraphicsExtractor guiGraphics, int valueLeft, int valueTop, int mouseX, int mouseY) {
    String fullValue =
        switch (this.conditionType) {
          case SCOREBOARD ->
              this.conditionDataEntry.name()
                  + " "
                  + this.conditionDataEntry.operationType().getSymbol()
                  + " "
                  + this.conditionDataEntry.value();
          case EXECUTION_LIMIT -> this.buildExecutionLimitPreview(this.conditionDataEntry);
          case HAS_ITEM_IN_HAND, HAS_ITEM_IN_INVENTORY ->
              this.buildItemPreview(this.conditionDataEntry);
          case ADVANCEMENT, PLAYER_TAG, TEAM, GAMEMODE -> this.conditionDataEntry.name();
          case EXPERIENCE_LEVEL, PLAYER_HEALTH, NPC_HEALTH, TIME_OF_DAY ->
              this.conditionDataEntry.operationType().getSymbol()
                  + " "
                  + this.conditionDataEntry.value();
          case PLAYER_IDLE ->
              this.conditionDataEntry.operationType().getSymbol()
                  + " "
                  + this.conditionDataEntry.value()
                  + "s";
          case WEATHER ->
              this.conditionDataEntry.subType() != null
                  ? ((Enum<?>) this.conditionDataEntry.subType()).name()
                  : "-";
          case RELATIONSHIP -> this.buildRelationshipPreview(this.conditionDataEntry);
          case ENTITY_HEALTH ->
              this.conditionDataEntry.operationType().getSymbol()
                  + " "
                  + this.conditionDataEntry.value()
                  + " ("
                  + this.conditionDataEntry.name()
                  + ")";
          default -> "-";
        };
    Text.drawLimitedHoverString(
        guiGraphics,
        this.font,
        fullValue,
        valueLeft,
        valueTop,
        Constants.FONT_COLOR_BLACK,
        VALUE_MAX_LENGTH,
        mouseX,
        mouseY);
  }

  private String buildExecutionLimitPreview(ConditionDataEntry conditionDataEntry) {
    if (conditionDataEntry.subType() == null) {
      return String.valueOf(conditionDataEntry.value());
    }

    return conditionDataEntry.value()
        + " ("
        + ((Enum<?>) conditionDataEntry.subType()).name()
        + ")";
  }

  private String buildRelationshipPreview(ConditionDataEntry conditionDataEntry) {
    if (conditionDataEntry.subType() == null) {
      return "-";
    }

    String relationshipName = ((Enum<?>) conditionDataEntry.subType()).name();
    if (!conditionDataEntry.hasName()) {
      return relationshipName;
    }

    return relationshipName + " (" + conditionDataEntry.name() + ")";
  }

  private String buildItemPreview(ConditionDataEntry conditionDataEntry) {
    String prefix =
        conditionDataEntry.operationType() == ConditionOperationType.NOT_EQUALS ? "NOT " : "";
    String quantity = conditionDataEntry.value() > 1 ? conditionDataEntry.value() + " x " : "";
    String suffix = "";
    if (conditionDataEntry.subType() instanceof HandItemType handItemType) {
      suffix =
          switch (handItemType) {
            case MAIN_HAND -> " [M]";
            case OFF_HAND -> " [O]";
            default -> "";
          };
    }
    return prefix + quantity + conditionDataEntry.name() + suffix;
  }
}
