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

package de.markusbordihn.easynpc.configui.client.screen.editor.action;

import de.markusbordihn.easynpc.client.screen.components.Text;
import de.markusbordihn.easynpc.configui.Constants;
import de.markusbordihn.easynpc.configui.client.screen.components.ConditionButton;
import de.markusbordihn.easynpc.configui.client.screen.components.UpDownButton;
import de.markusbordihn.easynpc.configui.client.screen.editor.DataListColumns;
import de.markusbordihn.easynpc.configui.client.screen.editor.DataListEntry;
import de.markusbordihn.easynpc.data.action.ActionDataEntry;
import de.markusbordihn.easynpc.data.action.ActionDataType;
import de.markusbordihn.easynpc.data.scoreboard.ScoreboardOperation;
import de.markusbordihn.easynpc.network.components.TextComponent;
import java.util.function.Consumer;
import net.minecraft.client.Minecraft;
import net.minecraft.client.gui.GuiGraphicsExtractor;
import net.minecraft.client.input.MouseButtonEvent;
import net.minecraft.network.chat.Component;

public class ActionDataListEntry extends DataListEntry<ActionDataListEntry> {

  public static final DataListColumns COLUMNS = new DataListColumns(0, 22, 130, 230);

  private static final int VALUE_MAX_LENGTH = 16;

  private final ActionDataEntry actionDataEntry;
  private final ActionDataType actionDataType;
  private final int actionDataEntriesSize;
  private final UpDownButton upAndDownButton;

  public ActionDataListEntry(
      Minecraft minecraft,
      ActionDataEntry actionDataEntry,
      int actionDataEntriesSize,
      int leftPos,
      int topPos,
      Consumer<ActionDataEntry> onUp,
      Consumer<ActionDataEntry> onDown,
      Consumer<ActionDataEntry> onEdit,
      Consumer<ActionDataEntry> onDelete) {
    super(
        minecraft,
        COLUMNS,
        leftPos,
        topPos,
        leftPos + COLUMNS.optionsLeft() + OPTIONS_BUTTON_OFFSET + BUTTON_SIZE + BUTTON_SPACING,
        () -> onEdit.accept(actionDataEntry),
        () -> onDelete.accept(actionDataEntry));
    this.actionDataEntry = actionDataEntry;
    this.actionDataType = actionDataEntry.actionDataType();
    this.actionDataEntriesSize = actionDataEntriesSize;
    this.upAndDownButton =
        new UpDownButton(
            leftPos + COLUMNS.optionsLeft() + OPTIONS_BUTTON_OFFSET,
            topPos,
            BUTTON_SIZE,
            BUTTON_SIZE,
            button -> onUp.accept(actionDataEntry),
            button -> onDown.accept(actionDataEntry));
  }

  @Override
  public Component getNarration() {
    return TextComponent.getText(this.actionDataType.name() + ":" + this.getValuePreview());
  }

  @Override
  public boolean mouseClicked(MouseButtonEvent mouseButtonEvent, boolean doubleClick) {
    this.upAndDownButton.mouseClicked(mouseButtonEvent, doubleClick);
    return super.mouseClicked(mouseButtonEvent, doubleClick);
  }

  @Override
  protected String getTypeTranslationKey() {
    return this.actionDataType.getId();
  }

  @Override
  protected void renderButtons(
      GuiGraphicsExtractor guiGraphics,
      int entryId,
      int top,
      int mouseX,
      int mouseY,
      float partialTicks) {
    this.upAndDownButton.setY(top);
    this.upAndDownButton.extractRenderState(guiGraphics, mouseX, mouseY, partialTicks);
    this.upAndDownButton.enableUpButton(entryId > 0);
    this.upAndDownButton.enableDownButton(entryId < this.actionDataEntriesSize - 1);

    super.renderButtons(guiGraphics, entryId, top, mouseX, mouseY, partialTicks);

    if (this.actionDataEntry.conditionDataSet() != null
        && this.actionDataEntry.conditionDataSet().hasConditionData()) {
      ConditionButton.renderIndicator(
          guiGraphics,
          this.deleteButton.getX() + this.deleteButton.getWidth() + BUTTON_SPACING,
          top + 3);
    }
  }

  @Override
  protected void renderValuePreview(
      GuiGraphicsExtractor guiGraphics, int valueLeft, int valueTop, int mouseX, int mouseY) {
    switch (this.actionDataType) {
      case COMMAND,
              OPEN_NAMED_DIALOG,
              OPEN_NAMED_DIALOG_CONDITIONAL,
              MESSAGE,
              CUSTOM,
              SET_POSE,
              SET_SKIN,
              PLAY_ANIMATION,
              SOUND,
              WAIT,
              INTERACT_BLOCK ->
          Text.drawLimitedHoverString(
              guiGraphics,
              this.font,
              this.actionDataType == ActionDataType.INTERACT_BLOCK
                  ? this.actionDataEntry.blockPos().toString()
                  : this.getValuePreview(),
              valueLeft,
              valueTop,
              Constants.FONT_COLOR_BLACK,
              VALUE_MAX_LENGTH,
              mouseX,
              mouseY);
      case SCOREBOARD ->
          Text.drawConfigString(
              guiGraphics,
              this.font,
              ScoreboardOperation.fromCommand(this.actionDataEntry.command()).getTranslationKey(),
              valueLeft,
              valueTop,
              Constants.FONT_COLOR_BLACK);
      default -> {}
    }
  }

  private String getValuePreview() {
    if (this.actionDataType == ActionDataType.MESSAGE
        && this.actionDataEntry.messageActionData().hasTexts()) {
      return this.actionDataEntry.messageActionData().texts().get(0);
    }

    if (this.actionDataType == ActionDataType.SET_POSE) {
      return this.actionDataEntry.poseId();
    }

    if (this.actionDataType == ActionDataType.PLAY_ANIMATION) {
      return this.actionDataEntry.modelAnimationActionData().animationName();
    }

    if (this.actionDataType == ActionDataType.SOUND) {
      return this.actionDataEntry.soundActionData().soundId();
    }

    return this.actionDataEntry.command();
  }
}
