package de.markusbordihn.easynpc.configui.client.screen.editor.action.entry;

import de.markusbordihn.easynpc.client.screen.components.TextField;
import de.markusbordihn.easynpc.configui.client.screen.editor.action.ActionDataEntryEditorContainerScreen;
import de.markusbordihn.easynpc.data.action.ActionDataEntry;
import de.markusbordihn.easynpc.data.action.ActionDataSet;
import de.markusbordihn.easynpc.data.action.ActionDataType;
import de.markusbordihn.easynpc.utils.ValueUtils;
import net.minecraft.client.gui.Font;
import net.minecraft.client.gui.GuiGraphicsExtractor;

public class ActionEntryWidget {

  public static final int ROW_WIDTH = 311;

  protected final ActionDataEntry actionDataEntry;
  protected final ActionDataSet actionDataSet;
  protected final ActionDataEntryEditorContainerScreen<?> screen;
  protected final Font font;

  public ActionEntryWidget(
      ActionDataEntry actionDataEntry,
      ActionDataSet actionDataSet,
      ActionDataEntryEditorContainerScreen<?> screen) {
    this.actionDataEntry = actionDataEntry;
    this.actionDataSet = actionDataSet;
    this.screen = screen;
    this.font = screen.getFont();
  }

  protected boolean hasActionData(ActionDataType actionDataType) {
    return this.actionDataEntry != null && this.actionDataEntry.actionDataType() == actionDataType;
  }

  protected static boolean isCoordinate(TextField textField) {
    String value = textField.getValue();
    return !value.isEmpty() && ValueUtils.isNumericValue(value);
  }

  public void init(int editorLeft, int editorTop) {}

  public void render(GuiGraphicsExtractor guiGraphics, int editorLeft, int editorTop) {}

  public ActionDataEntry getActionDataEntry() {
    return this.actionDataEntry;
  }

  public boolean hasChanged() {
    return false;
  }

  public boolean isValid() {
    return true;
  }
}
