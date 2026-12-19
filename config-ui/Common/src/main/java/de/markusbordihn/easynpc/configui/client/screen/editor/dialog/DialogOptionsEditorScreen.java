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

package de.markusbordihn.easynpc.configui.client.screen.editor.dialog;

import de.markusbordihn.easynpc.client.screen.components.RangeSliderButton;
import de.markusbordihn.easynpc.client.screen.components.SliderButton;
import de.markusbordihn.easynpc.client.screen.components.Text;
import de.markusbordihn.easynpc.client.screen.components.TextButton;
import de.markusbordihn.easynpc.configui.Constants;
import de.markusbordihn.easynpc.configui.client.screen.EditorScreen;
import de.markusbordihn.easynpc.configui.client.screen.components.CancelButton;
import de.markusbordihn.easynpc.configui.client.screen.components.Checkbox;
import de.markusbordihn.easynpc.configui.client.screen.components.DialogButton;
import de.markusbordihn.easynpc.configui.client.screen.components.LabelIcon;
import de.markusbordihn.easynpc.configui.client.screen.components.SaveButton;
import de.markusbordihn.easynpc.configui.client.screen.components.SelectBox;
import de.markusbordihn.easynpc.configui.client.screen.components.SelectOption;
import de.markusbordihn.easynpc.configui.menu.editor.EditorMenu;
import de.markusbordihn.easynpc.configui.network.NetworkMessageHandlerManager;
import de.markusbordihn.easynpc.data.dialog.DialogAvatarSide;
import de.markusbordihn.easynpc.data.dialog.DialogAvatarType;
import de.markusbordihn.easynpc.data.dialog.DialogButtonConditionMode;
import de.markusbordihn.easynpc.data.dialog.DialogDataEntry;
import de.markusbordihn.easynpc.data.dialog.DialogOptionsData;
import de.markusbordihn.easynpc.network.components.TextComponent;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Comparator;
import java.util.List;
import java.util.Locale;
import java.util.Objects;
import net.minecraft.client.Minecraft;
import net.minecraft.client.gui.GuiGraphicsExtractor;
import net.minecraft.client.gui.components.Button;
import net.minecraft.core.registries.BuiltInRegistries;
import net.minecraft.network.chat.Component;
import net.minecraft.resources.Identifier;
import net.minecraft.world.entity.player.Inventory;
import net.minecraft.world.item.Items;

public class DialogOptionsEditorScreen<T extends EditorMenu> extends EditorScreen<T> {

  private static final int SLIDER_WIDTH = 250;
  private static final int SLIDER_HEIGHT = 14;
  private static final int SELECT_BOX_HEIGHT = 16;
  private static final int LABEL_ICON_SPACE = 14;
  private static final int LABEL_ICON_SPRITE_X = 132;
  private static final int AVATAR_TYPE_ICON_SPRITE_Y = 0;
  private static final int AVATAR_SIDE_ICON_SPRITE_Y = 24;
  private static final int SEARCH_ICON_SPRITE_X = 93;
  private static final int SEARCH_ICON_SPRITE_Y = 30;
  private static final int HALF_SELECT_BOX_WIDTH = 150;
  private static final int ICON_SELECT_BOX_WIDTH = HALF_SELECT_BOX_WIDTH - LABEL_ICON_SPACE;
  private static final int FULL_SELECT_BOX_WIDTH = 304;
  private static final int AVATAR_SCALE_TOP = 113;
  private static final int AVATAR_TOP_TOP = 143;
  private static final int AVATAR_LEFT_TOP = 173;
  private static final int SLIDER_LABEL_OFFSET = 8;

  protected Button homeButton;
  protected Button dialogButton;
  protected Button saveButton;
  protected Button cancelButton;
  protected Checkbox allowEscCloseCheckbox;
  protected Checkbox showCloseButtonCheckbox;
  protected Checkbox displayAvatarCheckbox;
  protected Checkbox hideUnavailableButtonsCheckbox;
  protected RangeSliderButton avatarScaleSlider;
  protected RangeSliderButton avatarTopSlider;
  protected RangeSliderButton avatarLeftSlider;
  protected LabelIcon avatarTypeIcon;
  protected LabelIcon avatarSideIcon;
  protected LabelIcon avatarSourceIcon;
  protected SelectBox<DialogAvatarType> avatarTypeSelectBox;
  protected SelectBox<DialogAvatarSide> avatarSideSelectBox;
  protected SelectBox<Identifier> avatarSourceSelectBox;
  private DialogAvatarType avatarTypeValue = DialogAvatarType.ENTITY;
  private DialogAvatarSide avatarSideValue = DialogAvatarSide.LEFT;
  private Identifier avatarSourceValue;
  private boolean allowEscCloseValue = true;
  private boolean showCloseButtonValue = true;
  private boolean displayAvatarValue = true;
  private boolean hideUnavailableButtonsValue = false;
  private int npcDefaultScale;
  private int npcDefaultTop;
  private int npcDefaultLeft;
  private int avatarScaleInitialValue;
  private int avatarTopInitialValue;
  private int avatarLeftInitialValue;

  public DialogOptionsEditorScreen(T menu, Inventory inventory, Component component) {
    super(menu, inventory, component);
  }

  private void openPreviousScreen() {
    NetworkMessageHandlerManager.getServerHandler()
        .openDialogEditor(this.getEasyNPCUUID(), this.getDialogUUID());
  }

  private static <E extends Enum<E>> List<SelectOption<E>> createOptions(
      E[] values, String translationPrefix) {
    return Arrays.stream(values)
        .map(
            value ->
                SelectOption.of(
                    TextComponent.getTranslatedConfigText(
                            translationPrefix + value.name().toLowerCase(Locale.ROOT))
                        .getString(),
                    value))
        .toList();
  }

  private static List<SelectOption<Identifier>> getAvatarSourceOptions(
      DialogAvatarType avatarType, Identifier selectedAvatarSource) {
    List<SelectOption<Identifier>> avatarSourceOptions = new ArrayList<>();
    if (avatarType == DialogAvatarType.TEXTURE) {
      Minecraft.getInstance()
          .getResourceManager()
          .listResources("textures", texture -> texture.getPath().endsWith(".png"))
          .keySet()
          .stream()
          .sorted(Comparator.comparing(Identifier::toString))
          .map(SelectOption::of)
          .forEach(avatarSourceOptions::add);
    } else if (avatarType == DialogAvatarType.ITEM) {
      BuiltInRegistries.ITEM.keySet().stream()
          .filter(item -> BuiltInRegistries.ITEM.getValue(item) != Items.AIR)
          .sorted(Comparator.comparing(Identifier::toString))
          .map(
              item ->
                  SelectOption.of(
                      item
                          + " ("
                          + BuiltInRegistries.ITEM
                              .getValue(item)
                              .getDefaultInstance()
                              .getHoverName()
                              .getString()
                          + ")",
                      item))
          .forEach(avatarSourceOptions::add);
    }
    if (selectedAvatarSource != null
        && avatarSourceOptions.stream()
            .noneMatch(option -> selectedAvatarSource.equals(option.value()))) {
      avatarSourceOptions.add(0, SelectOption.of(selectedAvatarSource));
    }
    return avatarSourceOptions;
  }

  private static SelectOption<Identifier> createCustomAvatarSourceOption(String searchText) {
    Identifier avatarSource = Identifier.tryParse(searchText);
    if (avatarSource == null || avatarSource.getPath().isEmpty()) {
      return null;
    }

    return SelectOption.of(avatarSource);
  }

  private void setAvatarWidgetsActive(boolean active) {
    this.avatarScaleSlider.active = active;
    this.avatarTopSlider.active = active;
    this.avatarLeftSlider.active = active;
    this.avatarTypeSelectBox.active = active;
    this.avatarTypeIcon.active = active;
    this.avatarSideSelectBox.active = active;
    this.avatarSideIcon.active = active;
    boolean hasAvatarSource = this.getCurrentAvatarType() != DialogAvatarType.ENTITY;
    this.avatarSourceIcon.setVisible(hasAvatarSource);
    this.avatarSourceIcon.active = active;
    this.avatarSourceSelectBox.setVisible(hasAvatarSource);
    this.avatarSourceSelectBox.active = active;
  }

  private void onAvatarTypeChanged(DialogAvatarType avatarType) {
    this.avatarSourceSelectBox.setOptions(getAvatarSourceOptions(avatarType, null));
    this.avatarSourceSelectBox.selectByValue(null);
    this.setAvatarWidgetsActive(this.displayAvatarCheckbox.selected());
  }

  private DialogAvatarType getCurrentAvatarType() {
    return Objects.requireNonNullElse(
        this.avatarTypeSelectBox.getSelectedValue(), DialogAvatarType.ENTITY);
  }

  private DialogAvatarSide getCurrentAvatarSide() {
    return Objects.requireNonNullElse(
        this.avatarSideSelectBox.getSelectedValue(), DialogAvatarSide.LEFT);
  }

  private Identifier getCurrentAvatarSource() {
    if (this.getCurrentAvatarType() == DialogAvatarType.ENTITY) {
      return null;
    }

    return this.avatarSourceSelectBox.getSelectedValue();
  }

  private boolean hasAvatarAppearanceChanged() {
    return this.getCurrentAvatarType() != this.avatarTypeValue
        || this.getCurrentAvatarSide() != this.avatarSideValue
        || !Objects.equals(this.getCurrentAvatarSource(), this.avatarSourceValue);
  }

  private boolean haveAvatarSlidersChanged() {
    return Math.round(this.avatarScaleSlider.getTargetValue()) != this.avatarScaleInitialValue
        || Math.round(this.avatarTopSlider.getTargetValue()) != this.avatarTopInitialValue
        || Math.round(this.avatarLeftSlider.getTargetValue()) != this.avatarLeftInitialValue;
  }

  private boolean hasChanged() {
    return this.allowEscCloseCheckbox.selected() != this.allowEscCloseValue
        || this.showCloseButtonCheckbox.selected() != this.showCloseButtonValue
        || this.displayAvatarCheckbox.selected() != this.displayAvatarValue
        || this.hideUnavailableButtonsCheckbox.selected() != this.hideUnavailableButtonsValue
        || (this.displayAvatarCheckbox.selected() && this.haveAvatarSlidersChanged())
        || this.hasAvatarAppearanceChanged();
  }

  private void saveDialogData() {
    int currentScale = Math.round(this.avatarScaleSlider.getTargetValue());
    int currentTop = Math.round(this.avatarTopSlider.getTargetValue());
    int currentLeft = Math.round(this.avatarLeftSlider.getTargetValue());

    DialogDataEntry dialogDataEntry = this.getDialogData();
    dialogDataEntry.setDialogOptions(
        new DialogOptionsData(
            this.allowEscCloseCheckbox.selected(),
            this.showCloseButtonCheckbox.selected(),
            this.displayAvatarCheckbox.selected(),
            currentTop != this.npcDefaultTop ? currentTop : null,
            currentLeft != this.npcDefaultLeft ? currentLeft : null,
            currentScale != this.npcDefaultScale ? currentScale : null,
            this.hideUnavailableButtonsCheckbox.selected()
                ? DialogButtonConditionMode.HIDE
                : DialogButtonConditionMode.LOCK,
            this.getCurrentAvatarType(),
            this.getCurrentAvatarSource(),
            this.getCurrentAvatarSide()));

    NetworkMessageHandlerManager.getServerHandler()
        .saveDialog(this.getEasyNPCUUID(), this.getDialogUUID(), dialogDataEntry);
  }

  @Override
  public void init() {
    super.init();
    this.deferOverlayRendering = true;

    this.homeButton =
        this.addRenderableWidget(
            new TextButton(
                this.leftPos + 7,
                this.topPos + 7,
                10,
                16,
                "<",
                onPress -> this.openPreviousScreen()));

    this.dialogButton =
        this.addRenderableWidget(
            new DialogButton(
                this.homeButton.getX() + this.homeButton.getWidth(),
                this.topPos + 7,
                140,
                this.getDialogData().getName(21),
                onPress -> {}));
    this.dialogButton.active = false;

    DialogOptionsData dialogOptions = this.getDialogData().getDialogOptions();
    this.npcDefaultScale = this.getEasyNPC().getEasyNPCDialogData().getEntityDialogScaling();
    this.npcDefaultTop = this.getEasyNPC().getEasyNPCDialogData().getEntityDialogTop();
    this.npcDefaultLeft = this.getEasyNPC().getEasyNPCDialogData().getEntityDialogLeft();

    this.allowEscCloseValue = dialogOptions.allowEscClose();
    this.allowEscCloseCheckbox =
        this.addRenderableWidget(
            new Checkbox(
                this.leftPos + 10,
                this.topPos + 35,
                TextComponent.getTranslatedConfigText("dialog.allow_esc_close"),
                this.allowEscCloseValue,
                true,
                null));

    this.showCloseButtonValue = dialogOptions.showCloseButton();
    this.showCloseButtonCheckbox =
        this.addRenderableWidget(
            new Checkbox(
                this.leftPos + 164,
                this.topPos + 35,
                TextComponent.getTranslatedConfigText("dialog.show_close_button"),
                this.showCloseButtonValue,
                true,
                null));

    this.displayAvatarValue = dialogOptions.displayAvatar();
    this.displayAvatarCheckbox =
        this.addRenderableWidget(
            new Checkbox(
                this.leftPos + 10,
                this.topPos + 54,
                TextComponent.getTranslatedConfigText("dialog.display_avatar"),
                this.displayAvatarValue,
                true,
                checkbox -> this.setAvatarWidgetsActive(checkbox.selected())));

    this.hideUnavailableButtonsValue =
        dialogOptions.buttonConditionMode() == DialogButtonConditionMode.HIDE;
    this.hideUnavailableButtonsCheckbox =
        this.addRenderableWidget(
            new Checkbox(
                this.leftPos + 164,
                this.topPos + 54,
                TextComponent.getTranslatedConfigText("dialog.hide_unavailable_buttons"),
                this.hideUnavailableButtonsValue,
                true,
                null));

    this.avatarTypeValue = dialogOptions.avatarType();
    this.avatarSideValue = dialogOptions.avatarSide();
    this.avatarSourceValue = dialogOptions.avatarSource();
    this.avatarTypeIcon =
        this.addRenderableWidget(
            new LabelIcon(
                this.leftPos + 10,
                this.topPos + 75,
                LABEL_ICON_SPRITE_X,
                AVATAR_TYPE_ICON_SPRITE_Y,
                "dialog.avatar_type"));
    this.avatarTypeSelectBox =
        this.addRenderableWidget(
            new SelectBox<>(
                this.leftPos + 10 + LABEL_ICON_SPACE,
                this.topPos + 73,
                ICON_SELECT_BOX_WIDTH,
                SELECT_BOX_HEIGHT,
                createOptions(DialogAvatarType.values(), "dialog.avatar_type."),
                this::onAvatarTypeChanged));
    this.avatarTypeSelectBox.selectByValue(this.avatarTypeValue);

    this.avatarSideIcon =
        this.addRenderableWidget(
            new LabelIcon(
                this.leftPos + 164,
                this.topPos + 75,
                LABEL_ICON_SPRITE_X,
                AVATAR_SIDE_ICON_SPRITE_Y,
                "dialog.avatar_side"));
    this.avatarSideSelectBox =
        this.addRenderableWidget(
            new SelectBox<>(
                this.leftPos + 164 + LABEL_ICON_SPACE,
                this.topPos + 73,
                ICON_SELECT_BOX_WIDTH,
                SELECT_BOX_HEIGHT,
                createOptions(DialogAvatarSide.values(), "dialog.avatar_side."),
                avatarSide -> {}));
    this.avatarSideSelectBox.selectByValue(this.avatarSideValue);

    this.avatarSourceIcon =
        this.addRenderableWidget(
            new LabelIcon(
                this.leftPos + 10,
                this.topPos + 95,
                SEARCH_ICON_SPRITE_X,
                SEARCH_ICON_SPRITE_Y,
                "dialog.avatar_source"));
    this.avatarSourceSelectBox =
        this.addRenderableWidget(
            new SelectBox<>(
                this.leftPos + 10 + LABEL_ICON_SPACE,
                this.topPos + 93,
                FULL_SELECT_BOX_WIDTH - LABEL_ICON_SPACE,
                SELECT_BOX_HEIGHT,
                getAvatarSourceOptions(this.avatarTypeValue, this.avatarSourceValue),
                avatarSource -> {}));
    this.avatarSourceSelectBox.setSearchable(true);
    this.avatarSourceSelectBox.setCustomValueFactory(
        DialogOptionsEditorScreen::createCustomAvatarSourceOption);
    this.avatarSourceSelectBox.selectByValue(this.avatarSourceValue);

    this.avatarScaleInitialValue =
        dialogOptions.hasAvatarScale() ? dialogOptions.avatarScale() : this.npcDefaultScale;
    this.avatarScaleSlider =
        this.addRenderableWidget(
            new RangeSliderButton(
                this.leftPos + 10,
                this.topPos + AVATAR_SCALE_TOP + SLIDER_LABEL_OFFSET,
                SLIDER_WIDTH,
                SLIDER_HEIGHT,
                this.avatarScaleInitialValue,
                5,
                200,
                this.npcDefaultScale,
                1,
                SliderButton.Type.DOUBLE,
                true,
                sliderButton -> {}));

    // Avatar Top slider - uses POSITION type so text-edit accepts negative values
    this.avatarTopInitialValue =
        dialogOptions.hasAvatarTop() ? dialogOptions.avatarTop() : this.npcDefaultTop;
    this.avatarTopSlider =
        this.addRenderableWidget(
            new RangeSliderButton(
                this.leftPos + 10,
                this.topPos + AVATAR_TOP_TOP + SLIDER_LABEL_OFFSET,
                SLIDER_WIDTH,
                SLIDER_HEIGHT,
                this.avatarTopInitialValue,
                -200,
                200,
                this.npcDefaultTop,
                1,
                SliderButton.Type.POSITION,
                true,
                sliderButton -> {}));

    // Avatar Left slider - uses POSITION type so text-edit accepts negative values
    this.avatarLeftInitialValue =
        dialogOptions.hasAvatarLeft() ? dialogOptions.avatarLeft() : this.npcDefaultLeft;
    this.avatarLeftSlider =
        this.addRenderableWidget(
            new RangeSliderButton(
                this.leftPos + 10,
                this.topPos + AVATAR_LEFT_TOP + SLIDER_LABEL_OFFSET,
                SLIDER_WIDTH,
                SLIDER_HEIGHT,
                this.avatarLeftInitialValue,
                -200,
                200,
                this.npcDefaultLeft,
                1,
                SliderButton.Type.POSITION,
                true,
                sliderButton -> {}));

    this.setAvatarWidgetsActive(this.displayAvatarValue);

    this.saveButton =
        this.addRenderableWidget(
            new SaveButton(
                this.leftPos + 8,
                this.bottomPos - 30,
                130,
                "save",
                onPress -> {
                  this.saveDialogData();
                  this.openPreviousScreen();
                }));

    this.cancelButton =
        this.addRenderableWidget(
            new CancelButton(
                this.saveButton.getX() + this.saveButton.getWidth() + 5,
                this.bottomPos - 30,
                130,
                "cancel",
                onPress -> this.openPreviousScreen()));
  }

  @Override
  public void updateTick() {
    super.updateTick();

    if (this.saveButton != null) {
      this.saveButton.active = this.hasChanged();
    }
  }

  @Override
  public void extractRenderState(GuiGraphicsExtractor guiGraphics) {
    int x = guiGraphics.mouseX();
    int y = guiGraphics.mouseY();
    float partialTicks = guiGraphics.partialTicks();
    super.extractRenderState(guiGraphics);

    Text.drawConfigString(
        guiGraphics,
        this.font,
        "dialog.avatar_scale",
        this.leftPos + 10,
        this.topPos + AVATAR_SCALE_TOP,
        Constants.FONT_COLOR_BLACK);

    Text.drawConfigString(
        guiGraphics,
        this.font,
        "dialog.avatar_top",
        this.leftPos + 10,
        this.topPos + AVATAR_TOP_TOP,
        Constants.FONT_COLOR_BLACK);

    Text.drawConfigString(
        guiGraphics,
        this.font,
        "dialog.avatar_left",
        this.leftPos + 10,
        this.topPos + AVATAR_LEFT_TOP,
        Constants.FONT_COLOR_BLACK);

    this.extractOverlayRenderState(guiGraphics, x, y, partialTicks);
  }
}
