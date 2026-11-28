/*
 * Copyright 2026 Markus Bordihn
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

package de.markusbordihn.easynpc.configui.menu;

import de.markusbordihn.easynpc.configui.data.custom.CustomMenuType;
import de.markusbordihn.easynpc.configui.data.editor.EditorType;
import de.markusbordihn.easynpc.configui.menu.configuration.ConfigurationMenu;
import de.markusbordihn.easynpc.configui.menu.editor.EditorMenu;
import de.markusbordihn.easynpc.data.configuration.ConfigurationType;
import java.util.EnumMap;
import java.util.Map;
import java.util.function.Supplier;
import net.minecraft.world.inventory.MenuType;

public class MenuHandler implements MenuHandlerInterface {

  static final Map<ConfigurationType, Supplier<? extends MenuType<? extends ConfigurationMenu>>>
      CONFIGURATION_MENU_TYPES = new EnumMap<>(ConfigurationType.class);
  static final Map<EditorType, Supplier<? extends MenuType<? extends EditorMenu>>>
      EDITOR_MENU_TYPES = new EnumMap<>(EditorType.class);
  static final Map<CustomMenuType, Supplier<? extends MenuType<? extends ConfigUIMenu>>>
      CUSTOM_MENU_TYPES = new EnumMap<>(CustomMenuType.class);

  private static <M extends MenuType<?>> M resolveMenuType(Supplier<? extends M> menuType) {
    return menuType == null ? null : menuType.get();
  }

  @Override
  public MenuType<? extends ConfigurationMenu> getMenuTypeByConfigurationType(
      ConfigurationType configurationType) {
    return resolveMenuType(CONFIGURATION_MENU_TYPES.get(configurationType));
  }

  @Override
  public MenuType<? extends EditorMenu> getMenuTypeByEditorType(EditorType editorType) {
    return resolveMenuType(EDITOR_MENU_TYPES.get(editorType));
  }

  @Override
  public MenuType<? extends ConfigUIMenu> getMenuTypeByCustomType(CustomMenuType customMenuType) {
    return resolveMenuType(CUSTOM_MENU_TYPES.get(customMenuType));
  }
}
