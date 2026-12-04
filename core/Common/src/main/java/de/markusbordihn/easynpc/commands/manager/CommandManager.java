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

package de.markusbordihn.easynpc.commands.manager;

import com.mojang.brigadier.CommandDispatcher;
import de.markusbordihn.easynpc.Constants;
import de.markusbordihn.easynpc.server.commands.AnimationCommand;
import de.markusbordihn.easynpc.server.commands.AttributeCommand;
import de.markusbordihn.easynpc.server.commands.BossBarCommand;
import de.markusbordihn.easynpc.server.commands.DebugCommand;
import de.markusbordihn.easynpc.server.commands.DeleteCommand;
import de.markusbordihn.easynpc.server.commands.DespawnCommand;
import de.markusbordihn.easynpc.server.commands.DialogCommand;
import de.markusbordihn.easynpc.server.commands.EquipmentCommand;
import de.markusbordihn.easynpc.server.commands.FactionCommand;
import de.markusbordihn.easynpc.server.commands.InfoCommand;
import de.markusbordihn.easynpc.server.commands.InteractCommand;
import de.markusbordihn.easynpc.server.commands.ListCommand;
import de.markusbordihn.easynpc.server.commands.NameCommand;
import de.markusbordihn.easynpc.server.commands.NavigationCommand;
import de.markusbordihn.easynpc.server.commands.ObjectiveCommand;
import de.markusbordihn.easynpc.server.commands.OwnerCommand;
import de.markusbordihn.easynpc.server.commands.PauseCommand;
import de.markusbordihn.easynpc.server.commands.PoseCommand;
import de.markusbordihn.easynpc.server.commands.PositionCommand;
import de.markusbordihn.easynpc.server.commands.PresetCommand;
import de.markusbordihn.easynpc.server.commands.ProgressionCommand;
import de.markusbordihn.easynpc.server.commands.ProjectileCommand;
import de.markusbordihn.easynpc.server.commands.ReloadCommand;
import de.markusbordihn.easynpc.server.commands.RenderCommand;
import de.markusbordihn.easynpc.server.commands.RespawnCommand;
import de.markusbordihn.easynpc.server.commands.ReviveCommand;
import de.markusbordihn.easynpc.server.commands.RotateCommand;
import de.markusbordihn.easynpc.server.commands.ScaleCommand;
import de.markusbordihn.easynpc.server.commands.ShoulderCommand;
import de.markusbordihn.easynpc.server.commands.SkinCommand;
import de.markusbordihn.easynpc.server.commands.SoundCommand;
import de.markusbordihn.easynpc.server.commands.SpawnCommand;
import de.markusbordihn.easynpc.server.commands.SpawnerCommand;
import de.markusbordihn.easynpc.server.commands.StateCommand;
import de.markusbordihn.easynpc.server.commands.StatsCommand;
import de.markusbordihn.easynpc.server.commands.TeleportCommand;
import de.markusbordihn.easynpc.server.commands.TestCommand;
import de.markusbordihn.easynpc.server.commands.TradingCommand;
import net.minecraft.commands.CommandBuildContext;
import net.minecraft.commands.CommandSourceStack;
import net.minecraft.commands.Commands;
import org.apache.logging.log4j.LogManager;
import org.apache.logging.log4j.Logger;

public class CommandManager {

  protected static final Logger log = LogManager.getLogger(Constants.LOG_NAME);

  private CommandManager() {}

  public static void registerCommands(
      CommandDispatcher<CommandSourceStack> commandDispatcher, CommandBuildContext context) {
    log.info(
        "{} /{} commands for {} ...",
        Constants.LOG_REGISTER_PREFIX,
        Constants.MOD_COMMAND,
        Constants.MOD_NAME);
    commandDispatcher.register(
        Commands.literal(Constants.MOD_COMMAND)
            .then(AnimationCommand.register())
            .then(AttributeCommand.register())
            .then(BossBarCommand.register())
            .then(DebugCommand.register())
            .then(DeleteCommand.register())
            .then(DespawnCommand.register())
            .then(DialogCommand.register())
            .then(EquipmentCommand.register(context))
            .then(FactionCommand.register())
            .then(InfoCommand.register())
            .then(InteractCommand.register())
            .then(ListCommand.register())
            .then(NameCommand.register())
            .then(NavigationCommand.register())
            .then(ObjectiveCommand.register())
            .then(OwnerCommand.register())
            .then(PauseCommand.register())
            .then(PoseCommand.register())
            .then(PositionCommand.register())
            .then(PresetCommand.register())
            .then(ProgressionCommand.register())
            .then(ProjectileCommand.register())
            .then(ReloadCommand.register())
            .then(RenderCommand.register())
            .then(RespawnCommand.register())
            .then(ReviveCommand.register())
            .then(RotateCommand.register())
            .then(ScaleCommand.register())
            .then(ShoulderCommand.register())
            .then(SkinCommand.register())
            .then(SoundCommand.register())
            .then(SpawnCommand.register())
            .then(SpawnerCommand.register())
            .then(StateCommand.register())
            .then(StatsCommand.register())
            .then(TeleportCommand.register())
            .then(TestCommand.register())
            .then(TradingCommand.register()));
  }
}
