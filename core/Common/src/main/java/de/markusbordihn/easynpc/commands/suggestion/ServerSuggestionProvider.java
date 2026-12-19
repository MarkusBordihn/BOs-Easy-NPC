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

package de.markusbordihn.easynpc.commands.suggestion;

import com.mojang.brigadier.context.CommandContext;
import com.mojang.brigadier.suggestion.SuggestionProvider;
import net.minecraft.commands.CommandSourceStack;
import net.minecraft.commands.suggestions.SuggestionContext;
import net.minecraft.commands.suggestions.SuggestionProviders;
import net.minecraft.server.level.ServerPlayer;

public class ServerSuggestionProvider {

  private ServerSuggestionProvider() {}

  public static SuggestionProvider<CommandSourceStack> of(
      SuggestionProvider<CommandSourceStack> commandSourceSuggestionProvider) {
    return SuggestionProviders.serverOnly(
        (server, context, builder) -> {
          if (!(context.getSource().entity() instanceof ServerPlayer serverPlayer)) {
            return builder.buildFuture();
          }

          return commandSourceSuggestionProvider.getSuggestions(
              withCommandSource(context, serverPlayer.createCommandSourceStack()), builder);
        });
  }

  // Brigadier CommandContext#copyFor keeps the parsed arguments, whose source type is erased.
  @SuppressWarnings("unchecked")
  private static CommandContext<CommandSourceStack> withCommandSource(
      CommandContext<? extends SuggestionContext> context, CommandSourceStack commandSourceStack) {
    return ((CommandContext<CommandSourceStack>) (CommandContext<?>) context)
        .copyFor(commandSourceStack);
  }
}
