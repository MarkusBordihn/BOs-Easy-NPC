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

package de.markusbordihn.easynpc.commands.arguments;

import com.mojang.brigadier.StringReader;
import com.mojang.brigadier.arguments.ArgumentType;
import com.mojang.brigadier.context.CommandContext;
import com.mojang.brigadier.exceptions.CommandSyntaxException;
import com.mojang.brigadier.exceptions.SimpleCommandExceptionType;
import com.mojang.brigadier.suggestion.Suggestions;
import com.mojang.brigadier.suggestion.SuggestionsBuilder;
import de.markusbordihn.easynpc.client.renderer.manager.EntityTypeManager;
import de.markusbordihn.easynpc.network.components.TextComponent;
import java.util.Arrays;
import java.util.Collection;
import java.util.Set;
import java.util.concurrent.CompletableFuture;
import java.util.stream.Collectors;
import net.minecraft.commands.CommandSourceStack;
import net.minecraft.commands.arguments.SerializableArgument;
import net.minecraft.commands.suggestions.SuggestionContext;
import net.minecraft.core.registries.BuiltInRegistries;
import net.minecraft.resources.Identifier;
import net.minecraft.world.entity.Entity;
import net.minecraft.world.entity.EntityType;

public class EntityTypeArgument
    implements SerializableArgument.ContextFree<EntityType<? extends Entity>> {
  private static final Collection<String> EXAMPLES =
      Arrays.asList("minecraft:pig", "minecraft:cow");
  private static final SimpleCommandExceptionType ERROR_UNKNOWN_ENTITY =
      new SimpleCommandExceptionType(TextComponent.getTranslatedTextRaw("argument.entity.unknown"));
  private static final EntityTypeArgument INSTANCE = new EntityTypeArgument();
  public static final SerializableArgument.Type<EntityTypeArgument> TYPE =
      SerializableArgument.singletonType(INSTANCE);

  private EntityTypeArgument() {}

  public static ArgumentType<EntityType<? extends Entity>> entityType() {
    return INSTANCE.toBrigadier();
  }

  @Override
  public SerializableArgument.Type<EntityTypeArgument> type() {
    return TYPE;
  }

  public static EntityType<? extends Entity> getEntityType(
      final CommandContext<CommandSourceStack> commandContext, final String entityName) {
    return commandContext.getArgument(entityName, EntityType.class);
  }

  @Override
  public EntityType<? extends Entity> parse(final StringReader stringReader)
      throws CommandSyntaxException {
    String entityName = stringReader.getRemaining();
    EntityType<? extends Entity> entityType =
        BuiltInRegistries.ENTITY_TYPE
            .getOptional(Identifier.tryParse(entityName))
            .orElseThrow(ERROR_UNKNOWN_ENTITY::create);
    stringReader.setCursor(stringReader.getCursor() + entityName.length());
    return entityType;
  }

  @Override
  public CompletableFuture<Suggestions> listSuggestions(
      final CommandContext<? extends SuggestionContext> context,
      final SuggestionsBuilder suggestionsBuilder) {
    Set<String> knownEntityTypes =
        EntityTypeManager.getUnknownAndSupportedEntityTypes().stream()
            .map(entityType -> BuiltInRegistries.ENTITY_TYPE.getKey(entityType).toString())
            .collect(Collectors.toSet());
    return SuggestionContext.suggest(knownEntityTypes, suggestionsBuilder);
  }

  @Override
  public Collection<String> getExamples() {
    return EXAMPLES;
  }
}
