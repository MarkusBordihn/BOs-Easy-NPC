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

package de.markusbordihn.easynpc.client.renderer;

import de.markusbordihn.easynpc.Constants;
import de.markusbordihn.easynpc.client.renderer.entity.ModCustomEntityRenderer;
import de.markusbordihn.easynpc.client.renderer.entity.ModEpicFightEntityRenderer;
import de.markusbordihn.easynpc.client.renderer.entity.ModNPCEntityRenderer;
import de.markusbordihn.easynpc.client.renderer.entity.ModRawEntityRenderer;
import de.markusbordihn.easynpc.client.renderer.entity.easymodelentities.EasyModelNPCRenderer;
import de.markusbordihn.easynpc.client.renderer.entity.projectile.EasyNPCBulletRenderer;
import de.markusbordihn.easynpc.client.renderer.entity.projectile.EasyNPCItemProjectileRenderer;
import de.markusbordihn.easynpc.compat.CompatConstants;
import de.markusbordihn.easynpc.entity.EasyModelEntitiesEntityType;
import de.markusbordihn.easynpc.entity.ModEntityType;
import de.markusbordihn.easynpc.entity.ModProjectileEntityType;
import java.util.function.Function;
import net.minecraft.client.core.registries.ClientRegistries;
import net.minecraft.client.renderer.entity.EntityRendererProvider;
import net.minecraft.world.entity.Entity;
import net.minecraft.world.entity.EntityType;
import net.minecraftforge.eventbus.api.bus.BusGroup;
import net.minecraftforge.registries.DeferredRegister;
import net.minecraftforge.registries.RegistryObject;
import org.apache.logging.log4j.LogManager;
import org.apache.logging.log4j.Logger;

public class EntityRenderer {

  protected static final Logger log = LogManager.getLogger(Constants.LOG_NAME);
  private static final DeferredRegister<EntityRendererProvider<?>> ENTITY_RENDERERS =
      DeferredRegister.create(ClientRegistries.ENTITY_RENDERER, Constants.MOD_ID);

  private EntityRenderer() {}

  public static void register(BusGroup modBusGroup) {
    log.info("{} Entity Renderers ...", Constants.LOG_REGISTER_PREFIX);

    for (ModRawEntityRenderer renderer : ModRawEntityRenderer.values()) {
      registerEntityRendererSafe(
          ModEntityType.RAW_TYPE.get(renderer.getEntityType()),
          context -> renderer.getRenderer().apply(context));
    }

    for (ModNPCEntityRenderer renderer : ModNPCEntityRenderer.values()) {
      registerEntityRendererSafe(
          ModEntityType.NPC_TYPE.get(renderer.getEntityType()),
          context -> renderer.getRenderer().apply(context));
    }

    for (ModCustomEntityRenderer renderer : ModCustomEntityRenderer.values()) {
      registerEntityRendererSafe(
          ModEntityType.CUSTOM_TYPE.get(renderer.getEntityType()),
          context -> renderer.getRenderer().apply(context));
    }

    registerEntityRendererSafe(
        ModEntityType.PROJECTILE_TYPE.get(ModProjectileEntityType.BULLET),
        EasyNPCBulletRenderer::new);
    registerEntityRendererSafe(
        ModEntityType.PROJECTILE_TYPE.get(ModProjectileEntityType.ITEM_PROJECTILE),
        EasyNPCItemProjectileRenderer::new);

    if (CompatConstants.MOD_EPIC_FIGHT_LOADED) {
      for (ModEpicFightEntityRenderer renderer : ModEpicFightEntityRenderer.values()) {
        registerEntityRendererSafe(
            ModEntityType.EPIC_FIGHT_TYPE.get(renderer.getEntityType()),
            context -> renderer.getRenderer().apply(context));
      }
    }

    if (CompatConstants.MOD_EASY_MODEL_ENTITIES_LOADED) {
      registerEntityRendererSafe(
          ModEntityType.EASY_MODEL_ENTITIES_TYPE.get(EasyModelEntitiesEntityType.EASY_MODEL_NPC),
          EasyModelNPCRenderer::new);
    }

    ENTITY_RENDERERS.register(modBusGroup);
  }

  @SuppressWarnings({"unchecked"})
  private static <T extends Entity> void registerEntityRendererSafe(
      RegistryObject<EntityType<?>> registryObject,
      Function<EntityRendererProvider.Context, ?> rendererFactory) {
    if (registryObject == null) {
      log.warn("Attempted to register renderer for null RegistryObject");
      return;
    }

    EntityRendererProvider<T> provider =
        context ->
            (net.minecraft.client.renderer.entity.EntityRenderer<T, ?>)
                rendererFactory.apply(context);
    ENTITY_RENDERERS.register(registryObject.getId().getPath(), () -> provider);
  }
}
