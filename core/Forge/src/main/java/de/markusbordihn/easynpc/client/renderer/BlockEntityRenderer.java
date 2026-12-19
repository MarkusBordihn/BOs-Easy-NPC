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
import de.markusbordihn.easynpc.block.ModBlocks;
import de.markusbordihn.easynpc.block.entity.EasyNPCSpawnerBlockEntity;
import de.markusbordihn.easynpc.client.renderer.blockentity.BaseEasyNPCSpawnerBlockEntityRenderer;
import de.markusbordihn.easynpc.client.renderer.blockentity.EasyNPCSpawnerRenderState;
import net.minecraft.client.core.registries.ClientRegistries;
import net.minecraft.client.renderer.blockentity.BlockEntityRendererProvider;
import net.minecraftforge.eventbus.api.bus.BusGroup;
import net.minecraftforge.registries.DeferredRegister;
import org.apache.logging.log4j.LogManager;
import org.apache.logging.log4j.Logger;

public class BlockEntityRenderer {

  protected static final Logger log = LogManager.getLogger(Constants.LOG_NAME);
  private static final DeferredRegister<BlockEntityRendererProvider<?, ?>> BLOCK_ENTITY_RENDERERS =
      DeferredRegister.create(ClientRegistries.BLOCK_ENTITY_RENDERER, Constants.MOD_ID);

  private BlockEntityRenderer() {}

  public static void register(BusGroup modBusGroup) {
    log.info("{} Block Entity Renderers ...", Constants.LOG_REGISTER_PREFIX);

    BlockEntityRendererProvider<EasyNPCSpawnerBlockEntity, EasyNPCSpawnerRenderState>
        spawnerRendererProvider = BaseEasyNPCSpawnerBlockEntityRenderer::new;
    BLOCK_ENTITY_RENDERERS.register(
        ModBlocks.EASY_NPC_SPAWNER_ENTITY.getId().getPath(), () -> spawnerRendererProvider);
    BLOCK_ENTITY_RENDERERS.register(modBusGroup);
  }
}
