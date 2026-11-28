/*
 * Copyright 2023 Markus Bordihn
 *
 * Permission is hereby granted, free of charge, to any person obtaining a copy of this software
 * and associated documentation files (the "Software"), to deal in the Software without restriction,
 * including without limitation the rights to use, copy, modify, merge, publish, distribute,
 * sublicense, and/or sell copies of the Software, and to permit persons to whom the Software is
 * furnished to do so, subject to the following conditions:
 *
 * The above copyright notice and this permission notice shall be included in all copies or
 * substantial portions of the Software.
 *
 * THE SOFTWARE IS PROVIDED "AS IS", WITHOUT WARRANTY OF ANY KIND, EXPRESS OR IMPLIED, INCLUDING
 * BUT NOT LIMITED TO THE WARRANTIES OF MERCHANTABILITY, FITNESS FOR A PARTICULAR PURPOSE AND
 * NONINFRINGEMENT. IN NO EVENT SHALL THE AUTHORS OR COPYRIGHT HOLDERS BE LIABLE FOR ANY CLAIM,
 * DAMAGES OR OTHER LIABILITY, WHETHER IN AN ACTION OF CONTRACT, TORT OR OTHERWISE, ARISING FROM,
 * OUT OF OR IN CONNECTION WITH THE SOFTWARE OR THE USE OR OTHER DEALINGS IN THE SOFTWARE.
 */

package de.markusbordihn.easynpc.network;

import de.markusbordihn.easynpc.Constants;
import de.markusbordihn.easynpc.network.message.NetworkMessageRecord;
import java.util.LinkedHashMap;
import java.util.Map;
import java.util.function.BooleanSupplier;
import java.util.function.Function;
import net.fabricmc.fabric.api.client.networking.v1.ClientPlayNetworking;
import net.fabricmc.fabric.api.networking.v1.PayloadTypeRegistry;
import net.fabricmc.fabric.api.networking.v1.ServerPlayNetworking;
import net.minecraft.network.FriendlyByteBuf;
import net.minecraft.network.RegistryFriendlyByteBuf;
import net.minecraft.network.codec.StreamCodec;
import net.minecraft.network.protocol.common.custom.CustomPacketPayload;
import net.minecraft.network.protocol.common.custom.CustomPacketPayload.Type;
import net.minecraft.server.level.ServerPlayer;

public class NetworkHandler implements NetworkHandlerInterface {

  private final Map<CustomPacketPayload.Type<?>, Class<? extends NetworkMessageRecord>>
      clientMessages = new LinkedHashMap<>();
  private final Map<CustomPacketPayload.Type<?>, Class<? extends NetworkMessageRecord>>
      serverMessages = new LinkedHashMap<>();
  private final Map<CustomPacketPayload.Type<?>, Class<? extends NetworkMessageRecord>>
      registeredClientMessages = new LinkedHashMap<>();
  private final Map<CustomPacketPayload.Type<?>, Class<? extends NetworkMessageRecord>>
      registeredServerMessages = new LinkedHashMap<>();
  private final BooleanSupplier clientNetworkHandler;
  private final BooleanSupplier serverNetworkHandler;

  public NetworkHandler(
      final String modId,
      final BooleanSupplier clientNetworkHandler,
      final BooleanSupplier serverNetworkHandler) {
    this.clientNetworkHandler = clientNetworkHandler;
    this.serverNetworkHandler = serverNetworkHandler;
    log.info(
        "{} NetworkHandler for {} with version {}",
        Constants.LOG_REGISTER_PREFIX,
        modId,
        PROTOCOL_VERSION);
  }

  @Override
  public boolean isClientNetworkHandler() {
    return this.clientNetworkHandler.getAsBoolean();
  }

  @Override
  public boolean isServerNetworkHandler() {
    return this.serverNetworkHandler.getAsBoolean();
  }

  @Override
  public void sendToServer(final NetworkMessageRecord networkMessageRecord) {
    ClientPlayNetworking.send(networkMessageRecord);
  }

  @Override
  public void sendToPlayer(
      final NetworkMessageRecord networkMessageRecord, final ServerPlayer serverPlayer) {
    ServerPlayNetworking.send(serverPlayer, networkMessageRecord);
  }

  @Override
  public <M extends NetworkMessageRecord> void registerClientPayloadType(
      Type<M> type, StreamCodec<RegistryFriendlyByteBuf, M> codec) {
    log.info("Registering client payload type {} with {}", type, codec);
    PayloadTypeRegistry.clientboundPlay().register(type, codec);
  }

  @Override
  public <M extends NetworkMessageRecord> void registerServerPayloadType(
      Type<M> type, StreamCodec<RegistryFriendlyByteBuf, M> codec) {
    log.info("Registering server payload type {} with {}", type, codec);
    PayloadTypeRegistry.serverboundPlay().register(type, codec);
  }

  @Override
  public <M extends NetworkMessageRecord> void registerClientNetworkMessageHandler(
      final CustomPacketPayload.Type<M> type,
      final StreamCodec<RegistryFriendlyByteBuf, M> codec,
      final Class<M> networkMessageRecord,
      final Function<FriendlyByteBuf, M> creator) {
    if (!ClientPlayNetworking.registerGlobalReceiver(
        type,
        (payload, context) -> {
          if (payload == null) {
            log.warn("Received null client payload, ignoring packet");
            return;
          }

          NetworkMessageRecord.guardedHandler(type.id(), payload::handleClient).run();
        })) {
      log.error("Failed to register client network message handler {}:", type);
    } else {
      this.logRegisterClientNetworkMessageHandler(type, networkMessageRecord);
    }
  }

  @Override
  public <M extends NetworkMessageRecord> void registerServerNetworkMessageHandler(
      final CustomPacketPayload.Type<M> type,
      final StreamCodec<RegistryFriendlyByteBuf, M> codec,
      final Class<M> networkMessageRecord,
      final Function<FriendlyByteBuf, M> creator) {
    if (!ServerPlayNetworking.registerGlobalReceiver(
        type,
        (payload, context) -> {
          if (payload == null) {
            log.warn("Received null server payload, ignoring packet");
            return;
          }

          NetworkMessageRecord.guardedHandler(
                  type.id(), () -> payload.handleServer(context.player()))
              .run();
        })) {
      log.error("Failed to register server network message handler {}:", type);
    } else {
      this.logRegisterServerNetworkMessageHandler(type, networkMessageRecord);
    }
  }

  @Override
  public <M extends NetworkMessageRecord> void addClientMessage(
      final CustomPacketPayload.Type<M> messageID, final Class<M> networkMessage) {
    this.clientMessages.put(messageID, networkMessage);
  }

  @Override
  public <M extends NetworkMessageRecord> void addServerMessage(
      final CustomPacketPayload.Type<M> messageID, final Class<M> networkMessage) {
    this.serverMessages.put(messageID, networkMessage);
  }

  @Override
  public Map<CustomPacketPayload.Type<?>, Class<? extends NetworkMessageRecord>>
      getClientMessages() {
    return this.clientMessages;
  }

  @Override
  public Map<CustomPacketPayload.Type<?>, Class<? extends NetworkMessageRecord>>
      getServerMessages() {
    return this.serverMessages;
  }

  @Override
  public <M extends NetworkMessageRecord> void addRegisteredClientMessage(
      final CustomPacketPayload.Type<M> messageID, final Class<M> networkMessage) {
    this.registeredClientMessages.put(messageID, networkMessage);
  }

  @Override
  public <M extends NetworkMessageRecord> void addRegisteredServerMessage(
      final CustomPacketPayload.Type<M> messageID, final Class<M> networkMessage) {
    this.registeredServerMessages.put(messageID, networkMessage);
  }

  @Override
  public Map<CustomPacketPayload.Type<?>, Class<? extends NetworkMessageRecord>>
      getRegisteredClientMessages() {
    return this.registeredClientMessages;
  }

  @Override
  public Map<CustomPacketPayload.Type<?>, Class<? extends NetworkMessageRecord>>
      getRegisteredServerMessages() {
    return this.registeredServerMessages;
  }
}
