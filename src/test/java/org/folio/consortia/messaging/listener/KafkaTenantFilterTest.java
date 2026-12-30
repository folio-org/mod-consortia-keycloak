package org.folio.consortia.messaging.listener;

import static com.github.tomakehurst.wiremock.client.WireMock.get;
import static com.github.tomakehurst.wiremock.client.WireMock.okJson;
import static com.github.tomakehurst.wiremock.core.WireMockConfiguration.wireMockConfig;
import static java.nio.charset.StandardCharsets.UTF_8;
import static org.awaitility.Awaitility.await;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.mockito.ArgumentMatchers.argThat;
import static org.mockito.Mockito.when;

import java.time.Duration;
import java.util.List;
import java.util.concurrent.CopyOnWriteArrayList;

import org.apache.kafka.clients.producer.ProducerRecord;
import org.folio.consortia.base.BaseIT;
import org.folio.consortia.messaging.domain.ConsortiaInputEventType;
import org.folio.spring.integration.XOkapiHeaders;
import org.junit.jupiter.api.AfterAll;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.EnumSource;
import org.junit.jupiter.params.provider.ValueSource;
import org.springframework.beans.factory.annotation.Autowired;
import org.springframework.kafka.config.KafkaListenerEndpointRegistry;
import org.springframework.kafka.core.KafkaTemplate;
import org.springframework.kafka.support.KafkaHeaders;
import org.springframework.messaging.MessageHeaders;
import org.springframework.test.context.DynamicPropertyRegistry;
import org.springframework.test.context.DynamicPropertySource;
import org.springframework.test.context.TestPropertySource;
import org.springframework.test.context.bean.override.mockito.MockitoBean;

import com.github.tomakehurst.wiremock.WireMockServer;

@TestPropertySource(properties = {
  "ENV=folio",
  "MODULE_VERSION=" + KafkaTenantFilterTest.MODULE_VERSION,
  "KAFKA_TENANT_FILTER_ENABLED=true",
  "spring.kafka.consumer.auto-offset-reset=earliest"
})
class KafkaTenantFilterTest extends BaseIT {

  static final String MODULE_VERSION = "1.1.0";
  private static final String NOT_ENTITLED_TENANT = "college";
  private static final WireMockServer SIDECAR = new WireMockServer(wireMockConfig().dynamicPort());

  @Autowired
  private KafkaListenerEndpointRegistry listenerRegistry;
  @Autowired
  private KafkaTemplate<String, Object> kafkaTemplate;
  @MockitoBean
  private EventListenerHelper eventListenerHelper;

  @DynamicPropertySource
  static void startSidecar(DynamicPropertyRegistry registry) {
    SIDECAR.start();
    SIDECAR.stubFor(get("/entitlements/modules/mod-consortia-keycloak-" + MODULE_VERSION)
      .willReturn(okJson("[\"" + TENANT + "\"]")));
    registry.add("okapi.url", SIDECAR::baseUrl);
  }

  @AfterAll
  static void stopSidecar() {
    SIDECAR.stop();
  }

  @ParameterizedTest
  @ValueSource(strings = {
    ConsortiaUserEventListener.USER_CREATED_LISTENER_ID,
    ConsortiaUserEventListener.USER_UPDATED_LISTENER_ID,
    ConsortiaUserEventListener.USER_DELETED_LISTENER_ID,
    ConsortiaSharingInstanceEventListener.CONSORTIUM_INSTANCE_SHARING_COMPLETE_LISTENER_ID
  })
  void listenerShouldUseVersionSpecificConsumerGroup(String listenerId) {
    assertEquals("folio-mod-consortia-keycloak-" + MODULE_VERSION + "-group",
      listenerRegistry.getListenerContainer(listenerId).getGroupId());
  }

  @ParameterizedTest
  @EnumSource(ConsortiaInputEventType.class)
  void listenerShouldProcessOnlyEventsOfEntitledTenants(ConsortiaInputEventType eventType) {
    var topic = "folio.Default." + TENANT + "." + eventType;
    var processedTenants = new CopyOnWriteArrayList<String>();
    when(eventListenerHelper.getCentralTenantByIdByHeader(argThat(headers -> isFromTopic(headers, topic))))
      .thenAnswer(invocation -> {
        processedTenants.add(getTenant(invocation.getArgument(0)));
        return null;
      });

    sendEvent(topic, NOT_ENTITLED_TENANT);
    sendEvent(topic, TENANT);

    await().atMost(Duration.ofSeconds(60))
      .untilAsserted(() -> assertEquals(List.of(TENANT), processedTenants));
  }

  private void sendEvent(String topic, String tenant) {
    var event = new ProducerRecord<String, Object>(topic, "key", "{}");
    event.headers().add(XOkapiHeaders.TENANT, tenant.getBytes(UTF_8));
    kafkaTemplate.send(event).join();
  }

  private static boolean isFromTopic(MessageHeaders headers, String topic) {
    return headers != null && topic.equals(headers.get(KafkaHeaders.RECEIVED_TOPIC));
  }

  private static String getTenant(MessageHeaders headers) {
    return new String((byte[]) headers.get(XOkapiHeaders.TENANT), UTF_8);
  }
}
