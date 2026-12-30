package org.folio.consortia.config.kafka;

import static org.assertj.core.api.Assertions.assertThat;

import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.springframework.boot.test.context.ConfigDataApplicationContextInitializer;
import org.springframework.boot.test.context.runner.ApplicationContextRunner;

class KafkaConsumerGroupTest {

  private final ApplicationContextRunner contextRunner = new ApplicationContextRunner()
    .withInitializer(new ConfigDataApplicationContextInitializer())
    .withPropertyValues("ENV=test-env");

  @ParameterizedTest
  @ValueSource(strings = {"user-created", "user-updated", "user-deleted", "consortium-instance-sharing-complete"})
  void shouldUseModuleVersionInConsumerGroup(String listener) {
    contextRunner.withPropertyValues("MODULE_VERSION=1.1.0-SNAPSHOT.12").run(context ->
      assertThat(context.getEnvironment().getProperty(groupIdProperty(listener)))
        .isEqualTo("test-env-mod-consortia-keycloak-1.1.0-SNAPSHOT.12-group"));
  }

  @ParameterizedTest
  @ValueSource(strings = {"user-created", "user-updated", "user-deleted", "consortium-instance-sharing-complete"})
  void shouldUseVersionFromPomWhenModuleVersionIsNotSet(String listener) {
    contextRunner.run(context ->
      assertThat(context.getEnvironment().getProperty(groupIdProperty(listener)))
        .matches("test-env-mod-consortia-keycloak-\\d+\\.\\d+\\.\\d+(-SNAPSHOT)?-group"));
  }

  private static String groupIdProperty(String listener) {
    return "folio.kafka.listener." + listener + ".group-id";
  }
}
