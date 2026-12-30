package org.folio.consortia.config.kafka;

import static org.assertj.core.api.Assertions.assertThat;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;
import org.springframework.boot.test.context.runner.ApplicationContextRunner;

class ModuleVersionCheckerTest {

  private static final String FILTER_ENABLED = "folio.kafka.tenant-filter.enabled=true";
  private static final String FILTER_DISABLED = "folio.kafka.tenant-filter.enabled=false";

  private final ApplicationContextRunner contextRunner = new ApplicationContextRunner()
    .withUserConfiguration(ModuleVersionChecker.class);

  @Test
  void shouldNotStartWhenTenantFilterIsEnabledAndModuleVersionIsMissing() {
    contextRunner.withPropertyValues(FILTER_ENABLED)
      .run(context -> assertThat(context).getFailure().rootCause()
        .isInstanceOf(IllegalStateException.class)
        .hasMessageContaining("MODULE_VERSION must be set"));
  }

  @ParameterizedTest
  @ValueSource(strings = {"", " "})
  void shouldNotStartWhenTenantFilterIsEnabledAndModuleVersionIsBlank(String moduleVersion) {
    contextRunner.withPropertyValues(FILTER_ENABLED, "MODULE_VERSION=" + moduleVersion)
      .run(context -> assertThat(context).hasFailed());
  }

  @Test
  void shouldStartWhenTenantFilterIsEnabledAndModuleVersionIsSet() {
    contextRunner.withPropertyValues(FILTER_ENABLED, "MODULE_VERSION=1.1.0-SNAPSHOT.12")
      .run(context -> assertThat(context).hasNotFailed());
  }

  @Test
  void shouldStartWithoutModuleVersionWhenTenantFilterIsDisabled() {
    contextRunner.withPropertyValues(FILTER_DISABLED)
      .run(context -> assertThat(context).hasNotFailed().doesNotHaveBean(ModuleVersionChecker.class));
  }
}
