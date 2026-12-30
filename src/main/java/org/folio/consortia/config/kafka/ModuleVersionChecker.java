package org.folio.consortia.config.kafka;

import org.apache.commons.lang3.StringUtils;
import org.springframework.boot.autoconfigure.condition.ConditionalOnProperty;
import org.springframework.core.env.Environment;
import org.springframework.stereotype.Component;

import jakarta.annotation.PostConstruct;
import lombok.RequiredArgsConstructor;

@Component
@RequiredArgsConstructor
@ConditionalOnProperty(prefix = "folio.kafka.tenant-filter", name = "enabled", havingValue = "true")
public class ModuleVersionChecker {

  static final String MODULE_VERSION = "MODULE_VERSION";

  private final Environment environment;

  @PostConstruct
  void check() {
    if (StringUtils.isBlank(environment.getProperty(MODULE_VERSION))) {
      throw new IllegalStateException(MODULE_VERSION + " must be set to the exact module version, the same as "
        + "in the sidecar, when the Kafka tenant filter is enabled");
    }
  }
}
