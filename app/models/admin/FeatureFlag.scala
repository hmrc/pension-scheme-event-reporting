/*
 * Copyright 2026 HM Revenue & Customs
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package models.admin

import models.enumeration.ApiType
import models.enumeration.ApiType.*
import uk.gov.hmrc.mongoFeatureToggles.model.FeatureFlagName

enum FeatureFlag(api: ApiType) extends FeatureFlagName {

  override val name: String = s"api-${api.toString}-hip-migration-toggle"

  case Api1537HipMigrationToggle extends FeatureFlag(Api1537)
  case Api1557HipMigrationToggle extends FeatureFlag(Api1557)
  case Api1826HipMigrationToggle extends FeatureFlag(Api1826)
  case Api1827HipMigrationToggle extends FeatureFlag(Api1827)
  case Api1828HipMigrationToggle extends FeatureFlag(Api1828)
  case Api1829HipMigrationToggle extends FeatureFlag(Api1829)
  case Api1830HipMigrationToggle extends FeatureFlag(Api1830)
  case Api1831HipMigrationToggle extends FeatureFlag(Api1831)
  case Api1832HipMigrationToggle extends FeatureFlag(Api1832)
  case Api1833HipMigrationToggle extends FeatureFlag(Api1833)
  case Api1834HipMigrationToggle extends FeatureFlag(Api1834)
}

export FeatureFlag.*