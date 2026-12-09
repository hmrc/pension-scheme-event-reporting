import sbt.*

object AppDependencies {

  private val featureToggleClientVersion = "2.5.0"
  private val bootstrapVersion = "10.9.0"
  val compile: Seq[ModuleID] = Seq(
    "uk.gov.hmrc"                   %% "bootstrap-backend-play-30"            % bootstrapVersion,
    "uk.gov.hmrc"                   %% "mongo-feature-toggles-client-play-30" % featureToggleClientVersion,
    ("com.github.java-json-tools"   % "json-schema-validator"              % "2.2.14").exclude("org.mozilla", "rhino"),
    "org.mozilla"                   % "rhino"                              % "1.7.15.1",
    "com.fasterxml.jackson.module"  %% "jackson-module-scala"                 % "2.23.0",
    "uk.gov.hmrc"                   %% "domain-play-30"                       % "13.0.0"
  )

  val test: Seq[ModuleID] = Seq(
    "uk.gov.hmrc"             %% "bootstrap-test-play-30"                     % bootstrapVersion            % Test,
    "uk.gov.hmrc"             %% "mongo-feature-toggles-client-test-play-30"  % featureToggleClientVersion  % Test,
    "com.vladsch.flexmark"    %  "flexmark-all"                               % "0.64.8"                    % Test,
    "org.scalatest"           %% "scalatest"                                  % "3.2.20"                    % Test,
    "org.scalatestplus.play"  %% "scalatestplus-play"                         % "7.0.2"                     % Test,
    "org.scalatestplus"       %% "mockito-4-6"                                % "3.2.15.0"                  % Test,
    "org.scalatestplus"       %% "scalacheck-1-17"                            % "3.2.18.0"                  % Test
  )

  def apply(): Seq[ModuleID] = compile ++ test
}
