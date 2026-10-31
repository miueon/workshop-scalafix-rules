# Project: workshop-scalafix-rules
1. Position: Standalone canonical Scalafix rule artifact compiled with Scala 2.13 and published locally as `local.workshop:workshop-scalafix-rules_2.13`.
2. Logic: Provide repo-specific lint rule implementations used by Scala 3 projects via project-local `.scalafix.conf` entries such as `"class:fix.*"`.
3. Constraint: Rule implementations are shared; lint policy remains consumer-local. Keep rules warnings-first, avoid style-invasive rewrites, and keep logic pure/configuration-driven.

## Usage

- Run tests with `just test`.
- Publish an immutable local release through `just publish-local`. Bump `ThisBuild / version` before publishing another rule change; direct `sbt publishLocal` bypasses the guard and is unsupported.
- Consumers add `"local.workshop" % "workshop-scalafix-rules_2.13" % "0.1.0"` to `scalafixDependencies`.
- Consumers run `scripts/check-version-parity.sh <consumer-project-root>` before Scalafix so both their sbt-scalafix runtime and artifact coordinate match this release.
- After publishing, stop any warm consumer sbt server before validating `scalafixAll --check`.

## Rule Escape Hatches

- A repo smell rule may intentionally exempt framework-native boundary code when the "smell" is false in that context.
- Example:
  - Scala.js facades extending `js.Object` or `js.Any` are allowed to stay thin when they model the JavaScript API directly.
  - That exemption belongs in the rule logic, not in reviewer folklore.
- Every escape hatch must ship with regression coverage:
  - one positive case that still reports the real smell
  - one negative case that proves the framework-native shape is skipped intentionally
- Keep the exemption narrow and name the owning rule explicitly in comments or tests when the rationale is not obvious.

## Member list
- `src/main/scala/fix/LintMetrics.scala`
- `src/main/scala/fix/NamedFunctionTypeParams.scala`
- `src/main/scala/fix/NoBooleanFlagState.scala`
- `src/main/scala/fix/NoCollectionHeadTailLastInit.scala`
- `src/main/scala/fix/NoDigitSuffix.scala`
- `src/main/scala/fix/NoEitherStringApi.scala`
- `src/main/scala/fix/NoErrorToOptionSwallowing.scala`
- `src/main/scala/fix/NoFullyQualifiedNames.scala`
- `src/main/scala/fix/NoJsNativeCastOutsideCompanion.scala`
- `src/main/scala/fix/NoPublicThinWrapper.scala`
- `src/main/scala/fix/NoServiceAlgebraSummoner.scala`
- `src/main/scala/fix/NoServiceTraitContextBounds.scala`
- `src/main/scala/fix/NoSilentDefaultOnError.scala`
- `src/main/scala/fix/NoStdlibOptionEither.scala`
- `src/main/scala/fix/NoSingleUsePassthroughHelper.scala`
- `src/main/scala/fix/PreferEnumForSimpleAdt.scala`
- `src/main/scala/fix/RepoLintRuleSupport.scala`
- `src/test/scala/fix/LintMetricsSuite.scala`
- `src/test/scala/fix/NamedFunctionTypeParamsSuite.scala`
- `src/test/scala/fix/NoBooleanFlagStateSuite.scala`
- `src/test/scala/fix/NoCollectionHeadTailLastInitSuite.scala`
- `src/test/scala/fix/NoEitherStringApiSuite.scala`
- `src/test/scala/fix/NoErrorToOptionSwallowingSuite.scala`
- `src/test/scala/fix/NoFullyQualifiedNamesSuite.scala`
- `src/test/scala/fix/NoJsNativeCastOutsideCompanionSuite.scala`
- `src/test/scala/fix/NoPublicThinWrapperSuite.scala`
- `src/test/scala/fix/NoServiceAlgebraSummonerSuite.scala`
- `src/test/scala/fix/NoServiceTraitContextBoundsSuite.scala`
- `src/test/scala/fix/NoSilentDefaultOnErrorSuite.scala`
- `src/test/scala/fix/NoStdlibOptionEitherSuite.scala`
- `src/test/scala/fix/NoSingleUsePassthroughHelperSuite.scala`
- `src/test/scala/fix/PreferEnumForSimpleAdtSuite.scala`
- `src/test/scala/scalafix/v1/SemanticDocBridge.scala`

! Trigger: Once this folder's files are added|deleted or the arch is refactored, pls update this md rightly
