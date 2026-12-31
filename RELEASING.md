# Releasing validazio

This checklist prepares a release without publishing it automatically.

**Current status:** the public registry has not been selected and version `0.4.8` is not published. Do not publish until the destination and its requirements are confirmed.

## Prepare a version

- Confirm the target registry and check its current publishing requirements.
- Update `ThisBuild / version` in `build.sbt` and the dependency version in `README.md` to the same release version.
- Review the `LICENSE` and confirm that the `core` POM metadata still describes the approved MIT license and project details.

## Validate the package

Run the same checks as CI:

```text
sbt test
sbt scalafmtCheckAll
sbt 'core/package' 'core/makePom'
```

Before release, inspect the generated `validazio_3-<version>.jar` and matching POM under `target`. Confirm the group ID, artifact name, version, Scala compatibility, MIT license, project URL, and SCM details. Confirm that `root` and `examples` remain skipped for publishing; only `core` is the library artifact.

## Publish only after approval

- Do not publish while the registry is undecided. Once selected, follow that registry's official setup and publishing instructions and confirm the destination before sending anything.
- Configure any required credentials outside the repository; do not add credentials or automatic publishing to CI as part of this checklist.
- Perform publication only as a separate, explicitly approved action, targeting `core` and following the selected registry's requirements.