---
layout: doc-page
title: Changing Dependencies
---

The artifacts the build depends on are pinned in `project/dependencies.lock`: every artifact resolved by the projects
of the build and by its sbt plugins is listed there, with its version and its SHA-1 and SHA-256 hashes.
We resolve from Maven Central, and from a mirror of it when Maven Central fails us; the lock file is how we know
that we get the same artifacts either way.

The CI fails when the artifacts sbt resolves are not exactly the ones of the lock file, so the lock file has to be
updated whenever a dependency is added, removed or bumped. This includes the sbt plugins (`project/plugins.sbt`),
the versions in `project/Dependencies.scala`, and the reference compiler, Scala 2 and Scala.js versions.

## Updating the lock file

After changing a dependency, regenerate the lock file:

```bash
sbt dependencyLockWrite
```

Then check the hashes it holds against the checksums published on Maven Central:

```bash
sbt dependencyLockVerify
```

Commit `project/dependencies.lock` along with the change. Have a look at its diff: it should only show the artifacts
you meant to change, and their transitive dependencies.

The lock file is not meant to be edited by hand.

## Checking the lock file

```bash
sbt dependencyLockCheck
```

checks the artifacts sbt resolves against the lock file, without asking Maven Central. It fails when:
- an artifact is missing from the lock file, or is listed there but no longer resolved:
  update the lock file as described above;
- an artifact does not have the hashes of the lock file: it is not the one that was pinned.
  Do not update the lock file to make this pass without understanding where the difference comes from.

The CI runs this check for every pull request, and runs `dependencyLockVerify` when the lock file changes.

## What is not pinned

The lock file only covers what sbt resolves for the projects of the build and for its plugins. It does not cover
sbt itself, the builds of the scripted tests and of the community build, the Scala CLI steps of the CI,
nor the compilers some compilation tests fetch.

## Changing the tasks

The tasks are defined in `project/DependencyLock.scala`, and their logic in `project/DependencyLockFile.scala`,
which has tests:

```bash
scala-cli test project/scripts/dependencyLock.test.scala
```
