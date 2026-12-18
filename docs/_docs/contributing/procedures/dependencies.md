---
layout: doc-page
title: Changing Dependencies
---

The artifacts the build depends on are pinned in `project/dependencies.lock`: every artifact resolved by the projects
of the build and by its sbt plugins is listed there, with its version and its SHA-1 and SHA-256 hashes.

## Why dependencies are pinned

We resolve dependencies from Maven Central, and, as it rate-limits the CI at times, from
[Google's mirror of it](https://storage-download.googleapis.com/maven-central/index.html) when it fails us.
Maven Central is where the artifacts are published, and the repository we trust. The mirror is a copy of it
which is not an officially supported Google product, and resolvers only check an artifact against the checksum
of the repository it comes from. So nothing would tell us if the mirror, by mistake or because it was compromised,
served an artifact which is not the one of Maven Central. That artifact would then run in our builds, including
the ones of the releases: the compiler and the sbt plugins of the build are among the dependencies.

The lock file closes that gap: its hashes are checked against the checksums published on Maven Central when it
changes, and an artifact is only used if it has the hashes of the lock file, whichever repository it was
downloaded from. It also means that an artifact replaced after it was pinned would be noticed, on the mirror, in
a cache of the CI or on Maven Central itself.

It does not protect against an artifact which was already malicious when it was published and pinned: bumping
a dependency is still a matter of trusting its publisher.

## When the hashes are checked

- Whenever sbt resolves the dependencies of a project (`update`), and when the build is loaded for its sbt plugins:
  the build fails if an artifact does not have the hashes of the lock file. This happens locally and in every CI job,
  including the release ones. An artifact which is not in the lock file only gets a warning there, so that
  dependencies can be changed locally.
- On the CI, for every pull request: `dependencyLockCheck` fails unless the resolved artifacts are exactly the ones
  of the lock file, so an artifact which is not pinned can't be merged. When the lock file changes,
  `dependencyLockVerify` also checks its hashes against the checksums published on Maven Central.

So the lock file has to be updated whenever a dependency is added, removed or bumped. This includes the sbt plugins
(`project/plugins.sbt`), the versions in `project/Dependencies.scala`, and the reference compiler, Scala 2 and
Scala.js versions.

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

## When a check fails

```bash
sbt dependencyLockCheck
```

checks that the artifacts sbt resolves are exactly the ones of the lock file, without asking Maven Central.

- An artifact is missing from the lock file, or is listed there but no longer resolved:
  update the lock file as described above.
- An artifact does not have the hashes of the lock file (which also fails `update`): it is not the one that was
  pinned. Do not update the lock file to make this pass without understanding where the difference comes from.
  The message gives the file: compare its checksum with the one published on Maven Central, and delete it from
  the cache if it is a corrupted download.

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
