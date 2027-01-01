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

- Whenever sbt resolves the dependencies of a project (`update`): the build fails if an artifact is not in the lock
  file, or does not have its hashes. This happens locally and in every CI job, including the release ones.
  The SemanticDB plugins which Metals adds to the projects (`com.sourcegraph:semanticdb-javac` and
  `org.scalameta:semanticdb-scalac`) only get a warning when they are not in the lock file, as the CI does not have them.
- When the build is loaded, for its sbt plugins: the build fails if an artifact of a plugin does not have the hashes
  of the lock file. A plugin which is not in the lock file only gets a warning, as IDEs and contributors add their
  own (e.g. `project/metals.sbt`, `project/local-plugins.sbt`).
- On the CI, for every pull request: `dependencyLockCheck` fails unless the resolved artifacts, the ones of the
  plugins included, are exactly the ones of the lock file. When the lock file changes, `dependencyLockVerify` also
  checks its hashes against the checksums published on Maven Central.

So the lock file has to be updated whenever a dependency is added, removed or bumped. This includes the sbt plugins
(`project/plugins.sbt`), the versions in `project/Dependencies.scala`, and the reference compiler, Scala 2 and
Scala.js versions.

## Updating the lock file

After changing a dependency, sbt fails to resolve it until the lock file is regenerated:

```bash
sbt dependencyLockWrite
```

This is the only way to resolve an artifact which is not pinned yet. Then check the hashes of the lock file against
the checksums published on Maven Central:

```bash
sbt dependencyLockVerify
```

Commit `project/dependencies.lock` along with the change. Have a look at its diff: it should only show the artifacts
you meant to change, and their transitive dependencies.

`dependencyLockWrite` fails, rather than pin them, while the build has sbt plugins of your own setup, which the CI
does not have. Run it without the ones it lists:

- global plugins (e.g. in `~/.sbt/1.0/plugins`): start sbt with `-Dsbt.global.plugins=<an empty directory>`,
- sbt files added with `--addPluginSbtFile`, as IDEs do: run sbt from a terminal,
- sbt files of `project/` which git does not track (e.g. `project/metals.sbt`, `project/local-plugins.sbt`): move
  them out of the way.

The lock file is not meant to be edited by hand.

The CI also tests the sbt bridge against compiler-interface 2.x, which is set with the `SBT_COMPILER_INTERFACE_VERSION`
environment variable. The artifacts it adds are pinned in `project/dependencies-compiler-interface-2.lock`, which
only needs updating when that version changes, by running the commands above with the variable set.

## When a check fails

```bash
sbt dependencyLockCheck
```

checks that the artifacts sbt resolves are exactly the ones of the lock file, without asking Maven Central.

- An artifact is missing from the lock file (which also fails `update`), or is listed there but no longer resolved:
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

`project/scripts/dependencyLockCmdTests` checks, with sbt, that `dependencyLockWrite` does not pin the sbt plugins of
a contributor's own setup.
