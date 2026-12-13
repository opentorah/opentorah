# opentorah.org

Gradle project names are `opentorah-core` and `opentorah-texts`.
`:core:` and `:texts:` do not resolve.
The root project has no test task.
`:opentorah-core:test` and `:opentorah-texts:test` are the subproject test tasks.
This repo's gate is `./gradlew check`.
That runs the subproject checks.
`:docs:check` depends on `:docs:generateSite`, which depends on `generateTables`.
The pull-request workflow runs `./gradlew build -x :docs:generateSite` and does not print PDFs.
Master requires a pull request.
A direct push can still be accepted.
That bypass is not how changes land.
