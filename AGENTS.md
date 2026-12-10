# opentorah.org

Gradle project names are `opentorah-core` and `opentorah-texts`.
`:core:` and `:texts:` do not resolve.
The root project has no test task.
Tests are `:opentorah-core:test` and `:opentorah-texts:test`.
CI runs `./gradlew build`.
Master requires a pull request.
A direct push can still be accepted.
That bypass is not how changes land.
