# Digital Judaica Done Right :)

![](https://github.com/opentorah/opentorah/workflows/CI/badge.svg)
[![Maven Central](https://img.shields.io/maven-central/v/org.opentorah/opentorah-core)](https://central.sonatype.com/artifact/org.opentorah/opentorah-core)
[![Maven Central](https://img.shields.io/maven-central/v/org.opentorah/opentorah-texts)](https://central.sonatype.com/artifact/org.opentorah/opentorah-texts)

[Writings](http://www.opentorah.org) on the subject.


## Modules ##

- **core** (`opentorah-core`) — Rambam's arithmetic and astronomical calendar, mixed-radix numbers, angles.
  See [README-calendar.md](README-calendar.md).
- **texts** (`opentorah-texts`) — Tanach structure, rites (`Custom`), Torah and haftarah readings,
  Rambam learning schedules. Tanach, Mishneh Torah and Sefer HaMitzvos are Stores.
- **docs** — papers (calendar, dream, typesetting) and the [www.opentorah.org](http://www.opentorah.org) site,
  built with [Podval Site Publisher](https://github.com/dubinsky/site-publisher) and deployed by GitHub Actions.

Related sites, not built from this repository:

- [www.chumashquestions.org](https://www.chumashquestions.org) — Rabbi Wichnin's Chumash Questions;
- [www.alter-rebbe.org](https://www.alter-rebbe.org) — archive of early Chabad documents.

## Build ##

```shell
./gradlew build
./gradlew :docs:generateSite
./gradlew :docs:serveSite
```

`:docs:generateSite` runs `generateTables` first and writes `docs/_site` (GitHub Pages).
