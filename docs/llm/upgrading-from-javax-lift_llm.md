# Upgrading from javax Lift (LLM copy)

LLM-oriented parallel of `docs/upgrading-from-javax-lift.md` — the
troubleshooting recipe for the javax-to-jakarta upgrade.

- `NoClassDefFoundError: javax/servlet/...` at boot: a javax-era Lift jar or
  addon is on the classpath of a jakarta application. Every Lift module and
  addon must come from the same line.
- `NoClassDefFoundError: jakarta/servlet/...`: the jakarta Lift line runs in
  a javax container. Move to Jetty 12 (ee9 environment for Servlet 5.0),
  Tomcat 10.0+.
- `IllegalStateException: No multipart config for servlet` on upload: add
  `<multipart-config>` to the `<servlet>` (or
  `registration.setMultipartConfig(...)`) with limits at or below
  `LiftRules.maxMimeFileSize` / `LiftRules.maxMimeSize`; `getParts()`
  requires it and parses the whole body before Lift sees it, so a bare
  `<multipart-config/>` (`-1`, unbounded) loses the early size protection
  commons-fileupload provided. Lift still rejects a declared `Content-Length`
  above `LiftRules.maxMimeSize` before `getParts()`.
- Upload progress listeners no longer fire: `LiftRules.progressListener` and
  `LiftSession.progressListener` are deprecated as of 3.6.0 — the container's
  `getParts()` has no progress callback. Report progress from the client or a
  request wrapper instead.
- `web.xml` parse errors: the descriptor must use the Jakarta EE namespace
  and version 5.0 schema.
- Detecting a jar's line: its pom carries `javax.servlet:javax.servlet-api`
  (javax) or `jakarta.servlet:jakarta.servlet-api` (jakarta); in bytecode,
  `javax/servlet/...` references under
  `net/liftweb/http/provider/servlet` mean the javax line.
- One line per application classloader; upgrade all Lift modules in
  lockstep.
