# Upgrading from javax Lift

Troubleshooting recipe for moving an application from the javax servlet line
of Lift to the jakarta line. The full change list is in
[Migrating Lift from javax.servlet to jakarta.servlet](migration/javax-to-jakarta.adoc).

## Symptom: `NoClassDefFoundError: javax/servlet/...` at boot

A javax-era Lift jar is on the classpath of a jakarta application, or a
third-party addon built against the javax line is. Every Lift module and
every addon must come from the same line. Detect it: list your dependencies
and look for `net.liftweb` artifacts (and lift-based addons) that predate the
jakarta line; the classpath must not mix them.

## Symptom: `NoClassDefFoundError: jakarta/servlet/...` in a javax container

The jakarta Lift line is running inside a javax-line container (Jetty 9,
Tomcat 9 or earlier). Move to a jakarta container: Jetty 12 (ee9
environment for Servlet 5.0), Tomcat 10.0+.

## Symptom: `IllegalStateException: No multipart config for servlet` on upload

Lift ingests uploads through the container's `getParts()`, which the
container serves only when the request's servlet carries multipart
configuration. Add `<multipart-config>` to your `<servlet>` in `web.xml`
(or `registration.setMultipartConfig(...)` for programmatic registration).
This is new: commons-fileupload (used before the migration) bypassed the
container and needed none.

Set the multipart limits at or below `LiftRules.maxMimeFileSize` and
`LiftRules.maxMimeSize` (`<max-file-size>` / `<max-request-size>`).
The container parses and stores the body before Lift sees a part, so a bare
`<multipart-config/>` or `new MultipartConfigElement("")` — which mean `-1`,
unbounded — removes the early size protection that commons-fileupload
provided while streaming.

## Symptom: upload progress callbacks stopped firing

commons-fileupload reported upload progress while it streamed the body;
multipart uploads now go through the container's `getParts()`, which has no
progress callback. `LiftRules.progressListener` and
`LiftSession.progressListener` are deprecated as of 3.6.0 and are never
called. Remove them from your application and, if you need upload progress,
report it from the client (for example an XHR upload-progress handler) or from
a request wrapper around the container's own upload API.

## Symptom: `web.xml` parse errors after the upgrade

The deployment descriptor must declare the Jakarta EE namespace and version
5.0 schema — see the example in
[migration/javax-to-jakarta.adoc](migration/javax-to-jakarta.adoc). The
javax-era schemas (`http://java.sun.com/xml/ns/javaee/...`) belong to the old
line.

## Detecting which line a jar was built against

A Lift jar's servlet line is visible in its dependencies: the javax line
carries `javax.servlet:javax.servlet-api`, the jakarta line
`jakarta.servlet:jakarta.servlet-api`. For a jar without its pom at hand,
inspect the bytecode: `javax/servlet/...` references inside
`net/liftweb/http/provider/servlet` mean the javax line.

## The two lines cannot be mixed

`javax.servlet` and `jakarta.servlet` classes are distinct types: an
application classloader that sees both lines fails at the seam (linkage
errors in the provider layer). Keep one line per application; upgrade all
Lift modules in lockstep (they release together).
