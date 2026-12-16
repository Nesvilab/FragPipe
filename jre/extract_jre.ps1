# Builds openjdk17-jre (the JRE bundled in the Windows release) from a Microsoft Build of OpenJDK 17 for Windows x64:
# the folder an MSI install makes under C:\Program Files\Microsoft\, or the jdk-* folder of the unpacked zip. Run it
# from jre\ after deleting the old openjdk17-jre. The current openjdk17-jre comes from
# microsoft-jdk-17.0.21.1-1-windows-x64.zip (17.0.21.1+2-LTS, the Nov-2026 CPU re-spin that fixes CVE-2026-114938).
param(
  [Parameter(Mandatory)][string]$JDK
)

$excludeExact = @(
  "jdk.compiler",
  "jdk.javadoc",
  "jdk.jdeps",
  "jdk.jlink",
  "jdk.jpackage",
  "jdk.jshell",
  "jdk.jartool",
  "jdk.editpad",
  "jdk.hotspot.agent",
  "jdk.jcmd",
  "jdk.jconsole",
  "jdk.jdi",
  "jdk.jdwp.agent",
  "jdk.jfr",
  "jdk.management.jfr",
  "jdk.internal.jvmstat",
  "jdk.jstatd",
  "jdk.attach"
)

$mods = (
  Get-ChildItem "$JDK\jmods\*.jmod" |
    ForEach-Object { $_.BaseName } |
    Where-Object {
      $_ -notlike "jdk.incubator.*" -and
      $_ -notin $excludeExact
    } |
    Sort-Object
) -join ","

& "$JDK\bin\jlink.exe" `
  --module-path "$JDK\jmods" `
  --add-modules $mods `
  --output ".\openjdk17-jre" `
  --strip-debug `
  --no-header-files `
  --no-man-pages