/*
 * This file is part of FragPipe.
 *
 * FragPipe is free software: you can redistribute it and/or modify
 * it under the terms of the GNU General Public License as published by
 * the Free Software Foundation, either version 3 of the License, or
 * (at your option) any later version.
 *
 * FragPipe is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with FragPipe. If not, see <https://www.gnu.org/licenses/>.
 */

package org.nesvilab.fragpipe.tools.msbooster;

import static org.junit.Assert.assertTrue;
import static org.junit.Assert.fail;

import java.lang.reflect.Method;
import java.net.URL;
import java.net.URLClassLoader;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import org.junit.Test;
import org.nesvilab.fragpipe.FragpipeLocations;
import org.nesvilab.fragpipe.FragpipeLocations.VersionedTool;
import org.nesvilab.fragpipe.cmd.CmdMSBooster;
import org.nesvilab.fragpipe.cmd.ToolingUtils;

/**
 * Every model the Koina box offers is one the MSBooster FragPipe runs knows, as a model of what its combo
 * predicts: MSBooster's {@code koinaclasses.KoinaModelRegistry.find} returns a spec for each value of
 * {@link MSBoosterPanel#RT_MODELS}, {@link MSBoosterPanel#SPECTRA_MODELS} and {@link MSBoosterPanel#IM_MODELS},
 * of kind RT, MS2 and IM respectively. A model the GUI offers that MSBooster does not know stops the run at
 * MSBooster.
 * <p>
 * The jar is the MSBooster in tools/, found as {@link CmdMSBooster} finds it, which {@code gradlew fetchTools}
 * puts there. {@code -Dmsbooster.jar=<path>} names another jar, such as one built from a branch before it is
 * pinned: {@code gradlew test -Dmsbooster.jar=<path> --tests *MSBoosterJarRegistryTest}. The jar is loaded with
 * the batmass-io of tools/lib, the class path MSBooster runs with, in a class loader whose parent is the platform
 * class loader, so none of FragPipe's classes or libraries stand in for MSBooster's.
 */
public class MSBoosterJarRegistryTest {

  /** The system property that names an MSBooster jar to check instead of the one in tools/. */
  static final String JAR_PROPERTY = "msbooster.jar";
  static final String REGISTRY_CLASS = "koinaclasses.KoinaModelRegistry";
  static final String PREDATES_REGISTRY =
      "MSBooster in tools/ predates the Koina model registry; pin a newer MSBooster";

  @Test
  public void everyOfferedModelIsAKoinaModelOfItsKind() throws Exception {
    final Path tools = FragpipeLocations.get().getDirTools();
    final Path msbooster = msboosterJar(tools);
    final Path batmassIo = batmassIoJar(tools);

    final URL[] classpath = {msbooster.toUri().toURL(), batmassIo.toUri().toURL()};
    try (URLClassLoader loader = new URLClassLoader(classpath, ClassLoader.getPlatformClassLoader())) {
      final Class<?> registry;
      try {
        registry = Class.forName(REGISTRY_CLASS, true, loader);
      } catch (ClassNotFoundException e) {
        fail(predatesRegistry(msbooster));
        return;
      } catch (LinkageError e) {
        // the registry is to load on its own, without MSBooster having run, as this test and FragPipe load it
        throw new AssertionError(REGISTRY_CLASS + " in " + msbooster + " does not load on its own: " + e, e);
      }
      final Method find = registry.getMethod("find", String.class);

      final List<String> problems = new ArrayList<>();
      checkKinds(find, "RT_MODELS", MSBoosterPanel.RT_MODELS, "RT", problems);
      checkKinds(find, "SPECTRA_MODELS", MSBoosterPanel.SPECTRA_MODELS, "MS2", problems);
      checkKinds(find, "IM_MODELS", MSBoosterPanel.IM_MODELS, "IM", problems);
      checkKinds(find, "RT_CHOICES", withoutFragCast(MSBoosterPanel.RT_CHOICES), "RT", problems);
      checkKinds(find, "SPECTRA_CHOICES", withoutFragCast(MSBoosterPanel.SPECTRA_CHOICES), "MS2", problems);
      checkKinds(find, "IM_CHOICES", withoutFragCast(MSBoosterPanel.IM_CHOICES), "IM", problems);
      assertTrue("In " + msbooster + ":\n" + String.join("\n", problems), problems.isEmpty());
    }
  }

  /**
   * Every candidate of a search for the best model, FragCast included, is a name MSBooster's search
   * takes: {@code bestmodelsearch.ModelCollectionDecider} looks each one up, lowercased, in
   * {@code allconstants.LowercaseModelMapper} and stops the run on a name it does not find.
   */
  @Test
  public void everyCandidateIsANameMSBoostersSearchTakes() throws Exception {
    final Path tools = FragpipeLocations.get().getDirTools();
    final Path msbooster = msboosterJar(tools);
    final Path batmassIo = batmassIoJar(tools);

    final URL[] classpath = {msbooster.toUri().toURL(), batmassIo.toUri().toURL()};
    try (URLClassLoader loader = new URLClassLoader(classpath, ClassLoader.getPlatformClassLoader())) {
      final Class<?> mapperClass;
      try {
        mapperClass = Class.forName(MAPPER_CLASS, true, loader);
      } catch (ClassNotFoundException e) {
        fail(MAPPER_CLASS + " is not in " + msbooster);
        return;
      }
      final Object mapper = mapperClass.getConstructor().newInstance();
      final Map<?, ?> lowercaseToModel = (Map<?, ?>) mapperClass.getMethod("getLowercaseToModel").invoke(mapper);

      final List<String> problems = new ArrayList<>();
      for (Map<String, String> candidates : List.of(
          MSBoosterPanel.RT_CHOICES, MSBoosterPanel.SPECTRA_CHOICES, MSBoosterPanel.IM_CHOICES)) {
        for (String model : candidates.values()) {
          if (!lowercaseToModel.containsKey(model.toLowerCase(Locale.ROOT))) {
            problems.add(model + " is not a name of " + MAPPER_CLASS);
          }
        }
      }
      assertTrue("In " + msbooster + ":\n" + String.join("\n", problems), problems.isEmpty());
    }
  }

  static final String MAPPER_CLASS = "allconstants.LowercaseModelMapper";

  /** The Koina candidates: FragCast, which runs on this machine, is no model of the registry. */
  private static Map<String, String> withoutFragCast(Map<String, String> candidates) {
    final Map<String, String> koina = new LinkedHashMap<>(candidates);
    koina.remove(MSBoosterPanel.MODEL_FRAGCAST);
    return koina;
  }

  /**
   * Why this test fails on a jar without the registry, naming the jar: one in tools/ is to be pinned anew, one
   * {@code -Dmsbooster.jar} names is to be built from a branch that has the registry.
   */
  static String predatesRegistry(Path jar) {
    if (namedJar() != null) {
      return "The MSBooster jar named by -D" + JAR_PROPERTY + " (" + jar + ") predates the Koina model registry;"
          + " build it from a branch that has it";
    }
    return PREDATES_REGISTRY + " (" + jar + ")";
  }

  /** The path {@code -Dmsbooster.jar} gives, or null if it gives none. */
  private static String namedJar() {
    final String property = System.getProperty(JAR_PROPERTY);
    return property == null || property.isBlank() ? null : property;
  }

  /** Adds a line to {@code problems} for each model of {@code models} that is not a spec of {@code kind}. */
  private static void checkKinds(Method find, String mapName, Map<String, String> models, String kind,
      List<String> problems) throws Exception {
    for (Map.Entry<String, String> e : models.entrySet()) {
      final String model = e.getValue();
      final String where = model + " (MSBoosterPanel." + mapName + ", shown as \"" + e.getKey() + "\")";
      final Object spec = find.invoke(null, model);
      if (spec == null) {
        problems.add(where + " is not a model of " + REGISTRY_CLASS);
        continue;
      }
      final Object specKind = spec.getClass().getMethod("kind").invoke(spec);
      final String found = specKind == null ? null : ((Enum<?>) specKind).name();
      if (!kind.equals(found)) {
        problems.add(where + " is a model of kind " + found + ", not " + kind);
      }
    }
  }

  /** The jar {@code -Dmsbooster.jar} names, else the highest MSBooster-*.jar in tools/supporting/msbooster. */
  private static Path msboosterJar(Path tools) {
    final String property = namedJar();
    if (property != null) {
      final Path jar = Paths.get(property).toAbsolutePath().normalize();
      if (!Files.isRegularFile(jar)) {
        fail("-D" + JAR_PROPERTY + " names " + jar + ", which is not a file.");
      }
      return jar;
    }

    requireTools(tools);
    final String pattern = CmdMSBooster.JAR_MSBOOSTER_NAME;
    final String inTools = pattern.substring(pattern.indexOf('/') + 1);
    final VersionedTool jar = FragpipeLocations.locateVersioned(tools, inTools);
    if (jar == null) {
      fail("No " + inTools + " in " + tools + ". Run gradlew fetchTools, which puts the MSBooster components.json"
          + " pins there, or name a jar with -D" + JAR_PROPERTY + "=<path>.");
    }
    return jar.path;
  }

  /** tools/lib holds the batmass-io that the packages put in the installation's lib/, beside MSBooster. */
  private static Path batmassIoJar(Path tools) {
    requireTools(tools);
    final VersionedTool jar = FragpipeLocations.locateVersioned(tools, ToolingUtils.BATMASS_IO_JAR);
    if (jar == null) {
      fail("No " + ToolingUtils.BATMASS_IO_JAR + " in " + tools + ". Run gradlew fetchTools, which puts the"
          + " batmass-io components.json pins there.");
    }
    return jar.path;
  }

  private static void requireTools(Path tools) {
    if (!Files.isDirectory(tools)) {
      fail(tools + " does not exist. Run gradlew fetchTools, which puts the tools components.json pins there.");
    }
  }
}
