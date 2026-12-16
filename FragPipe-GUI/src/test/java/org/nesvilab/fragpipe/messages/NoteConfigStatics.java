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

package org.nesvilab.fragpipe.messages;

import java.lang.reflect.Field;
import java.lang.reflect.Modifier;
import java.util.HashMap;
import java.util.List;
import java.util.Map;
import org.junit.rules.ExternalResource;
import org.nesvilab.fragpipe.api.Bus;

/**
 * The notes of MSFragger, IonQuant, diaTracer, FragDIA, FragNovo and FragCast keep their state in
 * static fields, so building one changes what every later reader sees. This rule puts back whatever
 * was there before each test. It also puts back the sticky note of FragDIA, FragNovo and FragCast on
 * the bus, which the panels that use them read when they are built: one a test left behind would
 * grey them out in every later test.
 */
public final class NoteConfigStatics extends ExternalResource {

  private static final List<Class<?>> NOTES = List.of(NoteConfigMsfragger.class, NoteConfigIonQuant.class,
      NoteConfigDiaTracer.class, NoteConfigFragDia.class, NoteConfigFragNovo.class, NoteConfigFragCast.class);
  private static final List<Class<?>> STICKY = List.of(NoteConfigFragDia.class, NoteConfigFragNovo.class,
      NoteConfigFragCast.class);

  private final Map<Field, Object> saved = new HashMap<>();
  private final Map<Class<?>, Object> savedSticky = new HashMap<>();

  @Override
  protected void before() throws IllegalAccessException {
    for (Class<?> c : NOTES) {
      for (Field f : c.getDeclaredFields()) {
        if (Modifier.isStatic(f.getModifiers()) && !Modifier.isFinal(f.getModifiers())) {
          saved.put(f, f.get(null));
        }
      }
    }
    for (Class<?> c : STICKY) {
      savedSticky.put(c, Bus.getStickyEvent(c));
    }
  }

  @Override
  protected void after() {
    for (Map.Entry<Field, Object> e : saved.entrySet()) {
      try {
        e.getKey().set(null, e.getValue());
      } catch (IllegalAccessException ex) {
        throw new IllegalStateException("Could not restore " + e.getKey(), ex);
      }
    }
    for (Map.Entry<Class<?>, Object> e : savedSticky.entrySet()) {
      if (Bus.getStickyEvent(e.getKey()) == e.getValue()) {
        continue;
      }
      if (e.getValue() == null) {
        Bus.removeStickyEvent(e.getKey());
      } else {
        Bus.postSticky(e.getValue());
      }
    }
  }
}
