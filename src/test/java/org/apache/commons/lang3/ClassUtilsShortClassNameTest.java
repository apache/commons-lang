/*
 * Licensed to the Apache Software Foundation (ASF) under one or more
 * contributor license agreements.  See the NOTICE file distributed with
 * this work for additional information regarding copyright ownership.
 * The ASF licenses this file to You under the Apache License, Version 2.0
 * (the "License"); you may not use this file except in compliance with
 * the License.  You may obtain a copy of the License at
 *
 *      http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package org.apache.commons.lang3;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotSame;
import static org.junit.jupiter.api.Assertions.assertSame;

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.io.InputStream;
import java.lang.reflect.Array;
import java.lang.reflect.Field;
import java.lang.reflect.Method;
import java.nio.charset.StandardCharsets;
import java.util.Set;
import java.util.concurrent.ConcurrentHashMap;
import java.util.function.Supplier;

import org.junit.jupiter.api.Test;

class $trange {
}

/**
 * Tests {@link ClassUtils#getShortClassName(Class)} for <a href="https://issues.apache.org/jira/browse/LANG-1818">LANG-1818</a>
 */
public class ClassUtilsShortClassNameTest extends AbstractLangTest {

    class $Inner {
    }

    class Array$Order {
    }

    class Inner {

        class Ne$ted {
        }
    }

    /**
     * Loads its own copy of the lang3 classes and hides {@code java.lang.ClassValue}.
     */
    private static final class NoClassValueClassLoader extends ClassLoader {

        private final Set<String> loaded = ConcurrentHashMap.newKeySet();

        NoClassValueClassLoader() {
            super(ClassUtilsShortClassNameTest.class.getClassLoader());
        }

        @Override
        protected Class<?> loadClass(final String name, final boolean resolve) throws ClassNotFoundException {
            if ("java.lang.ClassValue".equals(name)) {
                throw new ClassNotFoundException(name);
            }
            if (!name.startsWith(ClassUtils.class.getPackage().getName() + ".")) {
                return super.loadClass(name, resolve);
            }
            synchronized (getClassLoadingLock(name)) {
                Class<?> c = findLoadedClass(name);
                if (c == null) {
                    final byte[] bytes;
                    try (InputStream in = getParent().getResourceAsStream(name.replace('.', '/') + ".class")) {
                        if (in == null) {
                            throw new ClassNotFoundException(name);
                        }
                        bytes = readAllBytes(in);
                    } catch (final IOException e) {
                        throw new ClassNotFoundException(name, e);
                    }
                    c = defineClass(name, bytes, 0, bytes.length);
                    loaded.add(name);
                }
                if (resolve) {
                    resolveClass(c);
                }
                return c;
            }
        }
    }

    private static byte[] readAllBytes(final InputStream in) throws IOException {
        final ByteArrayOutputStream bytes = new ByteArrayOutputStream();
        final byte[] buffer = new byte[8192];
        int n;
        while ((n = in.read(buffer)) != -1) {
            bytes.write(buffer, 0, n);
        }
        return bytes.toByteArray();
    }

    @Test
    void testArrayClassBeforeComponentClass() {
        // Query the array classes before their component class: each class is cached on its own.
        assertEquals(getClass().getSimpleName() + ".Array$Order[][]", ClassUtils.getShortClassName(Array$Order[][].class));
        assertEquals(getClass().getSimpleName() + ".Array$Order[]", ClassUtils.getShortClassName(Array$Order[].class));
        assertEquals(getClass().getSimpleName() + ".Array$Order", ClassUtils.getShortClassName(Array$Order.class));
    }

    @Test
    void testClassUtilsDoesNotReferenceClassValue() throws IOException {
        // ClassUtils must load where ClassValue is missing: only the nested ShortClassNameCache may refer to it.
        final byte[] bytes;
        try (InputStream in = ClassUtils.class.getResourceAsStream("ClassUtils.class")) {
            bytes = readAllBytes(in);
        }
        assertFalse(new String(bytes, StandardCharsets.ISO_8859_1).contains("java/lang/ClassValue"));
    }

    @Test
    void testDeeplyNestedMemberOfAnonymousClass() {
        final Supplier<Class<?>> anonymous = new Supplier<Class<?>>() {

            class Inner$Name {
                class Deep$Name {
                }
            }

            @Override
            public Class<?> get() {
                return Inner$Name.Deep$Name.class;
            }
        };
        final Class<?> deep = anonymous.get();
        final String expected = ClassUtils.getShortClassName(anonymous.getClass()) + ".Inner$Name.Deep$Name";
        assertEquals(expected, ClassUtils.getShortClassName(deep));
        assertEquals(expected + "[][]", ClassUtils.getShortClassName(Array.newInstance(deep, 0, 0).getClass()));
    }

    @Test
    void testDeeplyNestedMemberOfLocalClass() {
        class Local {
            class Inner$Name {
                class Deep$Name {
                }
            }
        }
        final String expected = ClassUtils.getShortClassName(Local.class) + ".Inner$Name.Deep$Name";
        assertEquals(expected, ClassUtils.getShortClassName(Local.Inner$Name.Deep$Name.class));
        assertEquals(expected + "[][]", ClassUtils.getShortClassName(Local.Inner$Name.Deep$Name[][].class));
    }

    @Test
    void testDollarSignImmediatelyAfterPackage() {
        assertEquals("$trange", ClassUtils.getShortClassName($trange.class));
    }

    @Test
    void testDollarSignWithinMemberOfAnonymousClass() {
        final Supplier<Class<?>> anonymous = new Supplier<Class<?>>() {

            class Inner$Name {
            }

            @Override
            public Class<?> get() {
                return Inner$Name.class;
            }
        };
        final String shortName = ClassUtils.getShortClassName(anonymous.get());
        assertEquals(ClassUtils.getShortClassName(anonymous.getClass()) + ".Inner$Name", shortName);
    }

    @Test
    void testDollarSignWithinMemberOfLocalClass() {
        class Local {
            class Inner$Name {
            }
        }
        final String shortName = ClassUtils.getShortClassName(Local.Inner$Name.class);
        assertEquals(ClassUtils.getShortClassName(Local.class) + ".Inner$Name", shortName);
    }

    @Test
    void testDollarSignWithinName() {
        assertEquals("Pa$$word", ClassUtils.getShortClassName(Pa$$word.class));
    }

    @Test
    void testInnerClassName() {
        assertEquals(getClass().getSimpleName() + ".Inner", ClassUtils.getShortClassName(Inner.class));
    }

    @Test
    void testMemberOfAnonymousClass() {
        final Supplier<Class<?>> anonymous = new Supplier<Class<?>>() {

            class Inner {
            }

            @Override
            public Class<?> get() {
                return Inner.class;
            }
        };
        final Class<?> inner = anonymous.get();
        // The enclosing class and compiler-generated ordinal must be kept, as in the name-based form.
        assertEquals(ClassUtils.getShortClassName(inner.getName()), ClassUtils.getShortClassName(inner));
        assertEquals(ClassUtils.getShortClassName(inner.getName()) + "[]", ClassUtils.getShortClassName(Array.newInstance(inner, 0).getClass()));
    }

    @Test
    void testMemberOfLocalClass() {
        class Local {
            class Inner {
            }
        }
        // The enclosing class and compiler-generated ordinal must be kept, as in the name-based form.
        assertEquals(ClassUtils.getShortClassName(Local.Inner.class.getName()), ClassUtils.getShortClassName(Local.Inner.class));
        assertEquals(ClassUtils.getShortClassName(Local.Inner.class.getName()) + "[]", ClassUtils.getShortClassName(Local.Inner[].class));
    }

    @Test
    void testMultipleDollarSigns() {
        assertEquals(getClass().getSimpleName() + ".$Inner", ClassUtils.getShortClassName($Inner.class));
    }

    @Test
    void testNe$tedClassName() {
        assertEquals(getClass().getSimpleName() + ".Inner.Ne$ted", ClassUtils.getShortClassName(Inner.Ne$ted.class));
    }

    @Test
    void testRepeatedCalls() {
        class Local$Name {
        }
        final Object anonymous = new Object() {
            // empty
        };
        // Anonymous classes are numbered by their position in the file, unlike local classes, which are numbered per name; derive the anonymous name.
        final String anonymousName = anonymous.getClass().getName();
        final String anonymousShortName = anonymousName.substring(anonymousName.lastIndexOf('.') + 1).replace('$', '.');
        final Class<?>[] classes = { Inner.Ne$ted.class, Inner.Ne$ted[].class, $Inner.class, $trange.class, Pa$$word[][].class, Local$Name.class,
                Local$Name[].class, anonymous.getClass(), int.class, int[][].class, String.class, String[].class };
        final String[] expected = { getClass().getSimpleName() + ".Inner.Ne$ted", getClass().getSimpleName() + ".Inner.Ne$ted[]",
                getClass().getSimpleName() + ".$Inner", "$trange", "Pa$$word[][]", getClass().getSimpleName() + ".1Local.Name",
                getClass().getSimpleName() + ".1Local.Name[]", anonymousShortName, "int", "int[][]", "String", "String[]" };
        for (int round = 0; round < 3; round++) {
            for (int i = 0; i < classes.length; i++) {
                assertEquals(expected[i], ClassUtils.getShortClassName(classes[i]), classes[i]::getName);
            }
        }
    }

    @Test
    void testRepeatedCallsUseCache() {
        // The fast path in the computation helper must still populate the cache.
        for (final Class<?> cls : new Class<?>[] { String.class, String[][].class, int.class, int[][].class }) {
            final String name = ClassUtils.getShortClassName(cls);
            assertSame(name, ClassUtils.getShortClassName(cls), cls::getName);
        }
    }

    @Test
    void testUncachedNameMatchesCachedName() throws Exception {
        // Load a separate copy of ClassUtils that cannot see ClassValue, as on platforms without it, and call the public method.
        final NoClassValueClassLoader loader = new NoClassValueClassLoader();
        final Class<?> isolated = loader.loadClass(ClassUtils.class.getName());
        assertNotSame(ClassUtils.class, isolated);
        final Field available = isolated.getDeclaredField("CLASS_VALUE_AVAILABLE");
        available.setAccessible(true);
        assertFalse(available.getBoolean(null));
        final Method getShortClassName = isolated.getMethod("getShortClassName", Class.class);
        class Local$Name {
        }
        final Object anonymous = new Object() {
            // empty
        };
        final Class<?>[] classes = { Inner.Ne$ted.class, Inner.Ne$ted[].class, $Inner.class, $trange.class, Pa$$word[][].class, Local$Name.class,
                Local$Name[].class, anonymous.getClass(), int.class, int[][].class, String.class, String[].class };
        for (int round = 0; round < 2; round++) {
            for (final Class<?> cls : classes) {
                assertEquals(ClassUtils.getShortClassName(cls), getShortClassName.invoke(null, cls), cls::getName);
            }
        }
        assertFalse(loader.loaded.contains(ClassUtils.class.getName() + "$ShortClassNameCache"));
    }
}

class Pa$$word {
}
