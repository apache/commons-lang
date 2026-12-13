/*
 * Licensed to the Apache Software Foundation (ASF) under one or more
 * contributor license agreements.  See the NOTICE file distributed with
 * this work for additional information regarding copyright ownership.
 * The ASF licenses this file to You under the Apache License, Version 2.0
 * (the "License"); you may not use this file except in compliance with
 * the License.  You may obtain a copy of the License at
 *
 *      https://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */
package org.apache.commons.lang3.builder;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.junit.jupiter.api.Assumptions.assumeTrue;

import java.lang.reflect.Field;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.util.Collection;
import java.util.Collections;
import java.util.stream.Stream;

import javax.tools.JavaCompiler;
import javax.tools.ToolProvider;

import org.apache.commons.lang3.AbstractLangTest;
import org.apache.commons.lang3.ObjectUtils;
import org.apache.commons.lang3.reflect.FieldUtils;
import org.apache.commons.lang3.reflect.testbed.PublicChild;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.condition.EnabledForJreRange;
import org.junit.jupiter.api.condition.JRE;
import org.junit.jupiter.api.io.TempDir;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.MethodSource;
import org.junit.jupiter.params.provider.ValueSource;
import org.junitpioneer.jupiter.SetSystemProperty;

/**
 * Tests ordinary public field reads across the reflection builders.
 */
@SetSystemProperty(key = AbstractReflectionTest.FORCE_ACCESSIBLE, value = "false")
class ReflectionPublicFieldTest extends AbstractLangTest {

    /**
     * Follows a public link through the reflection builders, including a back reference to the first link.
     */
    public static final class Link {
        public int id;
        public Link next;

        @Override
        public boolean equals(final Object other) {
            return EqualsBuilder.reflectionEquals(this, other);
        }

        @Override
        public int hashCode() {
            return HashCodeBuilder.reflectionHashCode(this);
        }
    }

    /**
     * Combines a public field with non-public fields that differ even when the public value is equal.
     */
    static final class Mixed extends Row {
        final int packageValue;
        private final int privateValue;
        protected final int protectedValue;

        Mixed(final Object value, final int hidden) {
            super(value);
            packageValue = hidden;
            privateValue = hidden;
            protectedValue = hidden;
        }
    }

    /**
     * Puts an unreadable field between two public fields, one of which can be null.
     */
    public static final class MultipleFields {
        public final int first = 1;
        final int hidden;
        public final Integer last;

        MultipleFields(final int hidden, final Integer last) {
            this.hidden = hidden;
            this.last = last;
        }
    }

    /**
     * Supplies fields subject to the individual builders' filters.
     */
    public static final class Options {
        public static final int CONSTANT = 5;
        @DiffExclude
        @EqualsExclude
        @HashCodeExclude
        @ToStringExclude
        public final int excluded;
        public final transient int temporary;
        public final int with$separator;

        Options(final int number) {
            excluded = number;
            temporary = number;
            with$separator = number;
        }
    }

    /**
     * Exposes a single public field, including null and array values.
     */
    public static class Row {
        public final Object value;

        Row(final Object value) {
            this.value = value;
        }
    }

    /**
     * Creates a diff without testing equality before comparing fields.
     *
     * @param left the left object.
     * @param right the right object.
     * @return the configured builder.
     */
    private static ReflectionDiffBuilder.Builder<Object> diff(final Object left, final Object right) {
        return ReflectionDiffBuilder.builder().setDiffBuilder(DiffBuilder.builder().setLeft(left).setRight(right).setTestObjectsEquals(false).build());
    }

    /**
     * Loads a test module with a public superclass in an unexported package. Use reflection to keep the tests compilable on Java 8.
     *
     * @param dir the temporary directory.
     * @return the exported subclass.
     * @throws Exception if compilation or loading fails.
     */
    private static Class<?> loadModuleClass(final Path dir) throws Exception {
        final JavaCompiler compiler = ToolProvider.getSystemJavaCompiler();
        assumeTrue(compiler != null, "Requires a JDK compiler to create the test module");
        final Path module = dir.resolve("module-info.java");
        final Path base = dir.resolve("Base.java");
        final Path row = dir.resolve("Row.java");
        Files.write(module, Collections.singleton("module test.fields { exports exposed; }"), StandardCharsets.UTF_8);
        Files.write(base, Collections.singleton("package hidden; public class Base { public int hidden; }"), StandardCharsets.UTF_8);
        Files.write(row, Collections.singleton("package exposed; public class Row extends hidden.Base {"
                + " public int value; public Row(int n) { value = n; hidden = n; } }"), StandardCharsets.UTF_8);
        final Path classes = Files.createDirectory(dir.resolve("classes"));
        assertEquals(0, compiler.run(null, null, null, "-proc:none", "-d", classes.toString(), module.toString(), base.toString(), row.toString()));
        final Class<?> layer = Class.forName("java.lang.ModuleLayer");
        final Class<?> finder = Class.forName("java.lang.module.ModuleFinder");
        final Class<?> configuration = Class.forName("java.lang.module.Configuration");
        final Object boot = layer.getMethod("boot").invoke(null);
        final Object parent = layer.getMethod("configuration").invoke(boot);
        final Object modules = finder.getMethod("of", Path[].class).invoke(null, (Object) new Path[] { classes });
        final Object empty = finder.getMethod("of", Path[].class).invoke(null, (Object) new Path[0]);
        final Object resolved = configuration.getMethod("resolve", finder, finder, Collection.class)
                .invoke(parent, modules, empty, Collections.singleton("test.fields"));
        final Object child = layer.getMethod("defineModulesWithOneLoader", configuration, ClassLoader.class)
                .invoke(boot, resolved, ReflectionPublicFieldTest.class.getClassLoader());
        return ((ClassLoader) layer.getMethod("findLoader", String.class).invoke(child, "test.fields")).loadClass("exposed.Row");
    }

    /**
     * Supplies changes to inherited and declared public fields.
     *
     * @return pairs with a single readable difference and the expected hash codes.
     */
    static Stream<Arguments> publicValues() {
        return Stream.of(
                Arguments.of(new Row(1), new Row(2), 630, 631),
                Arguments.of(new Mixed(1, 9), new Mixed(2, 3), 630, 631),
                Arguments.of(new Row(null), new Row(0), 629, 629),
                Arguments.of(new Row("a"), new Row("b"), 629 + 'a', 629 + 'b'),
                Arguments.of(new Row(new int[] { 1, 2 }), new Row(new int[] { 1, 3 }), 630 * 37 + 2, 630 * 37 + 3));
    }

    @Test
    void testComparisonExceptionsPropagate() {
        final SecurityException failure = new SecurityException();
        final Object value = new Object() {
            @Override
            public boolean equals(final Object obj) {
                throw failure;
            }

            @Override
            public int hashCode() {
                throw failure;
            }
        };
        final Row left = new Row(value);
        final Row right = new Row(new Object());
        assertSame(failure, assertThrows(SecurityException.class, () -> EqualsBuilder.reflectionEquals(left, right)));
        assertSame(failure, assertThrows(SecurityException.class, () -> HashCodeBuilder.reflectionHashCode(left)));
        assertSame(failure, assertThrows(SecurityException.class, () -> diff(left, right).build().build()));
        final Comparable<Object> throwing = obj -> {
            throw failure;
        };
        assertSame(failure, assertThrows(SecurityException.class, () -> CompareToBuilder.reflectionCompare(new Row(throwing), right)));
    }

    @Test
    void testExclusionsAndSuperclassLimit() {
        final Mixed left = new Mixed(1, 3);
        final Mixed right = new Mixed(2, 4);
        assertTrue(EqualsBuilder.reflectionEquals(left, right, "value"));
        assertEquals(0, CompareToBuilder.reflectionCompare(left, right, Collections.singleton("value")));
        assertEquals(17, HashCodeBuilder.reflectionHashCode(left, Collections.singleton("value")));
        assertEquals(0, diff(left, right).setExcludeFieldNames("value").build().build().getNumberOfDiffs());
        assertTrue(EqualsBuilder.reflectionEquals(left, right, false, Mixed.class));
        assertEquals(0, CompareToBuilder.reflectionCompare(left, right, false, Mixed.class));
        assertEquals(13, HashCodeBuilder.reflectionHashCode(13, 19, left, false, Mixed.class));
        assertEquals(13 * 19 + 1, HashCodeBuilder.reflectionHashCode(13, 19, left, false, Row.class));
        assertEquals("[]", ReflectionToStringBuilder.toString(left, ToStringStyle.NO_CLASS_NAME_STYLE, false, false, true, Mixed.class));
        assertEquals("[value=1]", new ReflectionToStringBuilder(left, ToStringStyle.NO_CLASS_NAME_STYLE).setIncludeFieldNames("value").build());
    }

    @Test
    void testExplicitAccessOverridesProperty() {
        final Mixed left = new Mixed(1, 2);
        final Mixed right = new Mixed(1, 3);
        assertFalse(EqualsBuilder.builder().setForceAccessible(true).get().reflectionAppend(left, right).isEquals());
        assertEquals(3, diff(left, right).setForceAccessible(true).build().build().getNumberOfDiffs());
        System.setProperty(AbstractReflectionTest.FORCE_ACCESSIBLE, "true");
        final Mixed different = new Mixed(2, 3);
        final EqualsBuilder equals = EqualsBuilder.builder().setForceAccessible(false).get();
        assertTrue(equals.reflectionAppend(left, right).isEquals());
        assertFalse(equals.reflectionAppend(left, different).isEquals());
        assertEquals(0, diff(left, right).setForceAccessible(false).build().build().getNumberOfDiffs());
        assertEquals(1, diff(left, different).setForceAccessible(false).build().build().getNumberOfDiffs());
    }

    @Test
    void testFieldFilters() {
        final Options left = new Options(1);
        final Options right = new Options(2);
        assertTrue(EqualsBuilder.reflectionEquals(left, right));
        assertFalse(EqualsBuilder.reflectionEquals(left, right, true));
        assertTrue(CompareToBuilder.reflectionCompare(left, right) < 0);
        assertEquals(0, CompareToBuilder.reflectionCompare(left, right, false, null, "excluded"));
        assertTrue(CompareToBuilder.reflectionCompare(left, right, true, null, "excluded") < 0);
        assertEquals(17, HashCodeBuilder.reflectionHashCode(left));
        assertEquals(630, HashCodeBuilder.reflectionHashCode(left, true));
        assertEquals(0, diff(left, right).build().build().getNumberOfDiffs());
        assertEquals("[]", ReflectionToStringBuilder.toString(left, ToStringStyle.NO_CLASS_NAME_STYLE));
        assertEquals("[CONSTANT=5,temporary=1]", ReflectionToStringBuilder.toString(left, ToStringStyle.NO_CLASS_NAME_STYLE, true, true));
    }

    @ParameterizedTest
    @ValueSource(booleans = { false, true })
    void testFieldOrderWithinEachClass(final boolean forceAccessible) {
        System.setProperty(AbstractReflectionTest.FORCE_ACCESSIBLE, Boolean.toString(forceAccessible));
        // Declare the fields in reverse order. The inherited value sorts between them by name.
        final Row row = new Row(3) {
            public final int weight = 2;
            public final int index = 1;
        };
        assertEquals(new HashCodeBuilder().append(1).append(2).append(3).toHashCode(), HashCodeBuilder.reflectionHashCode(row));
        assertEquals("[index=1,weight=2,value=3]", ReflectionToStringBuilder.toString(row, ToStringStyle.NO_CLASS_NAME_STYLE));
    }

    @Test
    void testInaccessibleDeclaringClass() throws IllegalAccessException {
        // The inherited public field s is declared by a package-private class in another package.
        final PublicChild left = new PublicChild();
        final PublicChild right = new PublicChild();
        FieldUtils.writeField(right, "s", "different", true);
        assertTrue(EqualsBuilder.reflectionEquals(left, right));
        assertEquals(0, CompareToBuilder.reflectionCompare(left, right));
        assertEquals(17, HashCodeBuilder.reflectionHashCode(left));
        assertEquals(0, diff(left, right).build().build().getNumberOfDiffs());
        assertEquals("[s=<null>]", new ReflectionToStringBuilder(left, ToStringStyle.NO_CLASS_NAME_STYLE).setIncludeFieldNames("s").build());
        assertEquals("[]", ReflectionToStringBuilder.toString(left, ToStringStyle.NO_CLASS_NAME_STYLE, false, false, true, null));
        assertFalse(EqualsBuilder.builder().setForceAccessible(true).get().reflectionAppend(left, right).isEquals());
        assertEquals(1, diff(left, right).setForceAccessible(true).build().build().getNumberOfDiffs());
    }

    @Test
    void testIncompatibleReceiver() {
        final Row left = new Row(1);
        assertThrows(IllegalArgumentException.class, () -> diff(left, new Object()).build().build());
        assertFalse(EqualsBuilder.reflectionEquals(left, new Object()));
    }

    @Test
    @EnabledForJreRange(min = JRE.JAVA_9)
    void testModuleExports(@TempDir final Path dir) throws Exception {
        final Class<?> type = loadModuleClass(dir);
        final Object left = type.getConstructor(int.class).newInstance(1);
        final Object right = type.getConstructor(int.class).newInstance(2);
        assertThrows(IllegalAccessException.class, () -> type.getField("hidden").get(left));
        assertFalse(EqualsBuilder.reflectionEquals(left, right));
        assertTrue(CompareToBuilder.reflectionCompare(left, right) < 0);
        assertEquals(630, HashCodeBuilder.reflectionHashCode(left));
        assertEquals(1, diff(left, right).build().build().getNumberOfDiffs());
        assertEquals("[value=1,hidden=<null>]", ReflectionToStringBuilder.toString(left, ToStringStyle.NO_CLASS_NAME_STYLE));
        type.getField("value").setInt(right, 1);
        assertTrue(EqualsBuilder.reflectionEquals(left, right));
        assertEquals(0, CompareToBuilder.reflectionCompare(left, right));
        assertEquals(630, HashCodeBuilder.reflectionHashCode(right));
        assertEquals(0, diff(left, right).build().build().getNumberOfDiffs());
    }

    @Test
    void testMultipleFieldsDoNotReusePreviousValues() {
        final MultipleFields left = new MultipleFields(2, null);
        final MultipleFields right = new MultipleFields(3, 4);
        assertTrue(EqualsBuilder.reflectionEquals(left, new MultipleFields(3, null)));
        assertFalse(EqualsBuilder.reflectionEquals(left, right));
        assertTrue(CompareToBuilder.reflectionCompare(left, right) < 0);
        assertEquals((17 * 37 + 1) * 37, HashCodeBuilder.reflectionHashCode(left));
        assertEquals((17 * 37 + 1) * 37 + 4, HashCodeBuilder.reflectionHashCode(right));
        final DiffResult<Object> result = diff(left, right).build().build();
        assertEquals(1, result.getNumberOfDiffs());
        final Diff<?> difference = result.getDiffs().get(0);
        assertEquals("last", difference.getFieldName());
        assertNull(difference.getLeft());
        assertEquals(4, difference.getRight());
    }

    @Test
    void testNonPublicFields() {
        final Mixed left = new Mixed(1, 2);
        final Mixed right = new Mixed(1, 3);
        assertTrue(EqualsBuilder.reflectionEquals(left, right));
        assertEquals(0, CompareToBuilder.reflectionCompare(left, right));
        assertEquals(630, HashCodeBuilder.reflectionHashCode(left));
        assertEquals(630, HashCodeBuilder.reflectionHashCode(right));
        assertEquals(0, diff(left, right).build().build().getNumberOfDiffs());
        assertEquals("[packageValue=<null>,privateValue=<null>,protectedValue=<null>,value=1]",
                ReflectionToStringBuilder.toString(left, ToStringStyle.NO_CLASS_NAME_STYLE));
        assertEquals("[value=1]", ReflectionToStringBuilder.toString(left, ToStringStyle.NO_CLASS_NAME_STYLE, false, false, true, null));
    }

    @Test
    void testNullIsAReadableValue() {
        final Row left = new Row(null);
        final Row right = new Row(1);
        assertEquals("[value=<null>]", ReflectionToStringBuilder.toString(left, ToStringStyle.NO_CLASS_NAME_STYLE));
        assertEquals("[]", ReflectionToStringBuilder.toString(left, ToStringStyle.NO_CLASS_NAME_STYLE, false, false, true, null));
        final Diff<?> difference = diff(left, right).build().build().getDiffs().get(0);
        assertNull(difference.getLeft());
        assertEquals(1, difference.getRight());
        assertTrue(EqualsBuilder.reflectionEquals(left, new Row(null)));
        assertNotEquals(17, HashCodeBuilder.reflectionHashCode(left));
    }

    @ParameterizedTest
    @ValueSource(booleans = { false, true })
    void testObjectMarkerIsAReadableValue(final boolean forceAccessible) {
        System.setProperty(AbstractReflectionTest.FORCE_ACCESSIBLE, Boolean.toString(forceAccessible));
        final Row marker = new Row(ObjectUtils.NULL);
        final Row empty = new Row(null);
        assertFalse(EqualsBuilder.reflectionEquals(marker, empty));
        assertFalse(EqualsBuilder.reflectionEquals(empty, marker));
        assertTrue(CompareToBuilder.reflectionCompare(marker, empty) > 0);
        assertTrue(CompareToBuilder.reflectionCompare(empty, marker) < 0);
        assertEquals(17 * 37 + ObjectUtils.NULL.hashCode(), HashCodeBuilder.reflectionHashCode(marker));
        assertSame(ObjectUtils.NULL, diff(marker, empty).build().build().getDiffs().get(0).getLeft());
        assertSame(ObjectUtils.NULL, diff(empty, marker).build().build().getDiffs().get(0).getRight());
    }

    @ParameterizedTest
    @MethodSource("publicValues")
    void testPublicField(final Row left, final Row right, final int leftHash, final int rightHash) {
        assertFalse(EqualsBuilder.reflectionEquals(left, right));
        assertFalse(EqualsBuilder.reflectionEquals(right, left));
        assertTrue(CompareToBuilder.reflectionCompare(left, right) < 0);
        assertTrue(CompareToBuilder.reflectionCompare(right, left) > 0);
        assertEquals(leftHash, HashCodeBuilder.reflectionHashCode(left));
        assertEquals(rightHash, HashCodeBuilder.reflectionHashCode(right));
        final DiffResult<Object> result = diff(left, right).build().build();
        assertEquals(1, result.getNumberOfDiffs());
        assertEquals("value", result.getDiffs().get(0).getFieldName());
    }

    @Test
    void testRecursiveEquals() {
        final Row left = new Row(new Mixed(1, 2));
        assertTrue(EqualsBuilder.reflectionEquals(left, new Row(new Mixed(1, 3)), false, null, true));
        assertFalse(EqualsBuilder.reflectionEquals(left, new Row(new Mixed(2, 2)), false, null, true));
    }

    @ParameterizedTest
    @ValueSource(ints = { 1, 31, 32, 33, 100 })
    void testRecursivePublicFields(final int size) {
        final Link left = new Link();
        final Link right = new Link();
        Link first = left;
        Link second = right;
        for (int i = 1; i < size; i++) {
            first.next = new Link();
            second.next = new Link();
            first = first.next;
            second = second.next;
        }
        first.next = left;
        second.next = right;
        assertEquals(left, right);
        // Each zero-valued id contributes 17 * 37 * 37. The repeated link contributes zero.
        final int expected = size * 17 * 37 * 37;
        assertEquals(expected, left.hashCode());
        assertEquals(expected, right.hashCode());
        second.id = 1;
        assertNotEquals(left, right);
        assertEquals(expected + 37, right.hashCode());
        assertEquals(0, EqualsBuilder.getCycleGuard().countReferences());
        assertEquals(0, HashCodeBuilder.getAppendGuard().countReferences());
        assertEquals(0, HashCodeBuilder.getReflectionGuard().countReferences());
    }

    @Test
    void testToStringGetterFailures() {
        final IllegalAccessException failure = new IllegalAccessException();
        final ReflectionToStringBuilder builder = new ReflectionToStringBuilder(new Row(1), ToStringStyle.NO_CLASS_NAME_STYLE) {
            @Override
            protected Object getValue(final Field field) throws IllegalAccessException {
                throw failure;
            }
        };
        assertEquals("[value=<null>]", builder.build());
        System.setProperty(AbstractReflectionTest.FORCE_ACCESSIBLE, "true");
        final ReflectionToStringBuilder forced = new ReflectionToStringBuilder(new Row(1)) {
            @Override
            protected Object getValue(final Field field) throws IllegalAccessException {
                throw failure;
            }
        };
        try {
            assertSame(failure, assertThrows(IllegalStateException.class, forced::build).getCause());
            assertFalse(ToStringStyle.isRegistered(forced.getObject()));
        } finally {
            ToStringStyle.unregister(forced.getObject());
        }
    }

    @Test
    void testToStringReleasesRootAfterFieldFailure() {
        final IllegalStateException failure = new IllegalStateException();
        final Row row = new Row(new Object() {
            @Override
            public String toString() {
                throw failure;
            }
        });
        final ReflectionToStringBuilder other = new ReflectionToStringBuilder(new Row(1));
        try {
            assertSame(failure, assertThrows(IllegalStateException.class, () -> ReflectionToStringBuilder.toString(row)));
            assertFalse(ToStringStyle.isRegistered(row));
            assertTrue(ToStringStyle.isRegistered(other.getObject()));
            assertNull(ToStringStyle.getActiveTraversal());
        } finally {
            ToStringStyle.unregister(row);
            ToStringStyle.unregister(other.getObject());
        }
    }

    @Test
    void testToStringUsesGetterWithoutSuppressingAccessChecks() {
        final ReflectionToStringBuilder builder = new ReflectionToStringBuilder(new Mixed(1, 2), ToStringStyle.NO_CLASS_NAME_STYLE) {
            @Override
            protected Object getValue(final Field field) throws IllegalAccessException {
                assertEquals("value", field.getName());
                assertFalse(AbstractReflection.setAccessible(false, field));
                return "custom-" + super.getValue(field);
            }
        };
        builder.setExcludeNullValues(true);
        assertEquals("[value=custom-1]", builder.build());
    }
}
