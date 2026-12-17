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
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.ArrayList;
import java.util.Properties;
import java.util.function.Consumer;
import java.util.function.Supplier;
import java.util.stream.Stream;

import org.apache.commons.lang3.AbstractLangTest;
import org.apache.commons.lang3.JavaVersion;
import org.apache.commons.lang3.SystemUtils;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.parallel.Isolated;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.MethodSource;
import org.junit.jupiter.params.provider.ValueSource;
import org.junitpioneer.jupiter.ClearSystemProperty;

/**
 * Tests lazy resolution and retention of the reflection accessibility setting.
 */
@Isolated("Temporarily replaces system properties to count accessibility property reads.")
@ClearSystemProperty(key = AbstractReflectionTest.FORCE_ACCESSIBLE)
class AbstractReflectionForceAccessibleTest extends AbstractLangTest {

    /**
     * Compares a callback before the inherited fields of {@link Sample}.
     */
    private static final class ComparisonSample extends Sample {
        private final Comparable<Object> first;

        ComparisonSample(final int d, final Comparable<Object> first) {
            super(d);
            this.first = first;
        }
    }

    /**
     * Counts reads of the accessibility property while retaining the other system properties.
     */
    private static final class CountingProperties extends Properties {
        private static final long serialVersionUID = 1L;
        private RuntimeException failure;
        private int reads;

        CountingProperties(final Properties original) {
            putAll(original);
        }

        @Override
        public String getProperty(final String key) {
            if (AbstractReflectionTest.FORCE_ACCESSIBLE.equals(key)) {
                reads++;
                if (failure != null) {
                    throw failure;
                }
            }
            return super.getProperty(key);
        }
    }

    /**
     * Supplies inherited fields for the reflection tests.
     */
    private static class Parent {
        private final int a = 1;
        private final int b = 2;
    }

    /**
     * Exposes a public field before inherited private fields.
     */
    static final class PublicSample extends Sample {
        public final int id;

        PublicSample(final int id, final int d) {
            super(d);
            this.id = id;
        }
    }

    /**
     * Supplies multiple declared fields and a configurable difference.
     */
    private static class Sample extends Parent {
        private final int c = 3;
        private final int d;

        Sample(final int d) {
            this.d = d;
        }
    }

    /**
     * Supplies each configurable builder without constructing it before property counting starts.
     *
     * @return named builder factories.
     */
    static Stream<Arguments> builderFactories() {
        return Stream.of(
                Arguments.of("HashCodeBuilder", (Supplier<AbstractReflection.AbstractBuilder<?>>) HashCodeBuilder::builder),
                Arguments.of("EqualsBuilder", (Supplier<AbstractReflection.AbstractBuilder<?>>) EqualsBuilder::builder),
                Arguments.of("CompareToBuilder", (Supplier<AbstractReflection.AbstractBuilder<?>>) CompareToBuilder::builder),
                Arguments.of("ToStringBuilder", (Supplier<AbstractReflection.AbstractBuilder<?>>) () -> ToStringBuilder.builder().setObject(null)),
                Arguments.of("ReflectionDiffBuilder", (Supplier<AbstractReflection.AbstractBuilder<?>>) () -> ReflectionDiffBuilder.builder()
                        .setDiffBuilder(DiffBuilder.builder().setLeft(new Sample(4)).setRight(new Sample(4)).build())));
    }

    /**
     * Supplies property failures, including the exception that is ignored only when the JVM denies access to a field.
     *
     * @return the property failures.
     * @throws ReflectiveOperationException if the Java 9 exception cannot be instantiated.
     */
    static Stream<RuntimeException> reflectionDiffPropertyFailures() throws ReflectiveOperationException {
        final Stream.Builder<RuntimeException> failures = Stream.builder();
        failures.add(new IllegalStateException());
        if (SystemUtils.isJavaVersionAtLeast(JavaVersion.JAVA_9)) {
            failures.add(Class.forName("java.lang.reflect.InaccessibleObjectException").asSubclass(RuntimeException.class).getConstructor().newInstance());
        }
        return failures.build();
    }

    /**
     * Counts property reads for an isolated operation and restores the original properties even if an assertion fails.
     *
     * @param action the operation and its assertions.
     */
    private static void withCountingProperties(final Consumer<CountingProperties> action) {
        final Properties original = System.getProperties();
        final CountingProperties counting = new CountingProperties(original);
        try {
            System.setProperties(counting);
            action.accept(counting);
        } finally {
            System.setProperties(original);
        }
    }

    @ParameterizedTest(name = "{0}")
    @MethodSource("builderFactories")
    void testBuildersResolveOnce(final String name, final Supplier<AbstractReflection.AbstractBuilder<?>> factory) {
        withCountingProperties(counting -> {
            final AbstractReflection value = factory.get().get();
            assertEquals(0, counting.reads, name);
            assertTrue(value.isForceAccessible(), name);
            assertTrue(value.isForceAccessible(), name);
            assertEquals(1, counting.reads, name);
        });
    }

    @Test
    void testDefaultsAreIndependentForInstancesFromSameBuilder() {
        withCountingProperties(counting -> {
            final EqualsBuilder.Builder factory = EqualsBuilder.builder();
            final EqualsBuilder first = factory.get();
            final EqualsBuilder second = factory.get();
            assertEquals(0, counting.reads);
            assertTrue(first.isForceAccessible());
            System.setProperty(AbstractReflectionTest.FORCE_ACCESSIBLE, "false");
            assertFalse(second.isForceAccessible());
            assertTrue(first.isForceAccessible());
            assertEquals(2, counting.reads);
        });
    }

    @ParameterizedTest
    @ValueSource(booleans = { false, true })
    void testEqualsBuilderBypassesStringsWithoutReadingProperty(final boolean forceAccessible) {
        System.setProperty(AbstractReflectionTest.FORCE_ACCESSIBLE, Boolean.toString(forceAccessible));
        withCountingProperties(counting -> {
            for (final EqualsBuilder builder : new EqualsBuilder[] { new EqualsBuilder(), EqualsBuilder.builder().get() }) {
                builder.setTestRecursive(true);
                assertFalse(builder.append("left", "right").isEquals());
                builder.reset();
                assertFalse(builder.reflectionAppend("left", "right").isEquals());
            }
            assertEquals(0, counting.reads);
        });
    }

    @ParameterizedTest
    @ValueSource(booleans = { false, true })
    void testEqualsBuilderExplicitAccessAppliesToFieldsButBypassesStrings(final boolean forceAccessible) {
        System.setProperty(AbstractReflectionTest.FORCE_ACCESSIBLE, Boolean.toString(!forceAccessible));
        withCountingProperties(counting -> {
            final EqualsBuilder builder = EqualsBuilder.builder().setForceAccessible(forceAccessible).get().setTestRecursive(true);
            assertEquals(!forceAccessible, builder.append(new Sample(4), new Sample(5)).isEquals());
            builder.reset();
            assertFalse(builder.append("left", "right").isEquals());
            assertEquals(0, counting.reads);
        });
    }

    @ParameterizedTest
    @ValueSource(booleans = { false, true })
    void testEqualsBuilderResetRetainsResolvedDefault(final boolean forceAccessible) {
        System.setProperty(AbstractReflectionTest.FORCE_ACCESSIBLE, Boolean.toString(forceAccessible));
        withCountingProperties(counting -> {
            final EqualsBuilder builder = new EqualsBuilder();
            assertEquals(!forceAccessible, builder.reflectionAppend(new Sample(4), new Sample(5)).isEquals());
            builder.reset();
            System.setProperty(AbstractReflectionTest.FORCE_ACCESSIBLE, Boolean.toString(!forceAccessible));
            assertEquals(!forceAccessible, builder.reflectionAppend(new Sample(4), new Sample(5)).isEquals());
            assertEquals(1, counting.reads);
        });
    }

    @ParameterizedTest(name = "{0}")
    @MethodSource("builderFactories")
    void testExplicitValuesAreCopiedWithoutReadingProperty(final String name,
            final Supplier<AbstractReflection.AbstractBuilder<?>> factory) {
        withCountingProperties(counting -> {
            for (final boolean explicit : new boolean[] { false, true }) {
                System.setProperty(AbstractReflectionTest.FORCE_ACCESSIBLE, Boolean.toString(!explicit));
                final AbstractReflection.AbstractBuilder<?> builder = factory.get().setForceAccessible(explicit);
                final AbstractReflection value = builder.get();
                builder.setForceAccessible(!explicit);
                assertEquals(explicit, value.isForceAccessible(), name);
                assertEquals(!explicit, builder.get().isForceAccessible(), name);
            }
            assertEquals(0, counting.reads, name);
        });
    }

    @ParameterizedTest
    @ValueSource(booleans = { false, true })
    void testInclusiveSuperclassLimit(final boolean forceAccessible) {
        System.setProperty(AbstractReflectionTest.FORCE_ACCESSIBLE, Boolean.toString(forceAccessible));
        final PublicSample left = new PublicSample(1, 4);
        final PublicSample right = new PublicSample(1, 5);
        assertEquals(!forceAccessible, EqualsBuilder.reflectionEquals(left, right, false, Sample.class));
        assertEquals(forceAccessible ? -1 : 0, CompareToBuilder.reflectionCompare(left, right, false, Sample.class));
        final int idHash = 17 * 37 + 1;
        assertEquals(forceAccessible ? (idHash * 37 + 3) * 37 + 4 : idHash, HashCodeBuilder.reflectionHashCode(17, 37, left, false, Sample.class));
        assertEquals(forceAccessible ? "[id=1,c=3,d=4]" : "[id=1,c=<null>,d=<null>]",
                ReflectionToStringBuilder.toString(left, ToStringStyle.NO_CLASS_NAME_STYLE, false, false, Sample.class));
    }

    @Test
    void testNonreflectiveConstructorsDoNotReadProperty() {
        withCountingProperties(counting -> {
            assertEquals(17 * 37 + 42, new HashCodeBuilder().append(42).toHashCode());
            assertEquals(17 * 37 + 42, HashCodeBuilder.builder().get().append(42).toHashCode());
            assertEquals(17 * 37 + 42, new HashCodeBuilder(17, 37).append(42).toHashCode());
            assertTrue(new EqualsBuilder().append(42, 42).isEquals());
            assertEquals(0, new CompareToBuilder().append(42, 42).toComparison());
            assertEquals("[value=42]", new ToStringBuilder(new Object(), ToStringStyle.NO_CLASS_NAME_STYLE).append("value", 42).toString());
            assertEquals(0, counting.reads);
        });
    }

    @ParameterizedTest
    @ValueSource(booleans = { false, true })
    void testPropertyIsReadOnFirstAccess(final boolean initial) {
        System.setProperty(AbstractReflectionTest.FORCE_ACCESSIBLE, Boolean.toString(initial));
        withCountingProperties(counting -> {
            final EqualsBuilder.Builder factory = EqualsBuilder.builder();
            final EqualsBuilder value = factory.get();
            System.setProperty(AbstractReflectionTest.FORCE_ACCESSIBLE, Boolean.toString(!initial));
            assertEquals(0, counting.reads);
            assertEquals(!initial, value.isForceAccessible());
            System.setProperty(AbstractReflectionTest.FORCE_ACCESSIBLE, Boolean.toString(initial));
            assertEquals(!initial, value.isForceAccessible());
            assertEquals(1, counting.reads);
        });
    }

    @ParameterizedTest
    @CsvSource({ "'', true", "true, true", "TRUE, true", "false, false", "other, false" })
    void testPropertyParsing(final String property, final boolean expected) {
        System.setProperty(AbstractReflectionTest.FORCE_ACCESSIBLE, property);
        assertEquals(expected, new EqualsBuilder().isForceAccessible());
    }

    @Test
    void testPublicFieldsResolveAccessOnceBeforeInheritedPrivateFields() {
        final PublicSample left = new PublicSample(1, 2);
        final PublicSample right = new PublicSample(1, 3);
        System.setProperty(AbstractReflectionTest.FORCE_ACCESSIBLE, "false");
        withCountingProperties(counting -> {
            assertTrue(EqualsBuilder.reflectionEquals(left, right));
            assertEquals(1, counting.reads);
            assertEquals(0, CompareToBuilder.reflectionCompare(left, right));
            assertEquals(2, counting.reads);
            assertEquals(17 * 37 + 1, HashCodeBuilder.reflectionHashCode(left));
            assertEquals(3, counting.reads);
            assertEquals(0, ReflectionDiffBuilder.builder().setDiffBuilder(DiffBuilder.builder().setLeft(left).setRight(right).build())
                    .build().build().getNumberOfDiffs());
            assertEquals(4, counting.reads);
            assertEquals("[id=1]", ReflectionToStringBuilder.toString(left, ToStringStyle.NO_CLASS_NAME_STYLE, false, false, true, null));
            assertEquals(5, counting.reads);
        });
    }

    @ParameterizedTest
    @ValueSource(booleans = { false, true })
    void testReflectionCompareReadsOnceAcrossFieldsAndSuperclass(final boolean forceAccessible) {
        System.setProperty(AbstractReflectionTest.FORCE_ACCESSIBLE, Boolean.toString(forceAccessible));
        withCountingProperties(counting -> {
            assertEquals(0, CompareToBuilder.reflectionCompare(new Sample(4), new Sample(4)));
            assertEquals(1, counting.reads);
        });
    }

    @Test
    void testReflectionCompareRetainsSettingUntilNextCall() {
        final ComparisonSample left = new ComparisonSample(4, other -> {
            System.setProperty(AbstractReflectionTest.FORCE_ACCESSIBLE, "false");
            return 0;
        });
        final ComparisonSample right = new ComparisonSample(5, other -> 0);
        withCountingProperties(counting -> {
            assertTrue(CompareToBuilder.reflectionCompare(left, right) < 0);
            assertEquals(1, counting.reads);
            assertEquals(0, CompareToBuilder.reflectionCompare(left, right));
            assertEquals(2, counting.reads);
        });
    }

    @Test
    void testReflectionCompareSkipsPropertyWhenAllFieldsAreExcluded() {
        final Sample left = new Sample(4);
        final Sample right = new Sample(5);
        withCountingProperties(counting -> {
            assertEquals(0, CompareToBuilder.reflectionCompare(left, right, "a", "b", "c", "d"));
            assertEquals(0, CompareToBuilder.reflectionCompare(left, right, false, Sample.class, "c", "d"));
            assertEquals(0, counting.reads);
        });
    }

    @Test
    void testReflectionDiffEqualObjectsSkipPropertyLookup() {
        withCountingProperties(counting -> {
            final DiffBuilder<Object> fields = DiffBuilder.builder().setLeft(new ArrayList<>()).setRight(new ArrayList<>()).build();
            assertEquals(0, ReflectionDiffBuilder.builder().setDiffBuilder(fields).build().build().getNumberOfDiffs());
            assertEquals(0, counting.reads);
        });
    }

    @ParameterizedTest
    @MethodSource("reflectionDiffPropertyFailures")
    void testReflectionDiffPropagatesPropertyFailure(final RuntimeException failure) {
        withCountingProperties(counting -> {
            final ReflectionDiffBuilder<Sample> builder = ReflectionDiffBuilder.<Sample>builder()
                    .setDiffBuilder(DiffBuilder.<Sample>builder().setLeft(new Sample(4)).setRight(new Sample(5)).build()).get();
            counting.failure = failure;
            assertSame(failure, assertThrows(failure.getClass(), builder::build));
            assertEquals(1, counting.reads);
            assertEquals(0, ReflectionDiffBuilder.getCycleGuard().countReferences());
            counting.failure = null;
            assertEquals(1, builder.build().getNumberOfDiffs());
            assertEquals(2, counting.reads);
        });
    }

    @ParameterizedTest
    @ValueSource(booleans = { false, true })
    void testReflectionDiffReadsOnceAcrossFieldsAndSuperclass(final boolean forceAccessible) {
        System.setProperty(AbstractReflectionTest.FORCE_ACCESSIBLE, Boolean.toString(forceAccessible));
        withCountingProperties(counting -> {
            final ReflectionDiffBuilder<Sample> builder = ReflectionDiffBuilder.<Sample>builder()
                    .setDiffBuilder(DiffBuilder.<Sample>builder().setLeft(new Sample(4)).setRight(new Sample(5)).build()).get();
            assertEquals(0, counting.reads);
            assertEquals(forceAccessible ? 1 : 0, builder.build().getNumberOfDiffs());
            assertEquals(forceAccessible, builder.isForceAccessible());
            assertEquals(1, counting.reads);
        });
    }

    @ParameterizedTest
    @ValueSource(booleans = { false, true })
    void testReflectionEqualsReadsOnceAcrossFieldsAndSuperclass(final boolean forceAccessible) {
        System.setProperty(AbstractReflectionTest.FORCE_ACCESSIBLE, Boolean.toString(forceAccessible));
        withCountingProperties(counting -> {
            assertTrue(EqualsBuilder.reflectionEquals(new Sample(4), new Sample(4)));
            assertEquals(1, counting.reads);
        });
    }

    @Test
    void testReflectionHashCodeAgreesWithReflectionEqualsWithoutForcedAccess() {
        System.setProperty(AbstractReflectionTest.FORCE_ACCESSIBLE, "false");
        final Sample left = new Sample(4);
        final Sample right = new Sample(5);
        assertTrue(EqualsBuilder.reflectionEquals(left, right));
        assertEquals(HashCodeBuilder.reflectionHashCode(left), HashCodeBuilder.reflectionHashCode(right));
    }

    @Test
    void testReflectionHashCodeDoesNotReadPropertyWhenAllFieldsAreExcluded() {
        withCountingProperties(counting -> {
            assertEquals(17, HashCodeBuilder.reflectionHashCode(new Sample(4), "a", "b", "c", "d"));
            assertEquals(0, counting.reads);
        });
    }

    @ParameterizedTest
    @ValueSource(booleans = { false, true })
    void testReflectionHashCodeReadsOnceAcrossFieldsAndSuperclass(final boolean forceAccessible) {
        System.setProperty(AbstractReflectionTest.FORCE_ACCESSIBLE, Boolean.toString(forceAccessible));
        final int expected = forceAccessible ? new HashCodeBuilder().append(3).append(4).append(1).append(2).toHashCode() : 17;
        withCountingProperties(counting -> {
            assertEquals(expected, HashCodeBuilder.reflectionHashCode(new Sample(4)));
            assertEquals(1, counting.reads);
        });
    }

    @Test
    void testReflectionHashCodeResolvesPropertyForEachCall() {
        final Sample sample = new Sample(4);
        assertEquals(13 * 19 + 3, HashCodeBuilder.reflectionHashCode(13, 19, sample, false, Sample.class, "d"));
        System.setProperty(AbstractReflectionTest.FORCE_ACCESSIBLE, "false");
        assertEquals(13, HashCodeBuilder.reflectionHashCode(13, 19, sample, false, Sample.class, "d"));
    }

    @ParameterizedTest
    @ValueSource(booleans = { false, true })
    void testReflectionHashCodeStringDoesNotReadProperty(final boolean forceAccessible) {
        System.setProperty(AbstractReflectionTest.FORCE_ACCESSIBLE, Boolean.toString(forceAccessible));
        withCountingProperties(counting -> {
            assertEquals(17 * 37 + "abc".hashCode(), HashCodeBuilder.reflectionHashCode("abc"));
            assertEquals(0, counting.reads);
        });
    }

    @ParameterizedTest
    @ValueSource(booleans = { false, true })
    void testReflectionToStringReadsOnceAcrossFieldsAndSuperclass(final boolean forceAccessible) {
        System.setProperty(AbstractReflectionTest.FORCE_ACCESSIBLE, Boolean.toString(forceAccessible));
        withCountingProperties(counting -> {
            final ReflectionToStringBuilder builder = new ReflectionToStringBuilder(new Sample(4), ToStringStyle.NO_CLASS_NAME_STYLE);
            assertEquals(0, counting.reads);
            assertEquals(forceAccessible ? "[c=3,d=4,a=1,b=2]" : "[c=<null>,d=<null>,a=<null>,b=<null>]", builder.toString());
            assertEquals(forceAccessible, builder.isForceAccessible());
            assertEquals(1, counting.reads);
        });
    }

    @Test
    void testStaticGetterRemainsDynamic() {
        final EqualsBuilder builder = new EqualsBuilder();
        assertTrue(builder.isForceAccessible());
        assertTrue(AbstractReflection.getForceAccessible());
        System.setProperty(AbstractReflectionTest.FORCE_ACCESSIBLE, "false");
        assertFalse(AbstractReflection.getForceAccessible());
        assertTrue(builder.isForceAccessible());
    }
}
