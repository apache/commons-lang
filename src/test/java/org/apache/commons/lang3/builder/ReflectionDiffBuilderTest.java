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

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.math.BigDecimal;
import java.math.BigInteger;
import java.util.Arrays;
import java.util.Objects;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.function.Function;
import java.util.stream.Stream;

import org.apache.commons.lang3.ArrayUtils;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.MethodSource;
import org.junitpioneer.jupiter.ClearSystemProperty;

/**
 * Tests {@link ReflectionDiffBuilder} with default access to private fields unless a test explicitly disables it.
 */
@ClearSystemProperty(key = AbstractReflectionTest.FORCE_ACCESSIBLE)
class ReflectionDiffBuilderTest extends AbstractBuilderTest {

    private static class AtomicIntegerWrapper {

        private /* not final might not matter for the test. */ AtomicInteger value;

        AtomicIntegerWrapper(final int a) {
            value = new AtomicInteger(a);
        }
    }

    /**
     * A node with a private link named {@code self} for the asymmetric cycle test.
     */
    private static final class CycleDiffableNode implements Diffable<CycleDiffableNode> {
        private CycleDiffableNode self;
        @SuppressWarnings("unused")
        private final String value;

        CycleDiffableNode(final String value) {
            this.value = value;
        }

        @Override
        public DiffResult<CycleDiffableNode> diff(final CycleDiffableNode obj) {
            return diffBuilder(obj).build().build();
        }

        /**
         * Configures a reflection diff so tests can override the default field access.
         *
         * @param other the node to compare.
         * @return the configured builder.
         */
        ReflectionDiffBuilder.Builder<CycleDiffableNode> diffBuilder(final CycleDiffableNode other) {
            return ReflectionDiffBuilder.<CycleDiffableNode>builder()
                    .setDiffBuilder(DiffBuilder.<CycleDiffableNode>builder().setLeft(this).setRight(other).setStyle(SHORT_STYLE).build());
        }

        @Override
        public boolean equals(final Object obj) {
            return EqualsBuilder.reflectionEquals(this, obj);
        }

        @Override
        public int hashCode() {
            return HashCodeBuilder.reflectionHashCode(this);
        }
    }

    private static class FloatWrapper {

        private /* not final might not matter for the test. */ float value;

        FloatWrapper(final float a) {
            value = a;
        }
    }

    private static class FloatWrapperEquals {

        private /* not final might not matter for the test. */ float value;

        FloatWrapperEquals(final float a) {
            value = a;
        }

        @Override
        public boolean equals(final Object obj) {
            if (this == obj) {
                return true;
            }
            if (obj == null || getClass() != obj.getClass()) {
                return false;
            }
            final FloatWrapperEquals other = (FloatWrapperEquals) obj;
            return Float.floatToIntBits(value) == Float.floatToIntBits(other.value);
        }

        @Override
        public int hashCode() {
            return Objects.hash(value);
        }
    }

    private static class FloatWrapperWrapper {

        private /* not final might not matter for the test. */ FloatWrapper value;

        FloatWrapperWrapper(final float a) {
            value = new FloatWrapper(a);
        }
    }

    private static final class ObjectField {
        private final Object value;

        ObjectField(final Object value) {
            this.value = value;
        }
    }

    @SuppressWarnings("unused")
    private static final class TypeTestChildClass extends TypeTestClass {
        String field = "a";
    }

    @SuppressWarnings("unused")
    private static class TypeTestClass implements Diffable<TypeTestClass> {

        private static int staticField;
        private final ToStringStyle style = SHORT_STYLE;
        private final boolean booleanField = true;
        private final boolean[] booleanArrayField = { true };
        private final byte byteField = (byte) 0xFF;
        private final byte[] byteArrayField = { (byte) 0xFF };
        private char charField = 'a';
        private char[] charArrayField = { 'a' };
        private final double doubleField = 1.0;
        private final double[] doubleArrayField = { 1.0 };
        private final float floatField = 1.0f;
        private final float[] floatArrayField = { 1.0f };
        int intField = 1;
        private final int[] intArrayField = { 1 };
        private final long longField = 1L;
        private final long[] longArrayField = { 1L };
        private final short shortField = 1;
        private final short[] shortArrayField = { 1 };
        private final Object objectField = null;
        private final Object[] objectArrayField = { null };
        private transient String transientField;
        private BigDecimal bigDecimal = BigDecimal.valueOf(20, 1);
        private BigInteger bigInteger = BigInteger.valueOf(2);
        @DiffExclude
        private String annotatedField = "a";
        private String excludedField = "a";

        @Override
        public DiffResult<TypeTestClass> diff(final TypeTestClass obj) {
            // @formatter:off
            return ReflectionDiffBuilder.<TypeTestClass>builder()
                    .setDiffBuilder(diffBuilder(obj))
                    .setExcludeFieldNames("excludedField")
                    .build()
                    .build();
            // @formatter:on
        }

        DiffBuilder<TypeTestClass> diffBuilder(final TypeTestClass obj) {
            // @formatter:off
            return DiffBuilder.<TypeTestClass>builder()
                .setLeft(this)
                .setRight(obj)
                .setStyle(style)
                .build();
            // @formatter:on
        }

        public DiffResult<TypeTestClass> diffDeprecated(final TypeTestClass obj) {
            return new ReflectionDiffBuilder<>(this, obj, style).setExcludeFieldNames("excludedField").build();
        }

        @Override
        public boolean equals(final Object obj) {
            return EqualsBuilder.reflectionEquals(this, obj, false);
        }

        @Override
        public int hashCode() {
            return HashCodeBuilder.reflectionHashCode(this, false);
        }
    }

    /**
     * Compares wrappers using the equality rules of the wrapped type.
     *
     * @param <T> the wrapped type.
     */
    private static final class ValueWrapper<T> {

        private final T value;

        ValueWrapper(final T value) {
            this.value = value;
        }

        @Override
        public boolean equals(final Object obj) {
            return this == obj || obj instanceof ValueWrapper<?> && Objects.equals(value, ((ValueWrapper<?>) obj).value);
        }

        @Override
        public int hashCode() {
            return Objects.hash(value);
        }
    }

    private static final ToStringStyle SHORT_STYLE = ToStringStyle.SHORT_PREFIX_STYLE;

    /**
     * Checks the difference count and verifies that the cycle guard released all references.
     *
     * @param expected the expected number of differences.
     * @param result the result of comparing the nodes.
     */
    private static void assertCycleDiff(final int expected, final DiffResult<?> result) {
        assertEquals(expected, result.getNumberOfDiffs());
        assertEquals(0, ReflectionDiffBuilder.getCycleGuard().countReferences(), "Cycle guard must be empty after diff");
    }

    /**
     * Checks the difference count using the deprecated constructor and {@link ToStringStyle#JSON_STYLE}.
     *
     * @param <T> the type of the objects to compare.
     * @param expected the expected number of differences.
     * @param left the left object.
     * @param right the right object.
     * @return the result for further assertions.
     * @see <a href="https://issues.apache.org/jira/browse/LANG-1708">LANG-1708</a>
     */
    private static <T> DiffResult<T> assertDiffCount(final int expected, final T left, final T right) {
        final DiffResult<T> result = new ReflectionDiffBuilder<>(left, right, ToStringStyle.JSON_STYLE).build();
        assertEquals(expected, result.getNumberOfDiffs());
        return result;
    }

    /**
     * Checks the difference count using both the builder and the deprecated constructor.
     *
     * @param expected the expected number of differences.
     * @param left the left object.
     * @param right the right object.
     */
    private static void assertDiffCountForBothBuilders(final int expected, final TypeTestClass left, final TypeTestClass right) {
        assertEquals(expected, left.diff(right).getNumberOfDiffs(), "Builder");
        assertEquals(expected, left.diffDeprecated(right).getNumberOfDiffs(), "Deprecated constructor");
    }

    /**
     * Checks wrapper equality explicitly because comparing the fields can also produce an empty diff.
     *
     * @param <T> the wrapped type.
     * @param left the left wrapper.
     * @param right the right wrapper.
     */
    private static <T> void assertEqualWrappers(final ValueWrapper<T> left, final ValueWrapper<T> right) {
        assertEquals(left, right);
        assertDiffCount(0, left, right);
    }

    /**
     * Checks that changing the returned array affects neither the exclusions nor the resulting differences.
     *
     * @param builder the configured builder.
     * @param expectedNames the sorted exclusions, including duplicates.
     * @param expectedDiffs the names of the fields that should still differ.
     */
    private static void assertExcludedFields(final ReflectionDiffBuilder<?> builder, final String[] expectedNames, final String[] expectedDiffs) {
        final String[] names = builder.getExcludeFieldNames();
        assertArrayEquals(expectedNames, names);
        Arrays.fill(names, "other");
        assertArrayEquals(expectedNames, builder.getExcludeFieldNames());
        final DiffResult<?> result = builder.build();
        assertEquals(expectedDiffs.length, result.getNumberOfDiffs());
        assertArrayEquals(expectedDiffs, result.getDiffs().stream().map(Diff::getFieldName).sorted().toArray(String[]::new));
    }

    /**
     * Checks that the single difference retains the original wrapped objects.
     *
     * @param <T> the wrapper type.
     * @param left the left wrapper.
     * @param right the right wrapper.
     * @param value extracts the wrapped object.
     */
    private static <T> void assertWrappedValueDiff(final T left, final T right, final Function<T, ?> value) {
        final Diff<?> diff = assertDiffCount(1, left, right).getDiffs().get(0);
        assertSame(value.apply(left), diff.getKey());
        assertSame(value.apply(right), diff.getValue());
    }

    /**
     * Supplies input names, the expected exclusions, and the fields remaining in the diff.
     *
     * @return the field exclusion cases.
     */
    static Stream<Arguments> excludeFieldNames() {
        final String[] none = ArrayUtils.EMPTY_STRING_ARRAY;
        final String[] charOnly = { "charField" };
        final String[] intOnly = { "intField" };
        final String[] repeated = { "intField", "intField" };
        final String[] both = { "charField", "intField" };
        return Stream.of(
                Arguments.of(null, none, both),
                Arguments.of(none, none, both),
                Arguments.of(new String[] { null, null }, none, both),
                Arguments.of(new String[] { "charField", null }, charOnly, intOnly),
                Arguments.of(intOnly, intOnly, charOnly),
                Arguments.of(repeated, repeated, charOnly),
                Arguments.of(new String[] { "intField", "charField" }, both, none),
                Arguments.of(new String[] { "intField", null, "charField", "intField" }, new String[] { "charField", "intField", "intField" }, none));
    }

    /**
     * Links the nodes in order and closes the cycle. A single value creates a self-reference.
     *
     * @param firstValue the first node's value.
     * @param otherValues the remaining nodes' values.
     * @return the first node.
     */
    private static CycleDiffableNode newCycle(final String firstValue, final String... otherValues) {
        final CycleDiffableNode first = new CycleDiffableNode(firstValue);
        CycleDiffableNode current = first;
        for (final String value : otherValues) {
            current.self = new CycleDiffableNode(value);
            current = current.self;
        }
        current.self = first;
        return first;
    }

    @Test
    void testArrayDifference() {
        final TypeTestClass firstObject = new TypeTestClass();
        firstObject.charArrayField = new char[] { 'c' };
        assertDiffCountForBothBuilders(1, firstObject, new TypeTestClass());
    }

    @Test
    void testBigDecimalDifference() {
        final TypeTestClass firstObject = new TypeTestClass();
        // 2.0 is not equal to 2.00, see BigDecimal#equals()
        firstObject.bigDecimal = BigDecimal.valueOf(200, 2);
        assertDiffCountForBothBuilders(1, firstObject, new TypeTestClass());
    }

    @Test
    void testBigIntegerDifference() {
        final TypeTestClass firstObject = new TypeTestClass();
        firstObject.bigInteger = BigInteger.valueOf(100);
        assertDiffCountForBothBuilders(1, firstObject, new TypeTestClass());
    }

    @Test
    void testBuilderGetAndSetForceAccessible() {
        final TypeTestClass first = new TypeTestClass();
        final TypeTestClass second = new TypeTestClass();
        final ReflectionDiffBuilder.Builder<TypeTestClass> builder = ReflectionDiffBuilder.<TypeTestClass>builder()
                .setDiffBuilder(DiffBuilder.<TypeTestClass>builder().setLeft(first).setRight(second).build())
                .setForceAccessible(true);
        final ReflectionDiffBuilder<TypeTestClass> diffBuilder = builder.get();
        assertNotNull(diffBuilder);
        assertTrue(diffBuilder.isForceAccessible());
        assertEquals(0, diffBuilder.build().getNumberOfDiffs());
    }

    @Test
    void testCycleAsymmetric() {
        final DiffResult<CycleDiffableNode> result = newCycle("a").diff(new CycleDiffableNode("a"));
        assertCycleDiff(1, result);
        assertEquals("self", result.getDiffs().get(0).getFieldName());
    }

    @Test
    void testCycleMutuallyReferential() {
        final CycleDiffableNode first = newCycle("node", "node");
        final CycleDiffableNode second = newCycle("node", "node");
        assertCycleDiff(0, first.diff(second));
    }

    @Test
    void testCycleMutuallyReferentialWithDifference() {
        final CycleDiffableNode first = newCycle("nodeA", "nodeB");
        final CycleDiffableNode second = newCycle("nodeA", "nodeChanged");
        assertCycleDiff(1, first.diff(second));
    }

    @Test
    void testCycleSelfReferential() {
        assertCycleDiff(0, newCycle("a").diff(newCycle("a")));
    }

    @Test
    void testCycleSelfReferentialWithDifference() {
        assertCycleDiff(2, newCycle("a").diff(newCycle("b")));
    }

    @Test
    void testCycleThreeNode() {
        final CycleDiffableNode first = newCycle("a", "b", "c");
        final CycleDiffableNode second = newCycle("a", "b", "c");
        assertCycleDiff(0, first.diff(second));
    }

    @Test
    void testCycleThreeNodeWithDifference() {
        final CycleDiffableNode first = newCycle("a", "b", "c");
        final CycleDiffableNode second = newCycle("a", "b", "changed");
        assertCycleDiff(1, first.diff(second));
    }

    @Test
    void testCycleWithNullReference() {
        assertCycleDiff(0, new CycleDiffableNode("a").diff(new CycleDiffableNode("a")));
    }

    @Test
    void testDifferenceInInherited_field() {
        final TypeTestChildClass firstObject = new TypeTestChildClass();
        firstObject.intField = 99;
        assertDiffCountForBothBuilders(1, firstObject, new TypeTestChildClass());
    }

    @Test
    void testForceAccessibleFalseWithCycle() {
        final ReflectionDiffBuilder<CycleDiffableNode> diffBuilder = newCycle("a").diffBuilder(newCycle("a")).setForceAccessible(false).get();
        assertNotNull(diffBuilder);
        assertFalse(diffBuilder.isForceAccessible());
        assertCycleDiff(0, diffBuilder.build());
    }

    /**
     * Verifies that the diff skips private fields even though the nodes' {@code equals} method can read them.
     */
    @Test
    void testForceAccessibleFalseWithUnequalCyclicNodes() {
        final CycleDiffableNode first = newCycle("a");
        final CycleDiffableNode second = newCycle("b");
        assertNotEquals(first, second);
        assertCycleDiff(0, first.diffBuilder(second).setForceAccessible(false).build().build());
    }

    @Test
    void testGetDiffAtomicInteger() {
        final AtomicInteger a = new AtomicInteger(1);
        final AtomicInteger b = new AtomicInteger(1);
        assertDiffCount(0, a, b);
        assertDiffCount(0, a, a);
        assertDiffCount(1, new AtomicInteger(1), new AtomicInteger(2));
    }

    @Test
    void testGetDiffAtomicIntegerWrapper() {
        final AtomicIntegerWrapper a = new AtomicIntegerWrapper(1);
        final AtomicIntegerWrapper b = new AtomicIntegerWrapper(1);
        assertWrappedValueDiff(a, b, wrapper -> wrapper.value);
        assertDiffCount(0, a, a);
    }

    @Test
    void testGetDiffFloatWrapper() {
        final FloatWrapper a = new FloatWrapper(1f);
        final FloatWrapper b = new FloatWrapper(1f);
        assertDiffCount(0, a, b);
        assertDiffCount(0, a, a);
        assertDiffCount(1, new FloatWrapper(1f), new FloatWrapper(2f));
    }

    @Test
    void testGetDiffFloatWrapperDeepEquals() {
        final ValueWrapper<FloatWrapperEquals> a = new ValueWrapper<>(new FloatWrapperEquals(1f));
        final ValueWrapper<FloatWrapperEquals> b = new ValueWrapper<>(new FloatWrapperEquals(1f));
        assertEqualWrappers(a, b);
        assertDiffCount(0, a, a);
        assertEqualWrappers(a, new ValueWrapper<>(a.value));
        assertWrappedValueDiff(a, new ValueWrapper<>(new FloatWrapperEquals(2f)), wrapper -> wrapper.value);
    }

    @Test
    void testGetDiffFloatWrapperEquals() {
        final FloatWrapperEquals a = new FloatWrapperEquals(1f);
        final FloatWrapperEquals b = new FloatWrapperEquals(1f);
        assertDiffCount(0, a, b);
        assertDiffCount(0, a, a);
        assertDiffCount(1, new FloatWrapperEquals(1f), new FloatWrapperEquals(2f));
    }

    @Test
    void testGetDiffFloatWrapperWrapper() {
        final FloatWrapperWrapper a = new FloatWrapperWrapper(1f);
        final FloatWrapperWrapper b = new FloatWrapperWrapper(1f);
        assertWrappedValueDiff(a, b, wrapper -> wrapper.value);
        assertDiffCount(0, a, a);
        assertDiffCount(1, new FloatWrapperWrapper(1f), new FloatWrapperWrapper(2f));
    }

    @Test
    void testGetDiffFloatWrapperWrapperEquals() {
        final ValueWrapper<FloatWrapper> a = new ValueWrapper<>(new FloatWrapper(1f));
        final ValueWrapper<FloatWrapper> b = new ValueWrapper<>(new FloatWrapper(1f));
        assertNotEquals(a, b);
        assertWrappedValueDiff(a, b, wrapper -> wrapper.value);
        assertDiffCount(0, a, a);
        assertEqualWrappers(a, new ValueWrapper<>(a.value));
        assertWrappedValueDiff(a, new ValueWrapper<>(new FloatWrapper(2f)), wrapper -> wrapper.value);
    }

    @ParameterizedTest(name = "{0}")
    @MethodSource("excludeFieldNames")
    void testGetExcludeFieldNames(final String[] names, final String[] expectedNames, final String[] expectedDiffs) {
        final TypeTestClass left = new TypeTestClass();
        left.charField = 'b';
        left.intField = 2;
        final TypeTestClass right = new TypeTestClass();
        final ReflectionDiffBuilder.Builder<TypeTestClass> builder = ReflectionDiffBuilder.<TypeTestClass>builder().setDiffBuilder(left.diffBuilder(right));
        final ReflectionDiffBuilder<TypeTestClass> deprecated = new ReflectionDiffBuilder<>(left, right, SHORT_STYLE);
        // Clearing the exclusions must make the change to charField visible again.
        final String[] input = ArrayUtils.clone(names);
        builder.setExcludeFieldNames("charField", "excludedField").setExcludeFieldNames(input);
        assertArrayEquals(names, input, "Builder");
        deprecated.setExcludeFieldNames("charField", "excludedField").setExcludeFieldNames(input);
        assertArrayEquals(names, input, "Deprecated setter");
        if (input != null) {
            Arrays.fill(input, "other");
        }
        assertExcludedFields(builder.build(), expectedNames, expectedDiffs);
        assertExcludedFields(deprecated, expectedNames, expectedDiffs);
    }

    @Test
    void testGetExcludeFieldNamesEmpty() {
        final TypeTestClass left = new TypeTestClass();
        final TypeTestClass right = new TypeTestChildClass();
        final ReflectionDiffBuilder<TypeTestClass> builder = ReflectionDiffBuilder.<TypeTestClass>builder().setDiffBuilder(left.diffBuilder(right)).build();
        final String[] none = ArrayUtils.EMPTY_STRING_ARRAY;
        assertExcludedFields(builder, none, none);
        assertExcludedFields(new ReflectionDiffBuilder<>(left, right, SHORT_STYLE), none, none);
    }

    @ParameterizedTest(name = "{0} vs {1}")
    @MethodSource("incompatibleArrays")
    void testIncompatibleArrayFields(final Object left, final Object right) {
        final DiffResult<ObjectField> result = ReflectionDiffBuilder.<ObjectField>builder()
                .setDiffBuilder(DiffBuilder.<ObjectField>builder().setLeft(new ObjectField(left)).setRight(new ObjectField(right))
                        .setStyle(SHORT_STYLE).build())
                .setForceAccessible(true).build().build();
        assertEquals(1, result.getNumberOfDiffs());
        final Diff<?> diff = result.getDiffs().get(0);
        assertEquals("value", diff.getFieldName());
        assertSame(left, diff.getLeft());
        assertSame(right, diff.getRight());
    }

    @Test
    void testNoDiffBuilderSet() {
        assertThrows(NullPointerException.class, () -> ReflectionDiffBuilder.<TypeTestClass>builder().build());
    }

    @Test
    void testNoDifferences() {
        assertDiffCountForBothBuilders(0, new TypeTestClass(), new TypeTestClass());
    }

    @Test
    void testNoDifferencesDiffExcludeAnnotatedField() {
        final TypeTestClass firstObject = new TypeTestClass();
        firstObject.annotatedField = "b";
        assertDiffCountForBothBuilders(0, firstObject, new TypeTestClass());
    }

    @Test
    void testNoDifferencesDiffExcludedFieldAndExcludeAnnotatedField() {
        final TypeTestClass firstObject = new TypeTestClass();
        firstObject.excludedField = "b";
        firstObject.annotatedField = "b";
        assertDiffCountForBothBuilders(0, firstObject, new TypeTestClass());
    }

    @Test
    void testNoDifferencesExcludedField() {
        final TypeTestClass firstObject = new TypeTestClass();
        firstObject.excludedField = "b";
        assertDiffCountForBothBuilders(0, firstObject, new TypeTestClass());
    }

    @Test
    void testNoDifferencesInheritance() {
        assertDiffCountForBothBuilders(0, new TypeTestChildClass(), new TypeTestChildClass());
    }

    @Test
    void testPrimitiveDifference() {
        final TypeTestClass firstObject = new TypeTestClass();
        firstObject.charField = 'c';
        assertDiffCountForBothBuilders(1, firstObject, new TypeTestClass());
    }

    @Test
    void testRetention() throws ReflectiveOperationException {
        TestClassBuilder.forEachInstancePair("testRecursive", (left, right) -> assertNotNull(new ReflectionDiffBuilder<>(left, right, SHORT_STYLE).build()));
    }

    @Test
    void testTransientFieldDifference() {
        final TypeTestClass firstObject = new TypeTestClass();
        firstObject.transientField = "a";
        final TypeTestClass secondObject = new TypeTestClass();
        secondObject.transientField = "b";
        assertDiffCountForBothBuilders(0, firstObject, secondObject);

        // equals() ignores transient fields. Change an excluded field so both builders inspect the fields.
        firstObject.excludedField = "b";
        assertNotEquals(firstObject, secondObject);
        assertDiffCountForBothBuilders(0, firstObject, secondObject);
    }

}
