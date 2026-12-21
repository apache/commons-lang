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

import static org.apache.commons.lang3.LangAssertions.assertNullPointerException;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.lang.reflect.Array;
import java.lang.reflect.Constructor;
import java.net.URL;
import java.net.URLClassLoader;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Comparator;
import java.util.List;
import java.util.Objects;
import java.util.function.ToIntFunction;

import org.apache.commons.lang3.function.TriFunction;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.MethodSource;
import org.junit.jupiter.params.provider.ValueSource;

/**
 * Tests {@link CompareToBuilder}.
 */
class CompareToBuilderTest extends AbstractBuilderTest {

    /**
     * Wraps a comparison in a builder. Multiple instances can form a finite chain of delegates.
     */
    private static final class DelegatingComparator implements Comparator<String> {
        private final Comparator<String> delegate;

        DelegatingComparator(final Comparator<String> delegate) {
            this.delegate = delegate;
        }

        @Override
        public int compare(final String left, final String right) {
            return new CompareToBuilder().append(left, right, delegate).toComparison();
        }
    }

    /**
     * Creates a fresh null-handling comparator on each visit, even when the successor points back to this node.
     */
    private static final class LinkedValue implements Comparable<LinkedValue> {
        private static final Comparator<LinkedValue> BY_VALUE = Comparator.comparingInt(node -> node.value);

        private LinkedValue next;
        private final int value;

        LinkedValue(final int value) {
            this.value = value;
        }

        @Override
        public int compareTo(final LinkedValue other) {
            return new CompareToBuilder().append(next, other.next, Comparator.nullsFirst(Comparator.naturalOrder()))
                    .append(this, other, BY_VALUE).toComparison();
        }
    }

    /**
     * Declares a field whose type the test class loader hides.
     */
    public static class ParentWithOptionalField {
        public TestObject optional;
    }

    /**
     * Declares a public field that can decide the comparison before the superclass is inspected.
     */
    public static final class RankedChild extends ParentWithOptionalField {
        public int rank;
    }

    static class TestObject implements Comparable<TestObject> {
        private int a;
        TestObject(final int a) {
            this.a = a;
        }
        @Override
        public int compareTo(final TestObject rhs) {
            return Integer.compare(a, rhs.a);
        }

        @Override
        public boolean equals(final Object o) {
            if (o == this) {
                return true;
            }
            if (!(o instanceof TestObject)) {
                return false;
            }
            final TestObject rhs = (TestObject) o;
            return a == rhs.a;
        }

        public int getA() {
            return a;
        }

        @Override
        public int hashCode() {
            return a;
        }
        public void setA(final int a) {
            this.a = a;
        }
    }

    static class TestSubObject extends TestObject {
        private int b;

        TestSubObject() {
            super(0);
        }

        TestSubObject(final int a, final int b) {
            super(a);
            this.b = b;
        }

        @Override
        public boolean equals(final Object o) {
            if (o == this) {
                return true;
            }
            if (!(o instanceof TestSubObject)) {
                return false;
            }
            final TestSubObject rhs = (TestSubObject) o;
            return super.equals(o) && b == rhs.b;
        }

        @Override
        public int hashCode() {
            return Objects.hash(getA(), b);
        }
    }

    static class TestTransientSubObject extends TestObject {
        @SuppressWarnings("unused")
        private final transient int t;
        TestTransientSubObject(final int a, final int t) {
            super(a);
            this.t = t;
        }
    }

    /**
     * Checks array ordering through the append overload selected by the caller.
     *
     * @param <T> the array type.
     * @param array the array to compare.
     * @param equal a distinct array with the same elements.
     * @param greater an array with a greater last element.
     * @param longer an array with an extra element.
     * @param append the typed append method.
     */
    private static <T> void assertArrayComparison(final T array, final T equal, final T greater, final T longer,
            final TriFunction<CompareToBuilder, T, T, CompareToBuilder> append) {
        final Comparator<T> comparator = (left, right) -> append.apply(new CompareToBuilder(), left, right).toComparison();
        assertEquals(0, comparator.compare(array, array));
        assertEquals(0, comparator.compare(array, equal));
        assertTrue(comparator.compare(array, longer) < 0);
        assertTrue(comparator.compare(longer, array) > 0);
        assertTrue(comparator.compare(greater, equal) > 0);
        assertTrue(comparator.compare(equal, greater) < 0);
        assertTrue(comparator.compare(greater, null) > 0);
        assertEquals(0, comparator.compare(null, null));
        assertTrue(comparator.compare(null, greater) < 0);
    }

    /**
     * Checks arrays of distinct, comparable objects through the selected append overload.
     *
     * @param append the operation that passes the arrays as {@code Object[]} or {@code Object}.
     */
    private static void assertObjectArrayComparison(final TriFunction<CompareToBuilder, TestObject[], TestObject[], CompareToBuilder> append) {
        final TestObject[] array = { new TestObject(4), new TestObject(5) };
        final TestObject[] equal = { new TestObject(4), new TestObject(5) };
        final TestObject[] greater = { new TestObject(4), new TestObject(7) };
        final TestObject[] longer = { new TestObject(4), new TestObject(5), new TestObject(6) };
        assertArrayComparison(array, equal, greater, longer, append);
    }

    /**
     * Checks object ordering through {@link CompareToBuilder#toComparison()} or {@link CompareToBuilder#build()}.
     *
     * @param finish the method that returns the comparison result.
     */
    private static void assertObjectComparison(final ToIntFunction<CompareToBuilder> finish) {
        final Comparator<TestObject> comparator = (left, right) -> finish.applyAsInt(new CompareToBuilder().append(left, right));
        final TestObject o1 = new TestObject(4);
        final TestObject o2 = new TestObject(4);
        assertEquals(0, comparator.compare(o1, o1));
        assertEquals(0, comparator.compare(o1, o2));
        o2.setA(5);
        assertTrue(comparator.compare(o1, o2) < 0);
        assertTrue(comparator.compare(o2, o1) > 0);

        assertTrue(comparator.compare(o1, null) > 0);
        assertEquals(0, comparator.compare(null, null));
        assertTrue(comparator.compare(null, o1) < 0);
    }

    /**
     * Checks the comparison contract for three ordered objects and a distinct object that compares as equal to the first.
     * With forced access, {@code x < y < z}. Without it, all four objects compare as equal because their fields are private.
     *
     * @param x the first object.
     * @param equal a distinct object equal to {@code x} under the selected field filters.
     * @param y the second object.
     * @param z the third object.
     * @param testTransients whether to include transient fields.
     * @param excludeFields the fields to exclude.
     */
    private static void assertReflectionCompareContract(final TestObject x, final TestObject equal, final TestObject y, final TestObject z,
            final boolean testTransients, final String... excludeFields) {
        final Comparator<TestObject> comparator = (lhs, rhs) ->
                Integer.signum(CompareToBuilder.reflectionCompare(lhs, rhs, testTransients, null, excludeFields));
        assertEquals(0, comparator.compare(x, x));
        assertEquals(0, comparator.compare(y, y));
        assertEquals(0, comparator.compare(z, z));

        final int xy = comparator.compare(x, y);
        assertEquals(isForceAccessible() ? -1 : 0, xy);
        assertEquals(xy, comparator.compare(y, z));
        assertEquals(xy, comparator.compare(x, z));
        assertEquals(-xy, comparator.compare(y, x));
        assertEquals(-xy, comparator.compare(z, y));
        assertEquals(-xy, comparator.compare(z, x));

        // Objects that compare as equal must have the same ordering relative to a third object.
        assertEquals(0, comparator.compare(x, equal));
        assertEquals(0, comparator.compare(equal, x));
        assertEquals(xy, comparator.compare(equal, y));
        assertEquals(-xy, comparator.compare(y, equal));

        assertTrue(EqualsBuilder.reflectionEquals(x, equal, testTransients, null, excludeFields));
        assertEquals(xy == 0, EqualsBuilder.reflectionEquals(x, y, testTransients, null, excludeFields));
    }

    /**
     * Checks ordering and preservation of an earlier result for every pair of values using the selected primitive overload.
     *
     * @param <T> the boxed primitive type.
     * @param append the operation that unboxes both arguments and calls the primitive append method.
     * @param values the values in strictly increasing order.
     */
    @SafeVarargs
    private static <T> void assertScalarComparison(final TriFunction<CompareToBuilder, T, T, CompareToBuilder> append, final T... values) {
        for (int i = 0; i < values.length; i++) {
            final T left = values[i];
            for (int j = 0; j < values.length; j++) {
                final T right = values[j];
                final int comparison = append.apply(new CompareToBuilder(), left, right).toComparison();
                assertEquals(Integer.compare(i, j), Integer.signum(comparison), () -> "Comparing " + formatScalar(left) + " to " + formatScalar(right));
                assertEquals(7, append.apply(new CompareToBuilder().appendSuper(7), left, right).toComparison());
            }
        }
    }

    @Test
    void testAppendSuper() {
        final TestObject o1 = new TestObject(4);
        final TestObject o2 = new TestObject(5);
        assertEquals(0, new CompareToBuilder().appendSuper(0).append(o1, o1).toComparison());
        assertTrue(new CompareToBuilder().appendSuper(0).append(o1, o2).toComparison() < 0);
        assertTrue(new CompareToBuilder().appendSuper(0).append(o2, o1).toComparison() > 0);

        assertTrue(new CompareToBuilder().appendSuper(-1).append(o1, o1).toComparison() < 0);
        assertTrue(new CompareToBuilder().appendSuper(-1).append(o1, o2).toComparison() < 0);

        assertTrue(new CompareToBuilder().appendSuper(1).append(o1, o1).toComparison() > 0);
        assertTrue(new CompareToBuilder().appendSuper(1).append(o1, o2).toComparison() > 0);
    }

    @Test
    void testArrayComparisonOrder() {
        final int[] shorter = { 9 };
        final int[] longer = { 1, 2, 3 };
        assertEquals(-1, new CompareToBuilder().append(shorter, longer).toComparison());
        assertEquals(1, new CompareToBuilder().append(longer, shorter).toComparison());
        assertEquals(-1, new CompareToBuilder().append(null, new int[0]).toComparison());
        assertEquals(7, new CompareToBuilder().appendSuper(7).append(null, shorter).append(shorter, longer).toComparison());
    }

    @Test
    void testArrayUsesOverriddenAppend() {
        final List<Integer> leftValues = new ArrayList<>();
        final CompareToBuilder builder = new CompareToBuilder() {
            @Override
            public CompareToBuilder append(final int lhs, final int rhs) {
                leftValues.add(lhs);
                return super.append(rhs, lhs);
            }
        };
        assertEquals(1, builder.append(new int[] { 1, 2, 3 }, new int[] { 1, 3, 2 }).toComparison());
        assertEquals(Arrays.asList(1, 2), leftValues);
    }

    @Test
    void testBoolean() {
        assertScalarComparison((builder, left, right) -> builder.append(left.booleanValue(), right.booleanValue()), false, true);
    }

    @Test
    void testBooleanArray() {
        final boolean[] array = { true, false };
        assertArrayComparison(array, array.clone(), new boolean[] { true, true }, new boolean[] { true, false, true }, CompareToBuilder::append);
    }

    @Test
    void testByte() {
        assertScalarComparison((builder, left, right) -> builder.append(left.byteValue(), right.byteValue()),
                Byte.MIN_VALUE, (byte) 1, (byte) 2, Byte.MAX_VALUE);
    }

    @Test
    void testByteArray() {
        final byte[] array = { 5, 6 };
        assertArrayComparison(array, array.clone(), new byte[] { 5, 7 }, new byte[] { 5, 6, 7 }, CompareToBuilder::append);
    }

    @Test
    void testChar() {
        assertScalarComparison((builder, left, right) -> builder.append(left.charValue(), right.charValue()),
                Character.MIN_VALUE, (char) 1, (char) 2, Character.MAX_VALUE);
    }

    @Test
    void testCharArray() {
        final char[] array = { 5, 6 };
        assertArrayComparison(array, array.clone(), new char[] { 5, 7 }, new char[] { 5, 6, 7 }, CompareToBuilder::append);
    }

    /**
     * Mutually-referential {@code Object[]}s: {@code a[0] = b}, {@code b[0] = a}, with {@code a != b}. The recursion is
     * {@code append(a,b) -> append(a[0]=b, b[0]=a) -> append(b,a) ->
     * append(b[0]=a, a[0]=b) -> append(a,b)}, never terminating.
     */
    @Test
    void testCycleMutuallyReferentialObjectArrays() {
        final Object[] a = new Object[1];
        final Object[] b = new Object[1];
        a[0] = b;
        b[0] = a;
        assertEquals(0, new CompareToBuilder().append(a, b, null).toComparison());
        assertEquals(0, new CompareToBuilder().append((Object) a, (Object) b, null).toComparison());
    }

    /**
     * The first elements revisit the same pair in reverse order, so the second elements must decide the original pair's order.
     */
    @Test
    void testCycleMutuallyReferentialObjectArraysWithDifference() {
        final Object[] left = { null, 1 };
        final Object[] right = { null, 2 };
        left[0] = right;
        right[0] = left;
        assertEquals(-1, new CompareToBuilder().append(left, right).toComparison());
        assertEquals(-1, new CompareToBuilder().append((Object) left, (Object) right).toComparison());
        final Comparator<Integer> reverse = Comparator.reverseOrder();
        assertEquals(1, new CompareToBuilder().append(left, right, reverse).toComparison());
        assertEquals(1, new CompareToBuilder().append((Object) left, (Object) right, reverse).toComparison());
    }

    /**
     * Two distinct self-referential {@code Object[]}s: {@code a[0] = a}, {@code b[0] = b}, with {@code a != b}. The recursion is
     * {@code append(a,b) -> append(a[0]=a, b[0]=b) -> append(a,b)}, never terminating.
     */
    @Test
    void testCycleTwoDistinctSelfReferentialObjectArrays() {
        final Object[] a = new Object[1];
        final Object[] b = new Object[1];
        a[0] = a;
        b[0] = b;
        assertEquals(0, new CompareToBuilder().append(a, b, null).toComparison());
        assertEquals(0, new CompareToBuilder().append((Object) a, (Object) b, null).toComparison());
    }

    @Test
    void testCycleWithBranchingFreshComparators() {
        final class BranchingComparator implements Comparator<String> {
            private int visits;

            @Override
            public int compare(final String left, final String right) {
                visits++;
                assertTrue(visits <= 100, "Repeated delegation should stop before exploring every branch");
                return new CompareToBuilder().append(left, right, Comparator.nullsFirst(this))
                        .append(left, right, Comparator.nullsFirst(this)).toComparison();
            }
        }
        assertEquals(0, new CompareToBuilder().append("a", "b", new BranchingComparator()).toComparison());
        assertEquals(0, CompareToBuilder.getCycleGuard().countReferences());
    }

    @ParameterizedTest
    @ValueSource(ints = { 1, 2, CycleGuard.LEVELS + 1, 100 })
    void testCycleWithFreshComparator(final int size) {
        final LinkedValue left = new LinkedValue(1);
        final LinkedValue right = new LinkedValue(2);
        for (final LinkedValue head : new LinkedValue[] { left, right }) {
            LinkedValue tail = head;
            for (int i = 1; i < size; i++) {
                tail.next = new LinkedValue(0);
                tail = tail.next;
            }
            tail.next = head;
        }
        assertTrue(left.compareTo(right) < 0);
        assertTrue(right.compareTo(left) > 0);
        assertTrue(new CompareToBuilder().append(left, right).toComparison() < 0);
        assertEquals(0, CompareToBuilder.getCycleGuard().countReferences());
    }

    @Test
    void testDouble() {
        assertScalarComparison((builder, left, right) -> builder.append(left.doubleValue(), right.doubleValue()),
                Double.NEGATIVE_INFINITY, -Double.MAX_VALUE, -Double.MIN_VALUE, -0.0, 0.0, Double.MIN_VALUE, 1.0, 2.0, Double.MAX_VALUE,
                Double.POSITIVE_INFINITY, Double.NaN);
    }

    @Test
    void testDoubleArray() {
        final double[] array = { 5, 6 };
        assertArrayComparison(array, array.clone(), new double[] { 5, 7 }, new double[] { 5, 6, 7 }, CompareToBuilder::append);
    }

    @Test
    void testFirstNonZeroComparison() {
        assertEquals(Character.compare('a', 'z'), new CompareToBuilder().append(1, 1).append('a', 'z').append(true, false).appendSuper(7).toComparison());
    }

    @Test
    void testFloat() {
        assertScalarComparison((builder, left, right) -> builder.append(left.floatValue(), right.floatValue()),
                Float.NEGATIVE_INFINITY, -Float.MAX_VALUE, -Float.MIN_VALUE, -0.0f, 0.0f, Float.MIN_VALUE, 1.0f, 2.0f, Float.MAX_VALUE,
                Float.POSITIVE_INFINITY, Float.NaN);
    }

    @Test
    void testFloatArray() {
        final float[] array = { 5, 6 };
        assertArrayComparison(array, array.clone(), new float[] { 5, 7 }, new float[] { 5, 6, 7 }, CompareToBuilder::append);
    }

    @Test
    void testInt() {
        assertScalarComparison((builder, left, right) -> builder.append(left.intValue(), right.intValue()),
                Integer.MIN_VALUE, 1, 2, Integer.MAX_VALUE);
    }

    @Test
    void testIntArray() {
        final int[] array = { 5, 6 };
        assertArrayComparison(array, array.clone(), new int[] { 5, 7 }, new int[] { 5, 6, 7 }, CompareToBuilder::append);
    }

    @Test
    void testLong() {
        assertScalarComparison((builder, left, right) -> builder.append(left.longValue(), right.longValue()),
                Long.MIN_VALUE, 1L, 2L, Long.MAX_VALUE);
    }

    @Test
    void testLongArray() {
        final long[] array = { 5, 6 };
        assertArrayComparison(array, array.clone(), new long[] { 5, 7 }, new long[] { 5, 6, 7 }, CompareToBuilder::append);
    }

    @ParameterizedTest(name = "{0}")
    @MethodSource("nestedPrimitiveArrays")
    void testNestedPrimitiveArrays(final Object[] array, final Object[] equal, final Object[] longer, final Object greater) {
        assertEquals(0, new CompareToBuilder().append(array, array).toComparison());
        assertEquals(0, new CompareToBuilder().append(array, equal).toComparison());
        assertTrue(new CompareToBuilder().append(array, longer).toComparison() < 0);
        assertTrue(new CompareToBuilder().append(longer, array).toComparison() > 0);

        Array.set(array[1], 1, greater);
        assertTrue(new CompareToBuilder().append(array, equal).toComparison() > 0);
        assertTrue(new CompareToBuilder().append(equal, array).toComparison() < 0);
    }

    @Test
    void testObject() {
        assertObjectComparison(CompareToBuilder::toComparison);
    }

    @Test
    void testObjectArray() {
        assertObjectArrayComparison(CompareToBuilder::append);
    }

    @Test
    void testObjectArrayComparator() {
        final String[] lhs = { "a", "b" };
        final String[] rhs = { "A", "B" };
        assertEquals(0, new CompareToBuilder().append(lhs, rhs, String.CASE_INSENSITIVE_ORDER).toComparison());
        assertEquals(1, new CompareToBuilder().append(lhs, new String[] { "z" }, String.CASE_INSENSITIVE_ORDER).toComparison());
    }

    @Test
    void testObjectArrayHiddenByObject() {
        assertObjectArrayComparison((builder, left, right) -> builder.append((Object) left, (Object) right));
    }

    @Test
    void testObjectBuild() {
        assertObjectComparison(CompareToBuilder::build);
    }

    @Test
    void testObjectComparator() {
        final String o1 = "Fred";
        String o2 = "Fred";
        assertEquals(0, new CompareToBuilder().append(o1, o1, String.CASE_INSENSITIVE_ORDER).toComparison());
        assertEquals(0, new CompareToBuilder().append(o1, o2, String.CASE_INSENSITIVE_ORDER).toComparison());
        o2 = "FRED";
        assertEquals(0, new CompareToBuilder().append(o1, o2, String.CASE_INSENSITIVE_ORDER).toComparison());
        assertEquals(0, new CompareToBuilder().append(o2, o1, String.CASE_INSENSITIVE_ORDER).toComparison());
        o2 = "FREDA";
        assertTrue(new CompareToBuilder().append(o1, o2, String.CASE_INSENSITIVE_ORDER).toComparison() < 0);
        assertTrue(new CompareToBuilder().append(o2, o1, String.CASE_INSENSITIVE_ORDER).toComparison() > 0);

        assertTrue(new CompareToBuilder().append(o1, null, String.CASE_INSENSITIVE_ORDER).toComparison() > 0);
        assertEquals(0, new CompareToBuilder().append(null, null, String.CASE_INSENSITIVE_ORDER).toComparison());
        assertTrue(new CompareToBuilder().append(null, o1, String.CASE_INSENSITIVE_ORDER).toComparison() < 0);
    }

    @ParameterizedTest
    @ValueSource(ints = { 1, 2, 32, 33 })
    void testObjectComparatorDelegatesToAnotherComparator(final int wrappers) {
        Comparator<String> comparator = String.CASE_INSENSITIVE_ORDER;
        for (int i = 0; i < wrappers; i++) {
            comparator = new DelegatingComparator(comparator);
        }
        assertTrue(new CompareToBuilder().append("a", "B", comparator).toComparison() < 0);
        assertTrue(new CompareToBuilder().append("B", "a", comparator).toComparison() > 0);
    }

    @Test
    void testObjectComparatorDelegatesToNaturalOrder() {
        final Comparator<String> comparator = new DelegatingComparator(null);
        assertTrue(new CompareToBuilder().append("a", "B", comparator).toComparison() > 0);
    }

    @Test
    void testObjectComparatorDelegationAfterFailure() {
        final Comparator<String> delegate = new Comparator<String>() {
            private boolean first = true;

            @Override
            public int compare(final String left, final String right) {
                if (first) {
                    first = false;
                    throw new IllegalStateException();
                }
                return String.CASE_INSENSITIVE_ORDER.compare(left, right);
            }
        };
        final Comparator<String> retry = (left, right) -> {
            assertThrows(IllegalStateException.class, () -> new CompareToBuilder().append(left, right, delegate));
            return new CompareToBuilder().append(left, right, delegate).toComparison();
        };
        assertTrue(new CompareToBuilder().append("a", "B", retry).toComparison() < 0);
        assertEquals(0, CompareToBuilder.getCycleGuard().countReferences());
    }

    @Test
    void testObjectComparatorNull() {
        final String o1 = "Fred";
        String o2 = "Fred";
        assertEquals(0, new CompareToBuilder().append(o1, o1, null).toComparison());
        assertEquals(0, new CompareToBuilder().append(o1, o2, null).toComparison());
        o2 = "Zebra";
        assertTrue(new CompareToBuilder().append(o1, o2, null).toComparison() < 0);
        assertTrue(new CompareToBuilder().append(o2, o1, null).toComparison() > 0);

        assertTrue(new CompareToBuilder().append(o1, null, null).toComparison() > 0);
        assertEquals(0, new CompareToBuilder().append(null, null, null).toComparison());
        assertTrue(new CompareToBuilder().append(null, o1, null).toComparison() < 0);
    }

    @Test
    void testObjectEx2() {
        final TestObject o1 = new TestObject(4);
        final Object o2 = new Object();
        assertThrows(ClassCastException.class, () -> new CompareToBuilder().append(o1, o2));
    }

    @ParameterizedTest(name = "{0}")
    @MethodSource("primitiveArrays")
    void testPrimitiveArrayHiddenByObject(final Object array, final Object equal, final Object longer, final Object greater) {
        assertEquals(0, new CompareToBuilder().append(array, array).toComparison());
        assertEquals(0, new CompareToBuilder().append(array, equal).toComparison());
        assertTrue(new CompareToBuilder().append(array, longer).toComparison() < 0);
        assertTrue(new CompareToBuilder().append(longer, array).toComparison() > 0);

        Array.set(array, 1, greater);
        assertTrue(new CompareToBuilder().append(array, equal).toComparison() > 0);
        assertTrue(new CompareToBuilder().append(equal, array).toComparison() < 0);
    }

    @Test
    void testReflectionCompare() {
        final TestObject o1 = new TestObject(4);
        final TestObject o2 = new TestObject(4);
        assertEquals(0, CompareToBuilder.reflectionCompare(o1, o1));
        assertEquals(0, CompareToBuilder.reflectionCompare(o1, o2));
        o2.setA(5);
        assertTrueIfAccessible(CompareToBuilder.reflectionCompare(o1, o2) < 0);
        assertTrueIfAccessible(CompareToBuilder.reflectionCompare(o2, o1) > 0);
    }

    @Test
    void testReflectionCompareEx1() {
        final TestObject o1 = new TestObject(4);
        assertNullPointerException(() -> CompareToBuilder.reflectionCompare(o1, null));
    }

    @Test
    void testReflectionCompareEx2() {
        final TestObject o1 = new TestObject(4);
        final Object o2 = new Object();
        assertThrows(ClassCastException.class, () -> CompareToBuilder.reflectionCompare(o1, o2));
    }

    @Test
    void testReflectionCompareSkipsSuperclassAfterDifference() throws Exception {
        final URL[] urls = { getClass().getProtectionDomain().getCodeSource().getLocation() };
        try (URLClassLoader loader = new URLClassLoader(urls, null) {
            @Override
            protected Class<?> findClass(final String name) throws ClassNotFoundException {
                if (TestObject.class.getName().equals(name)) {
                    throw new ClassNotFoundException(name);
                }
                return super.findClass(name);
            }
        }) {
            final Class<?> child = loader.loadClass(RankedChild.class.getName());
            final Constructor<?> constructor = child.getConstructor();
            final Object left = constructor.newInstance();
            final Object right = constructor.newInstance();
            // Equal ranks require inspecting the superclass, whose field type is unavailable.
            assertThrows(NoClassDefFoundError.class, () -> CompareToBuilder.reflectionCompare(left, right));
            child.getField("rank").setInt(right, 1);
            assertTrue(CompareToBuilder.reflectionCompare(left, right) < 0);
            assertTrue(CompareToBuilder.reflectionCompare(right, left) > 0);
        }
    }

    @Test
    void testReflectionCompareStrings() {
        // EqualsBuilder uses String.equals() even when CompareToBuilder cannot read the private fields.
        assertFalse(EqualsBuilder.reflectionEquals("1", "2", false));
        final Comparator<String> comparator = (lhs, rhs) -> Integer.signum(CompareToBuilder.reflectionCompare(lhs, rhs, false));
        final int xy = comparator.compare("1", "2");
        assertTrueIfAccessible(xy != 0);
        assertEquals(-xy, comparator.compare("2", "1"));
        // The order of String's private fields need not put "2" between "1" and "3".
        if (xy == comparator.compare("2", "3")) {
            assertEquals(xy, comparator.compare("1", "3"));
        }
    }

    @Test
    void testReflectionHierarchyCompare() {
        assertReflectionCompareContract(new TestObject(1), new TestObject(1), new TestObject(2), new TestObject(3), false);
        assertReflectionCompareContract(new TestSubObject(1, 1), new TestSubObject(1, 1), new TestSubObject(1, 2), new TestSubObject(1, 3), false);
        assertReflectionCompareContract(new TestSubObject(1, 1), new TestSubObject(1, 1), new TestSubObject(2, 1), new TestSubObject(3, 1), false);
    }

    @Test
    void testReflectionHierarchyCompareExcludeFields() {
        final TestSubObject x = new TestSubObject(1, 3);
        final TestSubObject y = new TestSubObject(2, 2);
        final TestSubObject z = new TestSubObject(3, 1);
        // Excluding b reverses the order by leaving only the inherited field a.
        assertReflectionCompareContract(z, new TestSubObject(3, 1), y, x, true, (String[]) null);
        assertReflectionCompareContract(x, new TestSubObject(1, 0), y, z, true, "b");
    }

    @Test
    void testReflectionHierarchyCompareTransients() {
        final TestTransientSubObject x = new TestTransientSubObject(1, 1);
        final TestTransientSubObject y = new TestTransientSubObject(1, 2);
        final TestTransientSubObject z = new TestTransientSubObject(2, 2);
        assertEquals(0, CompareToBuilder.reflectionCompare(x, y, false));
        assertEquals(isForceAccessible() ? -1 : 0, Integer.signum(CompareToBuilder.reflectionCompare(x, y, true)));

        // Only the transient field distinguishes x from y, and only the inherited field distinguishes y from z.
        assertReflectionCompareContract(x, new TestTransientSubObject(1, 1), y, z, true);
        assertReflectionCompareContract(x, y, z, new TestTransientSubObject(3, 3), false);
    }

    @Test
    void testShort() {
        assertScalarComparison((builder, left, right) -> builder.append(left.shortValue(), right.shortValue()),
                Short.MIN_VALUE, (short) 1, (short) 2, Short.MAX_VALUE);
    }

    @Test
    void testShortArray() {
        final short[] array = { 5, 6 };
        assertArrayComparison(array, array.clone(), new short[] { 5, 7 }, new short[] { 5, 6, 7 }, CompareToBuilder::append);
    }

}
