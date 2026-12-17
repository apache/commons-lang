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
import java.util.Comparator;
import java.util.Objects;

import org.apache.commons.lang3.function.TriFunction;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.MethodSource;

/**
 * Tests {@link CompareToBuilder}.
 */
class CompareToBuilderTest extends AbstractBuilderTest {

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
     * Checks ordering through the primitive array overload selected by the caller.
     *
     * @param <T> the primitive array type.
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
        final CompareToBuilder builder = new CompareToBuilder() {
            @Override
            public CompareToBuilder append(final int lhs, final int rhs) {
                return super.append(rhs, lhs);
            }
        };
        assertEquals(1, builder.append(new int[] { 1 }, new int[] { 2 }).toComparison());
    }

    @Test
    void testBoolean() {
        final boolean o1 = true;
        final boolean o2 = false;
        assertEquals(0, new CompareToBuilder().append(o1, o1).toComparison());
        assertEquals(0, new CompareToBuilder().append(o2, o2).toComparison());
        assertTrue(new CompareToBuilder().append(o1, o2).toComparison() > 0);
        assertTrue(new CompareToBuilder().append(o2, o1).toComparison() < 0);
    }

    @Test
    void testBooleanArray() {
        final boolean[] array = { true, false };
        assertArrayComparison(array, array.clone(), new boolean[] { true, true }, new boolean[] { true, false, true }, CompareToBuilder::append);
    }

    @Test
    void testByte() {
        final byte o1 = 1;
        final byte o2 = 2;
        assertEquals(0, new CompareToBuilder().append(o1, o1).toComparison());
        assertTrue(new CompareToBuilder().append(o1, o2).toComparison() < 0);
        assertTrue(new CompareToBuilder().append(o2, o1).toComparison() > 0);
        assertTrue(new CompareToBuilder().append(o1, Byte.MAX_VALUE).toComparison() < 0);
        assertTrue(new CompareToBuilder().append(Byte.MAX_VALUE, o1).toComparison() > 0);
        assertTrue(new CompareToBuilder().append(o1, Byte.MIN_VALUE).toComparison() > 0);
        assertTrue(new CompareToBuilder().append(Byte.MIN_VALUE, o1).toComparison() < 0);
    }

    @Test
    void testByteArray() {
        final byte[] array = { 5, 6 };
        assertArrayComparison(array, array.clone(), new byte[] { 5, 7 }, new byte[] { 5, 6, 7 }, CompareToBuilder::append);
    }

    @Test
    void testChar() {
        final char o1 = 1;
        final char o2 = 2;
        assertEquals(0, new CompareToBuilder().append(o1, o1).toComparison());
        assertTrue(new CompareToBuilder().append(o1, o2).toComparison() < 0);
        assertTrue(new CompareToBuilder().append(o2, o1).toComparison() > 0);
        assertTrue(new CompareToBuilder().append(o1, Character.MAX_VALUE).toComparison() < 0);
        assertTrue(new CompareToBuilder().append(Character.MAX_VALUE, o1).toComparison() > 0);
        assertTrue(new CompareToBuilder().append(o1, Character.MIN_VALUE).toComparison() > 0);
        assertTrue(new CompareToBuilder().append(Character.MIN_VALUE, o1).toComparison() < 0);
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
    void testDouble() {
        final double o1 = 1;
        final double o2 = 2;
        assertEquals(0, new CompareToBuilder().append(o1, o1).toComparison());
        assertTrue(new CompareToBuilder().append(o1, o2).toComparison() < 0);
        assertTrue(new CompareToBuilder().append(o2, o1).toComparison() > 0);
        assertTrue(new CompareToBuilder().append(o1, Double.MAX_VALUE).toComparison() < 0);
        assertTrue(new CompareToBuilder().append(Double.MAX_VALUE, o1).toComparison() > 0);
        assertTrue(new CompareToBuilder().append(o1, Double.MIN_VALUE).toComparison() > 0);
        assertTrue(new CompareToBuilder().append(Double.MIN_VALUE, o1).toComparison() < 0);
        assertEquals(0, new CompareToBuilder().append(Double.NaN, Double.NaN).toComparison());
        assertTrue(new CompareToBuilder().append(Double.NaN, Double.MAX_VALUE).toComparison() > 0);
        assertTrue(new CompareToBuilder().append(Double.POSITIVE_INFINITY, Double.MAX_VALUE).toComparison() > 0);
        assertTrue(new CompareToBuilder().append(Double.NEGATIVE_INFINITY, Double.MIN_VALUE).toComparison() < 0);
        assertTrue(new CompareToBuilder().append(o1, Double.NaN).toComparison() < 0);
        assertTrue(new CompareToBuilder().append(Double.NaN, o1).toComparison() > 0);
        assertTrue(new CompareToBuilder().append(-0.0, 0.0).toComparison() < 0);
        assertTrue(new CompareToBuilder().append(0.0, -0.0).toComparison() > 0);
    }

    @Test
    void testDoubleArray() {
        final double[] array = { 5, 6 };
        assertArrayComparison(array, array.clone(), new double[] { 5, 7 }, new double[] { 5, 6, 7 }, CompareToBuilder::append);
    }

    @Test
    void testFloat() {
        final float o1 = 1;
        final float o2 = 2;
        assertEquals(0, new CompareToBuilder().append(o1, o1).toComparison());
        assertTrue(new CompareToBuilder().append(o1, o2).toComparison() < 0);
        assertTrue(new CompareToBuilder().append(o2, o1).toComparison() > 0);
        assertTrue(new CompareToBuilder().append(o1, Float.MAX_VALUE).toComparison() < 0);
        assertTrue(new CompareToBuilder().append(Float.MAX_VALUE, o1).toComparison() > 0);
        assertTrue(new CompareToBuilder().append(o1, Float.MIN_VALUE).toComparison() > 0);
        assertTrue(new CompareToBuilder().append(Float.MIN_VALUE, o1).toComparison() < 0);
        assertEquals(0, new CompareToBuilder().append(Float.NaN, Float.NaN).toComparison());
        assertTrue(new CompareToBuilder().append(Float.NaN, Float.MAX_VALUE).toComparison() > 0);
        assertTrue(new CompareToBuilder().append(Float.POSITIVE_INFINITY, Float.MAX_VALUE).toComparison() > 0);
        assertTrue(new CompareToBuilder().append(Float.NEGATIVE_INFINITY, Float.MIN_VALUE).toComparison() < 0);
        assertTrue(new CompareToBuilder().append(o1, Float.NaN).toComparison() < 0);
        assertTrue(new CompareToBuilder().append(Float.NaN, o1).toComparison() > 0);
        assertTrue(new CompareToBuilder().append(-0.0, 0.0).toComparison() < 0);
        assertTrue(new CompareToBuilder().append(0.0, -0.0).toComparison() > 0);
    }

    @Test
    void testFloatArray() {
        final float[] array = { 5, 6 };
        assertArrayComparison(array, array.clone(), new float[] { 5, 7 }, new float[] { 5, 6, 7 }, CompareToBuilder::append);
    }

    @Test
    void testInt() {
        final int o1 = 1;
        final int o2 = 2;
        assertEquals(0, new CompareToBuilder().append(o1, o1).toComparison());
        assertTrue(new CompareToBuilder().append(o1, o2).toComparison() < 0);
        assertTrue(new CompareToBuilder().append(o2, o1).toComparison() > 0);
        assertTrue(new CompareToBuilder().append(o1, Integer.MAX_VALUE).toComparison() < 0);
        assertTrue(new CompareToBuilder().append(Integer.MAX_VALUE, o1).toComparison() > 0);
        assertTrue(new CompareToBuilder().append(o1, Integer.MIN_VALUE).toComparison() > 0);
        assertTrue(new CompareToBuilder().append(Integer.MIN_VALUE, o1).toComparison() < 0);
    }

    @Test
    void testIntArray() {
        final int[] array = { 5, 6 };
        assertArrayComparison(array, array.clone(), new int[] { 5, 7 }, new int[] { 5, 6, 7 }, CompareToBuilder::append);
    }

    @Test
    void testLong() {
        final long o1 = 1L;
        final long o2 = 2L;
        assertEquals(0, new CompareToBuilder().append(o1, o1).toComparison());
        assertTrue(new CompareToBuilder().append(o1, o2).toComparison() < 0);
        assertTrue(new CompareToBuilder().append(o2, o1).toComparison() > 0);
        assertTrue(new CompareToBuilder().append(o1, Long.MAX_VALUE).toComparison() < 0);
        assertTrue(new CompareToBuilder().append(Long.MAX_VALUE, o1).toComparison() > 0);
        assertTrue(new CompareToBuilder().append(o1, Long.MIN_VALUE).toComparison() > 0);
        assertTrue(new CompareToBuilder().append(Long.MIN_VALUE, o1).toComparison() < 0);
    }

    @Test
    void testLongArray() {
        final long[] array = { 5, 6 };
        assertArrayComparison(array, array.clone(), new long[] { 5, 7 }, new long[] { 5, 6, 7 }, CompareToBuilder::append);
    }

    @Test
    void testMixedArray() {
        final Object[] array1 = new Object[2];
        final Object[] array2 = new Object[2];
        final Object[] array3 = new Object[2];
        for (int i = 0; i < array1.length; ++i) {
            array1[i] = new long[2];
            array2[i] = new long[2];
            array3[i] = new long[3];
            for (int j = 0; j < 2; ++j) {
                ((long[]) array1[i])[j] = (i + 1) * (j + 1);
                ((long[]) array2[i])[j] = (i + 1) * (j + 1);
                ((long[]) array3[i])[j] = (i + 1) * (j + 1);
            }
        }
        ((long[]) array3[0])[2] = 1;
        ((long[]) array3[1])[2] = 1;
        assertEquals(0, new CompareToBuilder().append(array1, array1).toComparison());
        assertEquals(0, new CompareToBuilder().append(array1, array2).toComparison());
        assertTrue(new CompareToBuilder().append(array1, array3).toComparison() < 0);
        assertTrue(new CompareToBuilder().append(array3, array1).toComparison() > 0);
        ((long[]) array1[1])[1] = 200;
        assertTrue(new CompareToBuilder().append(array1, array2).toComparison() > 0);
        assertTrue(new CompareToBuilder().append(array2, array1).toComparison() < 0);
    }

    @ParameterizedTest(name = "{0}")
    @MethodSource("multidimensionalPrimitiveArrays")
    void testMultidimensionalPrimitiveArray(final Object[] array, final Object[] equal, final Object[] longer, final Object greater) {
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
        final TestObject o1 = new TestObject(4);
        final TestObject o2 = new TestObject(4);
        assertEquals(0, new CompareToBuilder().append(o1, o1).toComparison());
        assertEquals(0, new CompareToBuilder().append(o1, o2).toComparison());
        o2.setA(5);
        assertTrue(new CompareToBuilder().append(o1, o2).toComparison() < 0);
        assertTrue(new CompareToBuilder().append(o2, o1).toComparison() > 0);

        assertTrue(new CompareToBuilder().append(o1, null).toComparison() > 0);
        assertEquals(0, new CompareToBuilder().append((Object) null, null).toComparison());
        assertTrue(new CompareToBuilder().append(null, o1).toComparison() < 0);
    }

    @Test
    void testObjectArray() {
        final TestObject[] obj1 = new TestObject[2];
        obj1[0] = new TestObject(4);
        obj1[1] = new TestObject(5);
        final TestObject[] obj2 = new TestObject[2];
        obj2[0] = new TestObject(4);
        obj2[1] = new TestObject(5);
        final TestObject[] obj3 = new TestObject[3];
        obj3[0] = new TestObject(4);
        obj3[1] = new TestObject(5);
        obj3[2] = new TestObject(6);

        assertEquals(0, new CompareToBuilder().append(obj1, obj1).toComparison());
        assertEquals(0, new CompareToBuilder().append(obj1, obj2).toComparison());
        assertTrue(new CompareToBuilder().append(obj1, obj3).toComparison() < 0);
        assertTrue(new CompareToBuilder().append(obj3, obj1).toComparison() > 0);

        obj1[1] = new TestObject(7);
        assertTrue(new CompareToBuilder().append(obj1, obj2).toComparison() > 0);
        assertTrue(new CompareToBuilder().append(obj2, obj1).toComparison() < 0);

        assertTrue(new CompareToBuilder().append(obj1, null).toComparison() > 0);
        assertEquals(0, new CompareToBuilder().append((Object[]) null, null).toComparison());
        assertTrue(new CompareToBuilder().append(null, obj1).toComparison() < 0);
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
        final TestObject[] array1 = new TestObject[2];
        array1[0] = new TestObject(4);
        array1[1] = new TestObject(5);
        final TestObject[] array2 = new TestObject[2];
        array2[0] = new TestObject(4);
        array2[1] = new TestObject(5);
        final TestObject[] array3 = new TestObject[3];
        array3[0] = new TestObject(4);
        array3[1] = new TestObject(5);
        array3[2] = new TestObject(6);

        final Object obj1 = array1;
        final Object obj2 = array2;
        final Object obj3 = array3;

        assertEquals(0, new CompareToBuilder().append(obj1, obj1).toComparison());
        assertEquals(0, new CompareToBuilder().append(obj1, obj2).toComparison());
        assertTrue(new CompareToBuilder().append(obj1, obj3).toComparison() < 0);
        assertTrue(new CompareToBuilder().append(obj3, obj1).toComparison() > 0);

        array1[1] = new TestObject(7);
        assertTrue(new CompareToBuilder().append(obj1, obj2).toComparison() > 0);
        assertTrue(new CompareToBuilder().append(obj2, obj1).toComparison() < 0);
    }

    @Test
    void testObjectBuild() {
        final TestObject o1 = new TestObject(4);
        final TestObject o2 = new TestObject(4);
        assertEquals(Integer.valueOf(0), new CompareToBuilder().append(o1, o1).build());
        assertEquals(Integer.valueOf(0), new CompareToBuilder().append(o1, o2).build());
        o2.setA(5);
        assertTrue(new CompareToBuilder().append(o1, o2).build().intValue() < 0);
        assertTrue(new CompareToBuilder().append(o2, o1).build().intValue() > 0);

        assertTrue(new CompareToBuilder().append(o1, null).build().intValue() > 0);
        assertEquals(Integer.valueOf(0), new CompareToBuilder().append((Object) null, null).build());
        assertTrue(new CompareToBuilder().append(null, o1).build().intValue() < 0);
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
    void testRaggedArray() {
        final long[][] array1 = new long[2][];
        final long[][] array2 = new long[2][];
        final long[][] array3 = new long[3][];
        for (int i = 0; i < array1.length; ++i) {
            array1[i] = new long[2];
            array2[i] = new long[2];
            array3[i] = new long[3];
            for (int j = 0; j < array1[i].length; ++j) {
                array1[i][j] = (i + 1) * (j + 1);
                array2[i][j] = (i + 1) * (j + 1);
                array3[i][j] = (i + 1) * (j + 1);
            }
        }
        array3[1][2] = 100;

        assertEquals(0, new CompareToBuilder().append(array1, array1).toComparison());
        assertEquals(0, new CompareToBuilder().append(array1, array2).toComparison());
        assertTrue(new CompareToBuilder().append(array1, array3).toComparison() < 0);
        assertTrue(new CompareToBuilder().append(array3, array1).toComparison() > 0);
        array1[1][1] = 200;
        assertTrue(new CompareToBuilder().append(array1, array2).toComparison() > 0);
        assertTrue(new CompareToBuilder().append(array2, array1).toComparison() < 0);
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
        final short o1 = 1;
        final short o2 = 2;
        assertEquals(0, new CompareToBuilder().append(o1, o1).toComparison());
        assertTrue(new CompareToBuilder().append(o1, o2).toComparison() < 0);
        assertTrue(new CompareToBuilder().append(o2, o1).toComparison() > 0);
        assertTrue(new CompareToBuilder().append(o1, Short.MAX_VALUE).toComparison() < 0);
        assertTrue(new CompareToBuilder().append(Short.MAX_VALUE, o1).toComparison() > 0);
        assertTrue(new CompareToBuilder().append(o1, Short.MIN_VALUE).toComparison() > 0);
        assertTrue(new CompareToBuilder().append(Short.MIN_VALUE, o1).toComparison() < 0);
    }

    @Test
    void testShortArray() {
        final short[] array = { 5, 6 };
        assertArrayComparison(array, array.clone(), new short[] { 5, 7 }, new short[] { 5, 6, 7 }, CompareToBuilder::append);
    }

}
