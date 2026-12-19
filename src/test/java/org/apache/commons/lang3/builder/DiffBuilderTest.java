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
import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNotSame;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.function.BiConsumer;
import java.util.function.Consumer;
import java.util.function.Function;

import org.apache.commons.lang3.ArrayUtils;
import org.junit.jupiter.api.Assertions;
import org.junit.jupiter.api.Test;

/**
 * Tests {@link DiffBuilder}.
 */
class DiffBuilderTest extends AbstractBuilderTest {

    /**
     * Counts field comparisons independently of the builder's initial equality check.
     */
    private static final class CountingValue {
        private int comparisons;

        @Override
        public boolean equals(final Object obj) {
            comparisons++;
            return this == obj;
        }

        @Override
        public int hashCode() {
            return System.identityHashCode(this);
        }
    }

    /**
     * Test fixture.
     */
    private static class NestedTypeTestClass implements Diffable<NestedTypeTestClass> {

        private final ToStringStyle style = SHORT_STYLE;
        private boolean booleanField = true;

        @Override
        public DiffResult<NestedTypeTestClass> diff(final NestedTypeTestClass obj) {
            // @formatter:off
            return new DiffBuilder<>(this, obj, style)
                    .append("boolean", booleanField, obj.booleanField)
                    .build();
            // @formatter:on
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
     * Test fixture.
     */
    private static final class TypeTestClass implements Diffable<TypeTestClass> {

        private ToStringStyle style = SHORT_STYLE;
        private boolean booleanField = true;
        private boolean[] booleanArrayField = { true };
        private byte byteField = (byte) 0xFF;
        private byte[] byteArrayField = { (byte) 0xFF };
        private char charField = 'a';
        private char[] charArrayField = { 'a' };
        private double doubleField = 1.0;
        private double[] doubleArrayField = { 1.0 };
        private float floatField = 1.0f;
        private float[] floatArrayField = { 1.0f };
        private int intField = 1;
        private int[] intArrayField = { 1 };
        private long longField = 1L;
        private long[] longArrayField = { 1L };
        private short shortField = 1;
        private short[] shortArrayField = { 1 };
        private Object objectField;
        private Object[] objectArrayField = { null };
        private final NestedTypeTestClass nestedDiffableField = new NestedTypeTestClass();

        @Override
        public DiffResult<TypeTestClass> diff(final TypeTestClass obj) {
            // @formatter:off
            return new DiffBuilder<>(this, obj, style)
                    .append("boolean", booleanField, obj.booleanField)
                    .append("booleanArray", booleanArrayField, obj.booleanArrayField)
                    .append("byte", byteField, obj.byteField)
                    .append("byteArray", byteArrayField, obj.byteArrayField)
                    .append("char", charField, obj.charField)
                    .append("charArray", charArrayField, obj.charArrayField)
                    .append("double", doubleField, obj.doubleField)
                    .append("doubleArray", doubleArrayField, obj.doubleArrayField)
                    .append("float", floatField, obj.floatField)
                    .append("floatArray", floatArrayField, obj.floatArrayField)
                    .append("int", intField, obj.intField)
                    .append("intArray", intArrayField, obj.intArrayField)
                    .append("long", longField, obj.longField)
                    .append("longArray", longArrayField, obj.longArrayField)
                    .append("short", shortField, obj.shortField)
                    .append("shortArray", shortArrayField, obj.shortArrayField)
                    .append("objectField", objectField, obj.objectField)
                    .append("objectArrayField", objectArrayField, obj.objectArrayField)
                    .append("nestedDiffableField", nestedDiffableField.diff(obj.nestedDiffableField))
                    .build();
            // @formatter:on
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

    private static final ToStringStyle SHORT_STYLE = ToStringStyle.SHORT_PREFIX_STYLE;

    /**
     * Checks the array type and contents on both sides of a difference.
     *
     * @param <T> the component type of the reported array.
     * @param type the expected array type.
     * @param change the change to make to the right fixture.
     * @param value reads the expected array, boxing primitive elements when needed.
     */
    private static <T> void assertArrayDiff(final Class<T[]> type, final Consumer<TypeTestClass> change, final Function<TypeTestClass, T[]> value) {
        assertDiff(type, change, value, Assertions::assertArrayEquals);
    }

    /**
     * Changes one field and checks the resulting difference when the field is accessible.
     *
     * @param <T> the type of the reported values.
     * @param type the expected difference type.
     * @param change the change to make to the right fixture.
     * @param value reads the expected value from either fixture.
     * @param assertValue compares the expected and actual values.
     */
    private static <T> void assertDiff(final Class<T> type, final Consumer<TypeTestClass> change, final Function<TypeTestClass, T> value,
            final BiConsumer<T, T> assertValue) {
        final TypeTestClass left = new TypeTestClass();
        final TypeTestClass right = new TypeTestClass();
        change.accept(right);
        final DiffResult<TypeTestClass> result = left.diff(right);
        if (assertSingleAccessibleDiff(result)) {
            final Diff<?> diff = result.getDiffs().get(0);
            assertEquals(type, diff.getType());
            assertValue.accept(value.apply(left), type.cast(diff.getLeft()));
            assertValue.accept(value.apply(right), type.cast(diff.getRight()));
        }
    }

    /**
     * Checks that equal arrays produce no differences for every array overload.
     *
     * @param builder the builder to test.
     */
    private static void assertEqualArraysProduceNoDiff(final DiffBuilder<String> builder) {
        // @formatter:off
        final DiffResult<String> list = builder
                .append("foo", new boolean[] { false }, new boolean[] { false })
                .append("foo", new byte[] { 0x01 }, new byte[] { 0x01 })
                .append("foo", new char[] { 'a' }, new char[] { 'a' })
                .append("foo", new double[] { 1.0 }, new double[] { 1.0 })
                .append("foo", new float[] { 1.0F }, new float[] { 1.0F })
                .append("foo", new int[] { 1 }, new int[] { 1 })
                .append("foo", new long[] { 1L }, new long[] { 1L })
                .append("foo", new short[] { 1 }, new short[] { 1 })
                .append("foo", new Object[] { 1, "two" }, new Object[] { 1, "two" })
                .build();
        // @formatter:on
        assertEquals(0, list.getNumberOfDiffs());
    }

    /**
     * Checks the type and scalar values on both sides of a difference.
     *
     * @param <T> the type of the reported values.
     * @param type the expected difference type.
     * @param change the change to make to the right fixture.
     * @param value reads the expected value from either fixture.
     */
    private static <T> void assertScalarDiff(final Class<T> type, final Consumer<TypeTestClass> change, final Function<TypeTestClass, T> value) {
        assertDiff(type, change, value, Assertions::assertEquals);
    }

    private static boolean assertSingleAccessibleDiff(final DiffResult<TypeTestClass> list) {
        final boolean forceAccessible = isForceAccessible();
        assertEquals(forceAccessible ? 1 : 0, list.getNumberOfDiffs());
        return forceAccessible;
    }

    /**
     * Creates a builder for unequal objects so that field comparisons are enabled.
     *
     * @return a new diff builder.
     */
    private static DiffBuilder<String> newDiffBuilder() {
        return DiffBuilder.<String>builder().setLeft("left").setRight("right").build();
    }

    @Test
    void testArraysEqual() {
        assertEqualArraysProduceNoDiff(DiffBuilder.<String>builder().setLeft("String1").setRight("String2").setStyle(SHORT_STYLE).build());
    }

    @Test
    void testArraysEqualDeprecated() {
        assertEqualArraysProduceNoDiff(new DiffBuilder<>("String1", "String2", SHORT_STYLE));
    }

    @Test
    void testBoolean() {
        assertScalarDiff(Boolean.class, obj -> obj.booleanField = false, obj -> obj.booleanField);
    }

    @Test
    void testBooleanArray() {
        assertArrayDiff(Boolean[].class, obj -> obj.booleanArrayField = new boolean[] { false, false }, obj -> ArrayUtils.toObject(obj.booleanArrayField));
    }

    @Test
    void testByte() {
        assertScalarDiff(Byte.class, obj -> obj.byteField = 0x01, obj -> obj.byteField);
    }

    @Test
    void testByteArray() {
        assertArrayDiff(Byte[].class, obj -> obj.byteArrayField = new byte[] { 0x01, 0x02 }, obj -> ArrayUtils.toObject(obj.byteArrayField));
    }

    @Test
    void testChar() {
        assertScalarDiff(Character.class, obj -> obj.charField = 'z', obj -> obj.charField);
    }

    @Test
    void testCharArray() {
        assertArrayDiff(Character[].class, obj -> obj.charArrayField = new char[] { 'f', 'o', 'o' }, obj -> ArrayUtils.toObject(obj.charArrayField));
    }

    @Test
    void testDiffResult() {
        final TypeTestClass class1 = new TypeTestClass();
        final TypeTestClass class2 = new TypeTestClass();
        class2.intField = 2;
        final DiffBuilder<TypeTestClass> builder = DiffBuilder.<TypeTestClass>builder().setLeft(class1).setRight(class2).setStyle(SHORT_STYLE).build();
        final DiffResult<TypeTestClass> list = builder.append("prop1", class1.diff(class2)).build();
        if (assertSingleAccessibleDiff(list)) {
            assertEquals("prop1.int", list.getDiffs().get(0).getFieldName());
        }
    }

    @Test
    void testDiffResultAppendsOwnResultOnce() {
        final DiffBuilder<String> builder = newDiffBuilder().append("number", 1, 2).append("name", "a", "b");
        final List<Diff<?>> diffs = builder.append("copy", builder.build()).build().getDiffs();
        assertEquals(4, diffs.size());
        assertEquals("copy.number", diffs.get(2).getFieldName());
        assertEquals("copy.name", diffs.get(3).getFieldName());
    }

    @Test
    void testDiffResultDoesNotCompareValuesAgain() {
        final CountingValue left = new CountingValue();
        final Object right = new Object();
        final DiffResult<String> child = newDiffBuilder().append("value", left, right).build();
        final DiffBuilder<String> parent = newDiffBuilder();
        assertSame(parent, parent.append("child", child));
        assertEquals(1, left.comparisons);
        final Diff<?> diff = parent.build().getDiffs().get(0);
        assertEquals("child.value", diff.getFieldName());
        assertSame(left, diff.getLeft());
        assertSame(right, diff.getRight());
    }

    @Test
    void testDiffResultEquals() {
        final TypeTestClass class1 = new TypeTestClass();
        class1.intField = 2;

        final DiffResult<TypeTestClass> list = new DiffBuilder<>(class1, class1, SHORT_STYLE).append("prop1", class1.diff(class1)).build();
        assertEquals(0, list.getNumberOfDiffs());
        assertTrue(list.getDiffs().isEmpty());
    }

    @Test
    void testDiffResultRejectsNullFieldName() {
        final DiffBuilder<String> builder = newDiffBuilder();
        final DiffResult<String> childDiff = newDiffBuilder().append("child", 1, 2).build();
        assertNullPointerException(() -> builder.append(null, childDiff));
        assertEquals(0, builder.build().getNumberOfDiffs());
    }

    @Test
    void testDiffResultRejectsNullFieldNameWhenEmpty() {
        final DiffBuilder<String> builder = newDiffBuilder();
        final DiffResult<String> empty = builder.build();
        assertNullPointerException(() -> builder.append(null, empty));
    }

    @Test
    void testDiffResultRespectsAppendOverrides() {
        final String[] left = { "a" };
        final String[] right = { "b" };
        final DiffResult<String> child = newDiffBuilder().append("first", " a", "a").append("last", "b", "b ").append("names", left, right).build();
        final DiffResult<String> other = newDiffBuilder().append("flag", false, true).build();
        right[0] = "a";
        final List<String> arrayFields = new ArrayList<>();
        final DiffBuilder<String> parent = new DiffBuilder<String>("left", "right", SHORT_STYLE) {
            @Override
            public DiffBuilder<String> append(final String fieldName, final Object lhs, final Object rhs) {
                if (lhs instanceof String && rhs instanceof String) {
                    return super.append(fieldName, ((String) lhs).trim(), ((String) rhs).trim());
                }
                return super.append(fieldName, lhs, rhs);
            }

            @Override
            public DiffBuilder<String> append(final String fieldName, final Object[] lhs, final Object[] rhs) {
                arrayFields.add(fieldName);
                // Appending another result must preserve the original field and its values.
                super.append("other", other);
                // The arrays are now equal. Only their recorded difference should be retained.
                super.append("current", lhs, rhs);
                return super.append(fieldName, lhs, rhs);
            }
        };
        final List<Diff<?>> diffs = parent.append("child", child).build().getDiffs();
        assertEquals(Collections.singletonList("child.names"), arrayFields);
        assertEquals(2, diffs.size());
        assertEquals("other.flag", diffs.get(0).getFieldName());
        assertEquals("child.names", diffs.get(1).getFieldName());
    }

    @Test
    void testDiffResultRetainsDifferencesWhenArraysChange() {
        final int[] numbers = { 2 };
        final String[] leftNames = { "a" };
        final String[] rightNames = { "b" };
        final DiffResult<String> child = newDiffBuilder().append("numbers", new int[] { 1 }, numbers).append("names", leftNames, rightNames).build();
        numbers[0] = 1;
        rightNames[0] = "a";
        final DiffBuilder<String> parent = newDiffBuilder().append("child", child);
        // A regular append of the same field and arrays must still compare them.
        final List<Diff<?>> diffs = parent.append("child.names", leftNames, rightNames).build().getDiffs();
        assertEquals(2, diffs.size());
        // Primitive arrays are boxed when the parent reads them. Reference arrays retain their identity.
        numbers[0] = 3;
        assertEquals("child.numbers", diffs.get(0).getFieldName());
        assertArrayEquals(new Integer[] { 1 }, (Integer[]) diffs.get(0).getLeft());
        assertArrayEquals(new Integer[] { 1 }, (Integer[]) diffs.get(0).getRight());
        assertEquals("child.names", diffs.get(1).getFieldName());
        assertSame(leftNames, diffs.get(1).getLeft());
        assertSame(rightNames, diffs.get(1).getRight());
    }

    @Test
    void testDiffResultValidatesArgumentsForEqualObjects() {
        final DiffBuilder<String> builder = DiffBuilder.<String>builder().setLeft("same").setRight("same").build();
        assertEquals("fieldName", assertNullPointerException(() -> builder.append(null, null)).getMessage());
        assertEquals("diffResult", assertNullPointerException(() -> builder.append("child", null)).getMessage());
    }

    @Test
    void testDouble() {
        assertScalarDiff(Double.class, obj -> obj.doubleField = 99.99, obj -> obj.doubleField);
    }

    @Test
    void testDoubleArray() {
        assertArrayDiff(Double[].class, obj -> obj.doubleArrayField = new double[] { 3.0, 2.9, 2.8 }, obj -> ArrayUtils.toObject(obj.doubleArrayField));
    }

    @Test
    void testFloat() {
        assertScalarDiff(Float.class, obj -> obj.floatField = 99.99F, obj -> obj.floatField);
    }

    @Test
    void testFloatArray() {
        assertArrayDiff(Float[].class, obj -> obj.floatArrayField = new float[] { 3.0F, 2.9F, 2.8F }, obj -> ArrayUtils.toObject(obj.floatArrayField));
    }

    @Test
    void testInt() {
        assertScalarDiff(Integer.class, obj -> obj.intField = 42, obj -> obj.intField);
    }

    @Test
    void testIntArray() {
        assertArrayDiff(Integer[].class, obj -> obj.intArrayField = new int[] { 3, 2, 1 }, obj -> ArrayUtils.toObject(obj.intArrayField));
    }

    @Test
    void testLong() {
        assertScalarDiff(Long.class, obj -> obj.longField = 42L, obj -> obj.longField);
    }

    @Test
    void testLongArray() {
        assertArrayDiff(Long[].class, obj -> obj.longArrayField = new long[] { 3L, 2L, 1L }, obj -> ArrayUtils.toObject(obj.longArrayField));
    }

    @Test
    void testNestedDiffableNo() {
        final TypeTestClass class1 = new TypeTestClass();
        final TypeTestClass class2 = new TypeTestClass();
        final DiffResult<TypeTestClass> list = class1.diff(class2);
        assertEquals(0, list.getNumberOfDiffs());
        final List<Diff<?>> diff = list.getDiffs();
        assertTrue(diff.isEmpty());
    }

    @Test
    void testNestedDiffableYesNestedNot() {
        final TypeTestClass class1 = new TypeTestClass();
        final TypeTestClass class2 = new TypeTestClass();
        class2.intField = 9;
        final DiffResult<TypeTestClass> list = class1.diff(class2);
        if (assertSingleAccessibleDiff(list)) {
            final Diff<?> diff = list.getDiffs().get(0);
            assertEquals(Integer.class, diff.getType());
            assertEquals(1, diff.getLeft());
            assertEquals(9, diff.getRight());
        }
    }

    @Test
    void testNestedDiffableYesNestedOnly() {
        final TypeTestClass class1 = new TypeTestClass();
        final TypeTestClass class2 = new TypeTestClass();
        class2.nestedDiffableField.booleanField = false;
        final DiffResult<TypeTestClass> list = class1.diff(class2);
        if (assertSingleAccessibleDiff(list)) {
            final Diff<?> diff = list.getDiffs().get(0);
            assertEquals(Object.class, diff.getType());
            assertEquals(Boolean.TRUE, diff.getLeft());
            assertEquals(Boolean.FALSE, diff.getRight());
        }
    }

    @Test
    void testNestedDiffableYesNestedYes() {
        final TypeTestClass class1 = new TypeTestClass();
        final TypeTestClass class2 = new TypeTestClass();
        class2.intField = 9;
        class2.nestedDiffableField.booleanField = false;
        final DiffResult<TypeTestClass> list = class1.diff(class2);
        assertEquals(isForceAccessible() ? 2 : 0, list.getNumberOfDiffs());
        if (isForceAccessible()) {
            final Diff<?> diff0 = list.getDiffs().get(0);
            assertEquals(Integer.class, diff0.getType());
            assertEquals(1, diff0.getLeft());
            assertEquals(9, diff0.getRight());
            final Diff<?> diff1 = list.getDiffs().get(1);
            assertEquals(Object.class, diff1.getType());
            assertEquals(Boolean.TRUE, diff1.getLeft());
            assertEquals(Boolean.FALSE, diff1.getRight());
        }
    }

    @Test
    void testNullFieldNameWithEqualArrayValues() {
        final DiffBuilder<String> builder = newDiffBuilder();
        assertNullPointerException(() -> builder.append(null, new boolean[] { true }, new boolean[] { true }));
        assertNullPointerException(() -> builder.append(null, new byte[] { 1 }, new byte[] { 1 }));
        assertNullPointerException(() -> builder.append(null, new char[] { 'a' }, new char[] { 'a' }));
        assertNullPointerException(() -> builder.append(null, new double[] { 1.0 }, new double[] { 1.0 }));
        assertNullPointerException(() -> builder.append(null, new float[] { 1.0f }, new float[] { 1.0f }));
        assertNullPointerException(() -> builder.append(null, new int[] { 1 }, new int[] { 1 }));
        assertNullPointerException(() -> builder.append(null, new long[] { 1L }, new long[] { 1L }));
        assertNullPointerException(() -> builder.append(null, new Object[] { "a" }, new Object[] { "a" }));
        assertNullPointerException(() -> builder.append(null, new short[] { 1 }, new short[] { 1 }));
    }

    @Test
    void testNullFieldNameWithEqualObjects() {
        final DiffBuilder<String> builder = DiffBuilder.<String>builder().setLeft("same").setRight("same").build();
        assertNullPointerException(() -> builder.append(null, true, false));
    }

    @Test
    void testNullFieldNameWithEqualPrimitiveValues() {
        final DiffBuilder<String> builder = newDiffBuilder();
        assertNullPointerException(() -> builder.append(null, true, true));
        assertNullPointerException(() -> builder.append(null, (byte) 1, (byte) 1));
        assertNullPointerException(() -> builder.append(null, 'a', 'a'));
        assertNullPointerException(() -> builder.append(null, 1.0, 1.0));
        assertNullPointerException(() -> builder.append(null, 1.0f, 1.0f));
        assertNullPointerException(() -> builder.append(null, 1, 1));
        assertNullPointerException(() -> builder.append(null, 1L, 1L));
        assertNullPointerException(() -> builder.append(null, (short) 1, (short) 1));
    }

    @Test
    void testNullFieldNameWithObjectValues() {
        final DiffBuilder<String> builder = newDiffBuilder();
        assertEquals("fieldName", assertNullPointerException(() -> builder.append(null, "a", "a")).getMessage());
        assertNullPointerException(() -> builder.append(null, (Object) null, null));
        assertEquals("fieldName", assertNullPointerException(() -> builder.append(null, "a", "b")).getMessage());
    }

    @Test
    void testNullLhs() {
        assertNullPointerException(() -> new DiffBuilder<>(null, this, ToStringStyle.DEFAULT_STYLE));
    }

    @Test
    void testNullLhs_4args() {
        assertNullPointerException(() -> new DiffBuilder<>(null, this, ToStringStyle.DEFAULT_STYLE, true));
    }

    @Test
    void testNullRhs() {
        assertNullPointerException(() -> new DiffBuilder<>(this, null, ToStringStyle.DEFAULT_STYLE));
    }

    @Test
    void testNullRhs_4args() {
        assertNullPointerException(() -> new DiffBuilder<>(this, null, ToStringStyle.DEFAULT_STYLE, true));
    }

    @Test
    void testObject() {
        assertScalarDiff(Object.class, obj -> obj.objectField = "Some string", obj -> obj.objectField);
    }

    @Test
    void testObjectArray() {
        assertArrayDiff(Object[].class, obj -> obj.objectArrayField = new Object[] { "string", 1, 2 }, obj -> obj.objectArrayField);
    }

    @Test
    void testObjectArrayEqual() {
        final TypeTestClass class1 = new TypeTestClass();
        final TypeTestClass class2 = new TypeTestClass();
        class1.objectArrayField = new Object[] { "string", 1, 2 };
        class2.objectArrayField = new Object[] { "string", 1, 2 };
        final DiffResult<TypeTestClass> list = class1.diff(class2);
        assertEquals(0, list.getNumberOfDiffs());
    }

    /**
     * Test that "left" and "right" are the same instance but are equal.
     */
    @Test
    void testObjectsNotSameButEqual() {
        final TypeTestClass left = new TypeTestClass();
        left.objectField = Integer.valueOf(1000);
        final TypeTestClass right = new TypeTestClass();
        right.objectField = Integer.valueOf(1000);
        assertNotSame(left.objectField, right.objectField);
        assertEquals(left.objectField, right.objectField);

        final DiffResult<TypeTestClass> list = left.diff(right);
        assertEquals(0, list.getNumberOfDiffs());
    }

    /**
     * Test that "left" and "right" are not the same instance and are not equal.
     */
    @Test
    void testObjectsNotSameNorEqual() {
        final TypeTestClass left = new TypeTestClass();
        left.objectField = 4;
        final TypeTestClass right = new TypeTestClass();
        right.objectField = 100;
        assertNotSame(left.objectField, right.objectField);
        assertNotEquals(left.objectField, right.objectField);

        final DiffResult<TypeTestClass> list = left.diff(right);
        assertSingleAccessibleDiff(list);

    }

    /**
     * Test that "left" and "right" are the same instance and are equal.
     */
    @Test
    void testObjectsSameAndEqual() {
        final Integer sameObject = 1;
        final TypeTestClass left = new TypeTestClass();
        left.objectField = sameObject;
        final TypeTestClass right = new TypeTestClass();
        right.objectField = sameObject;
        assertSame(left.objectField, right.objectField);
        assertEquals(left.objectField, right.objectField);

        final DiffResult<TypeTestClass> list = left.diff(right);
        assertEquals(0, list.getNumberOfDiffs());
    }

    @Test
    void testSameObjectIgnoresAppends() {
        final TypeTestClass testClass = new TypeTestClass();
        final DiffResult<TypeTestClass> list = new DiffBuilder<>(testClass, testClass, SHORT_STYLE).append("ignored", false, true).build();
        assertEquals(0, list.getNumberOfDiffs());
    }

    @Test
    void testSetStyleNullRestoresDefault() {
        final DiffBuilder.Builder<String> builder = DiffBuilder.<String>builder().setLeft("left").setRight("right");
        assertSame(ToStringStyle.DEFAULT_STYLE, builder.build().build().getToStringStyle());
        assertSame(SHORT_STYLE, builder.setStyle(SHORT_STYLE).build().build().getToStringStyle());
        assertSame(ToStringStyle.DEFAULT_STYLE, builder.setStyle(null).build().build().getToStringStyle());
    }

    @Test
    void testShort() {
        assertScalarDiff(Short.class, obj -> obj.shortField = 42, obj -> obj.shortField);
    }

    @Test
    void testShortArray() {
        assertArrayDiff(Short[].class, obj -> obj.shortArrayField = new short[] { 3, 2, 1 }, obj -> ArrayUtils.toObject(obj.shortArrayField));
    }

    @Test
    void testSimilarObjectIgnoresAppends() {
        final TypeTestClass testClass1 = new TypeTestClass();
        final TypeTestClass testClass2 = new TypeTestClass();
        final DiffResult<TypeTestClass> list = new DiffBuilder<>(testClass1, testClass2, SHORT_STYLE).append("ignored", false, true).build();
        assertEquals(0, list.getNumberOfDiffs());
    }

    @Test
    void testStylePassedToDiffResult() {
        final TypeTestClass class1 = new TypeTestClass();
        DiffResult<TypeTestClass> list = class1.diff(class1);
        assertEquals(SHORT_STYLE, list.getToStringStyle());

        class1.style = ToStringStyle.MULTI_LINE_STYLE;
        list = class1.diff(class1);
        assertEquals(ToStringStyle.MULTI_LINE_STYLE, list.getToStringStyle());
    }

    @Test
    void testTriviallyEqualObjectsSkipFieldComparisons() {
        final DiffBuilder<String> builder = DiffBuilder.<String>builder().setLeft("same").setRight("same").build();
        final CountingValue value = new CountingValue();
        assertSame(builder, builder.append("object", value, "other"));
        assertSame(builder, builder.append("array", new Object[] { value }, new Object[] { "other" }));
        assertSame(builder, builder.append("child", newDiffBuilder().append("value", 1, 2).build()));
        assertEquals(0, value.comparisons);
        assertEquals(0, builder.build().getNumberOfDiffs());
    }

    @Test
    void testTriviallyEqualTestDisabled() {
        // Constructor's arguments are not trivially equal, but not testing for that.
        final DiffBuilder<Integer> explicitTestAndNotEqual1 = new DiffBuilder<>(1, 2, null, false);
        explicitTestAndNotEqual1.append("letter", "X", "Y");
        assertEquals(1, explicitTestAndNotEqual1.build().getNumberOfDiffs());

        // Constructor's arguments are trivially equal, but not testing for that.
        final DiffBuilder<Integer> explicitTestAndNotEqual2 = new DiffBuilder<>(1, 1, null, false);
        // This append(f, l, r) will not abort early.
        explicitTestAndNotEqual2.append("letter", "X", "Y");
        assertEquals(1, explicitTestAndNotEqual2.build().getNumberOfDiffs());
    }

    @Test
    void testTriviallyEqualTestEnabled() {
        // The option to test if trivially equal is enabled by default.
        final DiffBuilder<Integer> implicitTestAndEqual = new DiffBuilder<>(1, 1, null);
        // This append(f, l, r) will abort without creating a Diff for letter.
        implicitTestAndEqual.append("letter", "X", "Y");
        assertEquals(0, implicitTestAndEqual.build().getNumberOfDiffs());

        final DiffBuilder<Integer> implicitTestAndNotEqual = new DiffBuilder<>(1, 2, null);
        // This append(f, l, r) will not abort early
        // because the constructor's arguments were not trivially equal.
        implicitTestAndNotEqual.append("letter", "X", "Y");
        assertEquals(1, implicitTestAndNotEqual.build().getNumberOfDiffs());

        // This is explicitly enabling the trivially equal test.
        final DiffBuilder<Integer> explicitTestAndEqual = new DiffBuilder<>(1, 1, null, true);
        explicitTestAndEqual.append("letter", "X", "Y");
        assertEquals(0, explicitTestAndEqual.build().getNumberOfDiffs());
    }

}
