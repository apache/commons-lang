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
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;

import java.util.stream.Stream;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.MethodSource;

/**
 * Tests {@link DiffBuilder#append(String, Object, Object)} independently of reflection accessibility.
 */
class DiffBuilderObjectTest extends AbstractBuilderTest {

    private static final ToStringStyle SHORT_STYLE = ToStringStyle.SHORT_PREFIX_STYLE;

    /**
     * Checks the array type and contents reported for one side of a difference.
     *
     * @param expected the expected reference array.
     * @param actual the value reported by the difference.
     */
    private static void assertArrayValue(final Object[] expected, final Object actual) {
        assertArrayEquals(expected, assertInstanceOf(expected.getClass(), actual));
    }

    /**
     * Checks that the object overload reports one difference for the requested field.
     *
     * @param left the left field value.
     * @param right the right field value.
     * @return the only difference.
     */
    private static Diff<?> assertSingleDiff(final Object left, final Object right) {
        final DiffResult<String> result = diffObjects(left, right);
        assertEquals(1, result.getNumberOfDiffs());
        final Diff<?> diff = result.getDiffs().get(0);
        assertEquals("value", diff.getFieldName());
        return diff;
    }

    private static DiffResult<String> diffObjects(final Object left, final Object right) {
        return DiffBuilder.<String>builder().setLeft("left").setRight("right").setStyle(SHORT_STYLE).build()
                .append("value", left, right).build();
    }

    /**
     * Supplies primitive and reference arrays with their expected values when compared with null.
     *
     * @return the array and its expected value in the difference.
     */
    static Stream<Arguments> testObjectArraysAndNull() {
        final Stream<Arguments> primitives = testObjectPrimitiveArrays().map(args -> Arguments.of(args.get()[0], args.get()[3]));
        return Stream.concat(primitives, Stream.of(Arguments.of(new String[] { "value" }, new String[] { "value" })));
    }

    static Stream<Arguments> testObjectIncompatibleArrays() {
        final Stream<Arguments> primitives = testObjectPrimitiveArrays().map(args -> Arguments.of(args.get()[0], "value"));
        return Stream.concat(primitives, Stream.of(
                Arguments.of(new Object[] { "value" }, "value"),
                Arguments.of(new int[] { 1 }, new long[] { 1 }),
                Arguments.of(new int[] { 1 }, new Integer[] { 1 }),
                Arguments.of(new int[][] { { 1 } }, new int[] { 1 })));
    }

    static Stream<Arguments> testObjectPrimitiveArrays() {
        return Stream.of(
                Arguments.of(new boolean[] { true }, new boolean[] { true }, new boolean[] { false },
                        new Boolean[] { true }, new Boolean[] { false }),
                Arguments.of(new byte[] { 1 }, new byte[] { 1 }, new byte[] { 2 },
                        new Byte[] { 1 }, new Byte[] { 2 }),
                Arguments.of(new char[] { 'a' }, new char[] { 'a' }, new char[] { 'b' },
                        new Character[] { 'a' }, new Character[] { 'b' }),
                Arguments.of(new double[] { 1 }, new double[] { 1 }, new double[] { 2 },
                        new Double[] { 1.0 }, new Double[] { 2.0 }),
                Arguments.of(new float[] { 1 }, new float[] { 1 }, new float[] { 2 },
                        new Float[] { 1.0f }, new Float[] { 2.0f }),
                Arguments.of(new int[] { 1 }, new int[] { 1 }, new int[] { 2 },
                        new Integer[] { 1 }, new Integer[] { 2 }),
                Arguments.of(new long[] { 1 }, new long[] { 1 }, new long[] { 2 },
                        new Long[] { 1L }, new Long[] { 2L }),
                Arguments.of(new short[] { 1 }, new short[] { 1 }, new short[] { 2 },
                        new Short[] { 1 }, new Short[] { 2 }));
    }

    @ParameterizedTest
    @MethodSource
    void testObjectArraysAndNull(final Object array, final Object[] expected) {
        final Diff<?> left = assertSingleDiff(array, null);
        final Diff<?> right = assertSingleDiff(null, array);
        assertNull(left.getRight());
        assertNull(right.getLeft());
        assertArrayValue(expected, left.getLeft());
        assertArrayValue(expected, right.getRight());
    }

    @Test
    void testObjectArraysWithDifferentComponentTypes() {
        final Object[] left = { "value" };
        final String[] right = { "value" };
        assertEquals(0, diffObjects(left, right).getNumberOfDiffs());
        assertEquals(0, diffObjects(right, left).getNumberOfDiffs());
        right[0] = "other";
        assertSingleDiff(left, right);
        assertSingleDiff(right, left);
    }

    @ParameterizedTest
    @MethodSource
    void testObjectIncompatibleArrays(final Object left, final Object right) {
        for (final Object[] pair : new Object[][] { { left, right }, { right, left } }) {
            final Diff<?> diff = assertSingleDiff(pair[0], pair[1]);
            assertSame(pair[0], diff.getLeft());
            assertSame(pair[1], diff.getRight());
        }
    }

    @ParameterizedTest
    @MethodSource
    void testObjectPrimitiveArrays(final Object left, final Object equal, final Object right, final Object[] expectedLeft, final Object[] expectedRight) {
        assertEquals(0, diffObjects(left, equal).getNumberOfDiffs());
        final Diff<?> diff = assertSingleDiff(left, right);
        assertEquals(expectedLeft.getClass(), diff.getType());
        assertArrayValue(expectedLeft, diff.getLeft());
        assertArrayValue(expectedRight, diff.getRight());
    }
}
