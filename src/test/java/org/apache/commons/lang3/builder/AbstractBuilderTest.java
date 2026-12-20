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

package org.apache.commons.lang3.builder;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.Objects;
import java.util.function.BiFunction;
import java.util.function.Supplier;
import java.util.stream.Stream;

import org.apache.commons.lang3.AbstractLangTest;
import org.apache.commons.lang3.ArrayUtils;
import org.apache.commons.lang3.CharUtils;
import org.apache.commons.lang3.StringUtils;
import org.junit.jupiter.api.Named;
import org.junit.jupiter.params.provider.Arguments;

/**
 * Helps test this package.
 */
class AbstractBuilderTest extends AbstractLangTest {

    /**
     * Helps test reflection classes.
     *
     * @param string An input string.
     * @return The given string or "<null>".
     */
    protected static String accessibleString(final String string) {
        return isForceAccessible() ? string : "<null>";
    }

    /**
     * Creates two independent equal arrays so the test can change one of them.
     *
     * @param name the case name, or {@code null} to use the array type.
     * @param factory creates a fresh array, including fresh rows for a multidimensional array.
     * @param longer an array with more elements or longer rows.
     * @param greater a larger value for the last element.
     * @return the named array comparison case.
     */
    private static Arguments arrayArguments(final String name, final Supplier<?> factory, final Object longer, final Object greater) {
        final Object array = factory.get();
        return Arguments.of(Named.of(name == null ? array.getClass().getTypeName() : name, array), factory.get(), longer, greater);
    }

    /**
     * Creates an array comparison case named by array type.
     *
     * @param factory creates a fresh array with independent elements.
     * @param longer an array with more elements or longer rows.
     * @param greater a larger value for the last element.
     * @return the array comparison case.
     */
    private static Arguments arrayArguments(final Supplier<?> factory, final Object longer, final Object greater) {
        return arrayArguments(null, factory, longer, greater);
    }

    /**
     * Names an array by its runtime type for parameterized tests.
     *
     * @param array the array to format.
     * @param expectedSuffix the expected output after the object identity.
     * @return the named array and expected suffix.
     */
    static Arguments arrayWithSuffix(final Object array, final String expectedSuffix) {
        return Arguments.of(Named.of(array.getClass().getTypeName(), array), expectedSuffix);
    }

    /**
     * Checks populated and null arrays through the typed append method and {@link ToStringBuilder#append(Object)}.
     *
     * @param <T> the array type.
     * @param base the object being formatted.
     * @param array the array to append.
     * @param expected the complete output for the populated array.
     * @param expectedNull the complete output for a null array.
     * @param append the typed append method.
     */
    static <T> void assertArrayFormatting(final Object base, final T array, final String expected, final String expectedNull,
            final BiFunction<ToStringBuilder, T, ToStringBuilder> append) {
        assertEquals(expected, append.apply(new ToStringBuilder(base), array).toString());
        assertEquals(expected, new ToStringBuilder(base).append((Object) array).toString());
        assertEquals(expectedNull, append.apply(new ToStringBuilder(base), null).toString());
        assertEquals(expectedNull, new ToStringBuilder(base).append((Object) null).toString());
    }

    protected static void assertEqualsIfAccessible(final Object expected, final Object actual) {
        assertEquals(isForceAccessible(), Objects.equals(expected, actual));
    }

    protected static void assertFalseIfAccessible(final boolean test) {
        assertNotEquals(isForceAccessible(), test);
    }

    /**
     * Checks the fixture's identity and field count before checking the entries in any order.
     *
     * @param fixture the object being formatted.
     * @param actual the formatted object.
     * @param expectedCount the expected number of fields.
     * @return the field and value pairs.
     */
    static String[] assertFieldEntries(final Object fixture, final String actual, final int expectedCount) {
        final String prefix = expectedIdentity(fixture) + "[";
        assertTrue(actual.startsWith(prefix) && actual.endsWith("]"), actual);
        final String[] entries = StringUtils.splitPreserveAllTokens(actual.substring(prefix.length(), actual.length() - 1), ',');
        assertEquals(expectedCount, entries.length, actual);
        return entries;
    }

    protected static void assertNotEqualsIfAccessible(final Object expected, final Object actual) {
        assertNotEquals(isForceAccessible(), Objects.equals(expected, actual));
    }

    protected static void assertTrueIfAccessible(final boolean test) {
        assertEquals(isForceAccessible(), test);
    }

    protected static void assertTrueIfAccessible(final boolean test, final Supplier<String> messageSupplier) {
        assertEquals(isForceAccessible(), test, messageSupplier);
    }

    /**
     * Builds the expected identity string independently of the production formatter.
     *
     * @param object the object being formatted.
     * @return the class name, {@code @}, and hexadecimal identity hash code.
     */
    static String expectedIdentity(final Object object) {
        return object.getClass().getName() + "@" + Integer.toHexString(System.identityHashCode(object));
    }

    /**
     * Supplies field-name filters and the distinct fields they select for inclusion or exclusion.
     *
     * @param single the field for single-name filters.
     * @param first the first of two field names in alphabetical order.
     * @param second the second of the two field names.
     * @return the input names and the fields selected by each filter.
     */
    static Stream<Arguments> fieldNameFilters(final String single, final String first, final String second) {
        final String[] none = ArrayUtils.EMPTY_STRING_ARRAY;
        final String[] one = { single };
        final String[] both = { first, second };
        return Stream.of(
                Arguments.of(null, none),
                Arguments.of(ArrayUtils.EMPTY_STRING_ARRAY, none),
                Arguments.of(new String[] { null }, none),
                Arguments.of(new String[] { null, null }, none),
                Arguments.of(new String[] { null, null, null, null }, none),
                Arguments.of(new String[] { single }, one),
                Arguments.of(new String[] { null, single, null }, one),
                Arguments.of(new String[] { first, second }, both),
                Arguments.of(new String[] { second, null, second, first }, both));
    }

    /**
     * Formats comparison operands so control characters are visible in assertion failures.
     *
     * @param value the scalar value.
     * @return the value to display.
     */
    static String formatScalar(final Object value) {
        return value instanceof Character ? CharUtils.unicodeEscaped((Character) value) : value.toString();
    }

    /**
     * Supplies arrays paired with incompatible values for the diff builders.
     *
     * @return each pair in both orders, labeled by type.
     */
    static Stream<Arguments> incompatibleArrays() {
        final Stream<Arguments> primitives = primitiveArrayDiffs().map(args -> Arguments.of(args.get()[0], "value"));
        return Stream.concat(primitives, Stream.of(
                Arguments.of(new Object[] { "value" }, "value"),
                Arguments.of(new int[] { 1 }, new long[] { 1 }),
                Arguments.of(new int[] { 1 }, new Integer[] { 1 }),
                Arguments.of(new int[][] { { 1 } }, new int[] { 1 })))
                .flatMap(args -> {
                    final Object[] pair = args.get();
                    final Named<Object> left = Named.of(pair[0].getClass().getTypeName(), pair[0]);
                    final Named<Object> right = Named.of(pair[1].getClass().getTypeName(), pair[1]);
                    return Stream.of(Arguments.of(left, right), Arguments.of(right, left));
                });
    }

    /**
     * Tests whether reflection should force accessibility, using {@link AbstractReflection#getForceAccessible()}.
     *
     * @return {@link AbstractReflection#getForceAccessible()}.
     */
    protected static boolean isForceAccessible() {
        return AbstractReflection.getForceAccessible();
    }

    /**
     * Supplies Unicode strings and their expected JSON escapes for direct and reflective formatting.
     *
     * @return the named inputs and escaped values without surrounding quotes.
     */
    static Stream<Arguments> jsonUnicodeEscapes() {
        return Stream.of(
                Arguments.of(Named.of("Chinese text", "\u6D4B\u8BD5"), "\\u6D4B\\u8BD5"),
                Arguments.of(Named.of("Chinese text with JSON escapes", "\u6D4B\u8BD5 \"\\\n\r\t\b\f"), "\\u6D4B\\u8BD5 \\\"\\\\\\n\\r\\t\\b\\f"),
                Arguments.of(Named.of("Supplementary character", "\uD83D\uDE00"), "\\uD83D\\uDE00"));
    }

    /**
     * Supplies arrays of primitive rows, including ragged arrays and rows held in an {@code Object[]}.
     *
     * @return the array comparison cases.
     */
    static Stream<Arguments> nestedPrimitiveArrays() {
        return Stream.of(
                arrayArguments(() -> new boolean[][] { { false, true }, { true, false } },
                        new boolean[][] { { false, true, false }, { true, false, false } }, true),
                arrayArguments(() -> new byte[][] { { 1, 2 }, { 2, 0 } }, new byte[][] { { 1, 2, 0 }, { 2, 0, 100 } }, (byte) 127),
                arrayArguments(() -> new char[][] { { 1, 2 }, { 2, 0 } }, new char[][] { { 1, 2, 0 }, { 2, 0, 100 } }, (char) 200),
                arrayArguments(() -> new double[][] { { 1, 2 }, { 2, 0 } }, new double[][] { { 1, 2, 0 }, { 2, 0, 100 } }, 127d),
                arrayArguments(() -> new float[][] { { 1, 2 }, { 2, 0 } }, new float[][] { { 1, 2, 0 }, { 2, 0, 100 } }, 127f),
                arrayArguments(() -> new int[][] { { 1, 2 }, { 2, 0 } }, new int[][] { { 1, 2, 0 }, { 2, 0, 100 } }, 200),
                arrayArguments(() -> new long[][] { { 1, 2 }, { 2, 0 } }, new long[][] { { 1, 2, 0 }, { 2, 0, 100 } }, 200L),
                arrayArguments(() -> new short[][] { { 1, 2 }, { 2, 0 } }, new short[][] { { 1, 2, 0 }, { 2, 0, 100 } }, (short) 200),
                arrayArguments("Object[] with long[] rows", () -> new Object[] { new long[] { 1, 2 }, new long[] { 2, 4 } },
                        new Object[] { new long[] { 1, 2, 1 }, new long[] { 2, 4, 1 } }, 200L),
                arrayArguments("Object[] with int[] and long[] rows", () -> new Object[] { new int[0], new long[] { 2, 0 } },
                        new Object[] { new int[0], new long[] { 2, 0, 1 } }, 4L),
                arrayArguments("long[][] with an extra row", () -> new long[][] { { 1, 2 }, { 2, 4 } }, new long[][] { { 1, 2 }, { 2, 4 }, null }, 200L),
                arrayArguments("ragged long[][]", () -> new long[][] { { 1 }, { 2, 4 } }, new long[][] { { 1 }, { 2, 4, 100 } }, 200L));
    }

    /**
     * Supplies primitive arrays and the boxed values expected in a difference.
     *
     * @return the array, an equal array, a different array, and the two expected boxed arrays.
     */
    static Stream<Arguments> primitiveArrayDiffs() {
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

    /**
     * Supplies primitive arrays for testing the object overloads.
     *
     * @return the array comparison cases.
     */
    static Stream<Arguments> primitiveArrays() {
        return Stream.of(
                arrayArguments(() -> new boolean[] { true, false }, new boolean[] { true, false, true }, true),
                arrayArguments(() -> new byte[] { 5, 6 }, new byte[] { 5, 6, 7 }, (byte) 7),
                arrayArguments(() -> new char[] { 5, 6 }, new char[] { 5, 6, 7 }, (char) 7),
                arrayArguments(() -> new double[] { 5, 6 }, new double[] { 5, 6, 7 }, 7d),
                arrayArguments(() -> new float[] { 5, 6 }, new float[] { 5, 6, 7 }, 7f),
                arrayArguments(() -> new int[] { 5, 6 }, new int[] { 5, 6, 7 }, 7),
                arrayArguments(() -> new long[] { 5, 6 }, new long[] { 5, 6, 7 }, 7L),
                arrayArguments(() -> new short[] { 5, 6 }, new short[] { 5, 6, 7 }, (short) 7));
    }
}
