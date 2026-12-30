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

package org.apache.commons.lang3;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.stream.IntStream;
import java.util.stream.Stream;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.MethodSource;
import org.junit.jupiter.params.provider.NullAndEmptySource;
import org.junit.jupiter.params.provider.ValueSource;

/**
 * Index-boundary regressions using virtual inputs, without large allocations or long scans.
 */
class StringsOverflowTest extends AbstractLangTest {

    private static final class RepeatedCharSequence implements CharSequence {

        private int charAtCalls;
        private final int length;

        private RepeatedCharSequence(final int length) {
            this.length = length;
        }

        @Override
        public char charAt(final int index) {
            if (index < 0 || index >= length) {
                throw new IndexOutOfBoundsException("Index: " + index + ", length: " + length);
            }
            charAtCalls++;
            return 'a';
        }

        @Override
        public int length() {
            return length;
        }

        @Override
        public CharSequence subSequence(final int start, final int end) {
            if (start < 0 || end < start || end > length) {
                throw new IndexOutOfBoundsException();
            }
            return new RepeatedCharSequence(end - start);
        }

        @Override
        public String toString() {
            throw new AssertionError("The search must not materialize the virtual input");
        }
    }

    static Stream<CharSequence> indexOfInputs() {
        return Stream.of("abc", new StringBuilder("abc"), new StringBuffer("abc"));
    }

    static Stream<CharSequence> longSearchInputs() {
        final String run = StringUtils.repeat('a', CharSequenceUtils.TO_STRING_LIMIT);
        final String text = run + "b" + run + "a!";
        return Stream.of(text, new StringBuilder(text), new StringBuffer(text));
    }

    @ParameterizedTest
    @MethodSource("indexOfInputs")
    void testCaseSensitiveIndexOfBounds(final CharSequence input) {
        final CharSequence empty = new RepeatedCharSequence(0);
        assertEquals(0, Strings.CS.indexOf(input, empty, Integer.MIN_VALUE));
        assertEquals(2, Strings.CS.indexOf(input, empty, 2));
        assertEquals(input.length(), Strings.CS.indexOf(input, empty, Integer.MAX_VALUE));
        assertEquals(0, Strings.CS.indexOf(input, new StringBuilder("abc"), Integer.MIN_VALUE));
        assertEquals(1, Strings.CS.indexOf(input, new StringBuilder("bc"), 1));
    }

    @ParameterizedTest
    @MethodSource("indexOfInputs")
    void testCaseSensitiveSearchDoesNotMaterializeImpossibleMatches(final CharSequence input) {
        final CharSequence oversized = new RepeatedCharSequence(Integer.MAX_VALUE);
        assertEquals(-1, Strings.CS.indexOf(input, oversized));
        assertFalse(Strings.CS.contains(input, oversized));
        assertFalse(Strings.CS.containsAny(input, oversized));
        assertEquals(-1, Strings.CS.indexOf(input, new RepeatedCharSequence(2), 2));
        assertEquals(-1, Strings.CS.indexOf(input, new RepeatedCharSequence(1), Integer.MAX_VALUE));
    }

    @ParameterizedTest
    @MethodSource("longSearchInputs")
    void testCaseSensitiveSearchDoesNotMaterializeLongSequence(final CharSequence input) {
        final int length = CharSequenceUtils.TO_STRING_LIMIT + 1;
        final CharSequence search = new RepeatedCharSequence(length);
        assertEquals(length, Strings.CS.indexOf(input, search));
        assertEquals(length, Strings.CS.indexOf(input, search, length));
        assertEquals(-1, Strings.CS.indexOf(input, search, length + 1));
        assertTrue(Strings.CS.contains(input, search));
        assertTrue(Strings.CS.containsAny(input, "z", search));
        assertFalse(Strings.CS.contains(input, new RepeatedCharSequence(length + 1)));
    }

    @ParameterizedTest
    @MethodSource("longSearchInputs")
    void testCaseSensitiveSearchFirstCharacterMissingOrTooLate(final CharSequence input) {
        final String tail = StringUtils.repeat('a', CharSequenceUtils.TO_STRING_LIMIT);
        assertEquals(-1, Strings.CS.indexOf(input, new StringBuilder("z").append(tail)));
        assertEquals(-1, Strings.CS.indexOf(input, new StringBuilder("!").append(tail)));
    }

    @ParameterizedTest
    @MethodSource("longSearchInputs")
    void testCaseSensitiveSearchForSelf(final CharSequence input) {
        assertEquals(0, Strings.CS.indexOf(input, input, Integer.MIN_VALUE));
        assertEquals(0, Strings.CS.indexOf(input, input));
        assertEquals(-1, Strings.CS.indexOf(input, input, 1));
    }

    @Test
    void testCaseSensitiveSearchOverlappingPrefixes() {
        final String run = StringUtils.repeat('a', CharSequenceUtils.TO_STRING_LIMIT);
        final String text = "a" + run + "bc" + run;
        final StringBuilder search = new StringBuilder(run).append("bc");
        for (final CharSequence input : new CharSequence[] { text, new StringBuilder(text), new StringBuffer(text) }) {
            // The prefix at zero fails, the overlapping one at one matches, and the final prefix has no room for the suffix.
            assertEquals(1, Strings.CS.indexOf(input, search));
            assertEquals(-1, Strings.CS.indexOf(input, search, 2));
        }
    }

    @Test
    void testCaseSensitiveSearchSkipsPartialPrefixes() {
        final int limit = CharSequenceUtils.TO_STRING_LIMIT;
        final StringBuffer input = new StringBuffer(StringUtils.repeat('a', limit) + "b" + StringUtils.repeat("ab", 4096));
        final RepeatedCharSequence search = new RepeatedCharSequence(limit + 2);
        assertEquals(-1, Strings.CS.indexOf(input, search));
        // Only the first candidate has a complete prefix. Later single-character matches must not trigger repeated comparisons.
        assertTrue(search.charAtCalls <= search.length(), "Search character reads: " + search.charAtCalls);
    }

    @ParameterizedTest
    @ValueSource(ints = { Integer.MAX_VALUE - 1, Integer.MAX_VALUE })
    void testIndexOfEmptySearchAtMaximumLength(final int length) {
        final CharSequence input = new RepeatedCharSequence(length);
        assertEquals(0, Strings.CI.indexOf(input, ""));
        for (final int start : new int[] { Integer.MIN_VALUE, -1, 1, length - 1, length }) {
            assertEquals(Math.max(start, 0), Strings.CI.indexOf(input, "", start), "start=" + start);
        }
        if (length < Integer.MAX_VALUE) {
            assertEquals(-1, Strings.CI.indexOf(input, "", length + 1));
        }
    }

    @ParameterizedTest
    @CsvSource({
        "2147483646, 1",
        "2147483646, 2",
        "2147483647, 1",
        "2147483647, 2"
    })
    void testIndexOfNonEmptySearchAtMaximumLength(final int length, final int searchLength) {
        final CharSequence input = new RepeatedCharSequence(length);
        final String search = StringUtils.repeat('A', searchLength);
        final int lastStart = length - searchLength;
        assertEquals(lastStart - 1, Strings.CI.indexOf(input, search, lastStart - 1));
        assertEquals(lastStart, Strings.CI.indexOf(input, search, lastStart));
        assertEquals(-1, Strings.CI.indexOf(input, search, lastStart + 1));
        // A miss at the last candidate must terminate without wrapping the loop counter.
        assertEquals(-1, Strings.CI.indexOf(input, StringUtils.repeat('B', searchLength), lastStart));
    }

    @ParameterizedTest
    @CsvSource({
        "2147483630, 17",
        "2147483630, 18",
        "2147483631, 16",
        "2147483631, 17",
        "2147483646, 1",
        "2147483646, 2",
        "2147483647, 1",
        "2147483647, 2"
    })
    void testLastIndexOfAtMaximumLength(final int length, final int searchLength) {
        final CharSequence input = new RepeatedCharSequence(length);
        final String search = StringUtils.repeat('a', searchLength);
        final int lastStart = length - searchLength;
        assertEquals(lastStart, Strings.CS.lastIndexOf(input, search));
        // Cross both the last valid match and the former start+searchLength overflow boundary.
        final int[] starts = IntStream.of(lastStart - 1, lastStart, lastStart + 1, length - 1, Integer.MAX_VALUE).distinct().toArray();
        for (final int start : starts) {
            assertEquals(Math.min(start, lastStart), Strings.CS.lastIndexOf(input, search, start), "start=" + start);
        }
    }

    @ParameterizedTest
    @MethodSource("longSearchInputs")
    void testLastIndexOfAtStringConversionLimit(final CharSequence input) {
        final int limit = CharSequenceUtils.TO_STRING_LIMIT;
        final String run = StringUtils.repeat('a', limit);
        final StringBuilder shortSearch = new StringBuilder(run);
        assertEquals(limit + 2, Strings.CS.lastIndexOf(input, run));
        assertEquals(limit + 2, Strings.CS.lastIndexOf(input, shortSearch));
        assertEquals(0, Strings.CS.lastIndexOf(input, shortSearch, limit));
        final CharSequence longSearch = new RepeatedCharSequence(limit + 1);
        assertEquals(limit + 1, Strings.CS.lastIndexOf(input, longSearch));
        assertEquals(-1, Strings.CS.lastIndexOf(input, longSearch, limit));
    }

    @Test
    void testLastIndexOfAvoidsUnnecessaryConversion() {
        final CharSequence search = new RepeatedCharSequence(2);
        assertEquals(1, Strings.CS.lastIndexOf(new RepeatedCharSequence(3), search));
        assertEquals(-1, Strings.CS.lastIndexOf("a", search));
        assertEquals(-1, Strings.CS.lastIndexOf("aaa", search, -1));
        assertEquals(3, Strings.CS.lastIndexOf("aaa", new RepeatedCharSequence(0), Integer.MAX_VALUE));
    }

    @ParameterizedTest
    @ValueSource(ints = { 0, 1, CharSequenceUtils.TO_STRING_LIMIT + 1 })
    void testLastIndexOfSelfDoesNotReadCharacters(final int length) {
        final RepeatedCharSequence input = new RepeatedCharSequence(length);
        assertEquals(-1, Strings.CS.lastIndexOf(input, input, -1));
        assertEquals(0, Strings.CS.lastIndexOf(input, input, 0));
        assertEquals(0, Strings.CS.lastIndexOf(input, input));
        assertEquals(0, Strings.CS.lastIndexOf(input, input, Integer.MAX_VALUE));
        assertEquals(0, input.charAtCalls);
    }

    @Test
    void testSearchLongerThanMaximumLengthInput() {
        final CharSequence input = new RepeatedCharSequence(Integer.MAX_VALUE - 1);
        final CharSequence search = new RepeatedCharSequence(Integer.MAX_VALUE);
        assertEquals(-1, Strings.CI.indexOf(input, search));
        assertEquals(-1, Strings.CS.lastIndexOf(input, search));
    }

    @ParameterizedTest
    @NullAndEmptySource
    void testStringUtilsContainsAnySkipsSearchCharsForEmptyInput(final String input) {
        final RepeatedCharSequence searchChars = new RepeatedCharSequence(3);
        assertFalse(StringUtils.containsAny(input, searchChars));
        assertEquals(0, searchChars.charAtCalls);
    }

    @Test
    void testStringUtilsIndexOfAnyStopsAtZero() {
        final RepeatedCharSequence laterSearch = new RepeatedCharSequence(1);
        assertEquals(0, StringUtils.indexOfAny(new RepeatedCharSequence(3), "a", laterSearch));
        assertEquals(0, laterSearch.charAtCalls);
    }

    @Test
    void testStringUtilsLastIndexOfAnyStopsAtLength() {
        final RepeatedCharSequence input = new RepeatedCharSequence(Integer.MAX_VALUE);
        assertEquals(input.length(), StringUtils.lastIndexOfAny(input, "", "a"));
        assertEquals(0, input.charAtCalls);
    }

    @Test
    void testStringUtilsSkipsInputForEmptySearchChars() {
        final RepeatedCharSequence input = new RepeatedCharSequence(3);
        assertFalse(StringUtils.containsAny(input, ArrayUtils.EMPTY_CHAR_ARRAY));
        assertTrue(StringUtils.containsNone(input, ArrayUtils.EMPTY_CHAR_ARRAY));
        assertTrue(StringUtils.containsNone(input, ""));
        assertFalse(StringUtils.containsOnly(input, ""));
        assertEquals(0, input.charAtCalls);
    }
}
