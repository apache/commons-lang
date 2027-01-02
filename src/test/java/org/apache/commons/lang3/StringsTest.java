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
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.stream.Stream;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.MethodSource;
import org.junitpioneer.jupiter.DefaultLocale;

/**
 * Tests {@link Strings}.
 */
class StringsTest extends AbstractLangTest {

    private static void assertComparisonSettings(final Strings strings, final boolean ignoreCase, final boolean nullIsLess) {
        assertEquals(!ignoreCase, strings.isCaseSensitive());
        assertEquals(ignoreCase ? 0 : 1, Integer.signum(strings.compare("a", "A")));
        assertTrue(strings.compare("a", "b") < 0);
        assertEquals(0, strings.compare(null, null));
        assertEquals(nullIsLess ? -1 : 1, Integer.signum(strings.compare(null, "a")));
        assertEquals(nullIsLess ? 1 : -1, Integer.signum(strings.compare("a", null)));
    }

    public static Stream<Strings> stringsFactory() {
        return Stream.of(Strings.CS, Strings.CI);
    }

    @ParameterizedTest
    @CsvSource({ "false, false", "false, true", "true, false", "true, true" })
    void testBuilder(final boolean ignoreCase, final boolean nullIsLess) {
        final Strings strings = Strings.builder().setIgnoreCase(ignoreCase).setNullIsLess(nullIsLess).get();
        assertComparisonSettings(strings, ignoreCase, nullIsLess);
    }

    @Test
    void testBuilderDefaults() {
        assertComparisonSettings(Strings.builder().get(), false, false);
        assertComparisonSettings(Strings.builder().setIgnoreCase(true).get(), true, false);
        assertComparisonSettings(Strings.builder().setNullIsLess(true).get(), false, true);
    }

    @Test
    void testBuilderReuse() {
        final Strings.Builder builder = Strings.builder().setIgnoreCase(true).setNullIsLess(true);
        final Strings first = builder.get();
        final Strings second = builder.setIgnoreCase(false).setNullIsLess(false).get();
        assertComparisonSettings(first, true, true);
        assertComparisonSettings(second, false, false);
    }

    @Test
    void testCaseInsensitiveConstant() {
        assertNotNull(Strings.CI);
        assertComparisonSettings(Strings.CI, true, true);
    }

    /**
     * For an empty search the case-insensitive {@code indexOf} returned {@code startPos} unchanged once it reached
     * {@code str.length() + 1}, so a start position one past the end yielded an index beyond the string instead of
     * {@code -1}.
     */
    @Test
    void testCaseInsensitiveIndexOfEmptyOutOfRange() {
        // repro: returned 4 (past the end of a length-3 string) before the fix
        final String emptySearch = StringUtils.EMPTY;
        assertEquals(-1, Strings.CI.indexOf("abc", emptySearch, 4));
        // documented out-of-range example, also -1
        assertEquals(-1, Strings.CI.indexOf("abc", emptySearch, 9));
        // the end position is still a valid empty match
        assertEquals(3, Strings.CI.indexOf("abc", emptySearch, 3));
        assertEquals(2, Strings.CI.indexOf("aabaabaa", emptySearch, 2));
        assertEquals(0, Strings.CI.indexOf(emptySearch, emptySearch, 0));
        assertEquals(0, Strings.CI.indexOf(emptySearch, emptySearch, -1));
        assertEquals(0, Strings.CI.indexOf("a", emptySearch, -1));
    }

    /**
     * {@code U+0130} lower-cases to the two-char sequence {@code "i̇"} outside Turkish locales, so pre-lower-casing the
     * search argument made the case-insensitive replace look for a two-char needle that no longer matches the single source
     * character.
     */
    @Test
    @DefaultLocale("en")
    void testCaseInsensitiveReplaceLengthChangingLowerCase() {
        assertEquals("aXb", Strings.CI.replace("aİb", "İ", "X", -1));
        assertEquals("x_y_z", Strings.CI.replace("xİyİz", "İ", "_", -1));
        assertEquals("X", Strings.CI.replaceOnce("İ", "İ", "X"));
    }

    /**
     * Expanding the existing test group {@link StringUtilsStartsEndsWithTest#testStartsWithAny()} to include case-insensitive cases
     */
    @Test
    void testCaseInsensitiveStartsWithAny() {
        // LANG-1682
        assertFalse(Strings.CI.startsWithAny(null, (String[]) null));
        assertFalse(Strings.CI.startsWithAny(null, "aBc"));
        assertFalse(Strings.CI.startsWithAny("AbCxYz", (String[]) null));
        assertFalse(Strings.CI.startsWithAny("AbCxYz"));
        assertTrue(Strings.CI.startsWithAny("AbCxYz", "aBc"));
        assertTrue(Strings.CI.startsWithAny("AbCxYz", null, "XyZ", "aBc"));
        assertFalse(Strings.CI.startsWithAny("AbCxYz", null, "XyZ", "aBcD"));
        assertTrue(Strings.CI.startsWithAny("AbCxYz", ""));
        assertTrue(Strings.CI.startsWithAny("abcxyz", null, "XyZ", "ABCX"));
        assertTrue(Strings.CI.startsWithAny("ABCXYZ", null, "XyZ", "abc"));

        assertTrue(Strings.CI.startsWithAny("AbCxYz", new StringBuilder("XyZ"), new StringBuffer("aBc")));
        assertTrue(Strings.CI.startsWithAny(new StringBuffer("AbCxYz"), new StringBuilder("XyZ"), new StringBuffer("abc")));
    }

    @Test
    void testCaseSensitiveConstant() {
        assertNotNull(Strings.CS);
        assertComparisonSettings(Strings.CS, false, true);
    }

    @ParameterizedTest
    @CsvSource({
        "abc, abc, 0, 0",
        "a, B, 1, -1",
        "ab, ABC, 1, -1",
        "abc, abcd, -1, -1",
        "É, é, -1, 0"
    })
    void testCompare(final String left, final String right, final int caseSensitiveSign, final int ignoreCaseSign) {
        assertEquals(caseSensitiveSign, Integer.signum(Strings.CS.compare(left, right)));
        assertEquals(-caseSensitiveSign, Integer.signum(Strings.CS.compare(right, left)));
        assertEquals(ignoreCaseSign, Integer.signum(Strings.CI.compare(left, right)));
        assertEquals(-ignoreCaseSign, Integer.signum(Strings.CI.compare(right, left)));
    }

    @ParameterizedTest
    @MethodSource("stringsFactory")
    void testContains(final Strings strings) {
        assertFalse(strings.contains(null, null));
        assertFalse(strings.contains(null, ""));
        assertFalse(strings.contains("abc", null));
        assertTrue(strings.contains("", ""));
        assertTrue(strings.contains("abc", ""));
        assertFalse(strings.contains("", "a"));
        assertFalse(strings.contains("abc", "abcd"));
        assertTrue(strings.contains("abc", "a"));
        assertTrue(strings.contains("abc", "bc"));
        assertEquals(!strings.isCaseSensitive(), strings.contains("abc", "ABC"));
        assertEquals(!strings.isCaseSensitive(), strings.contains("aBcD", "bC"));
        assertEquals(!strings.isCaseSensitive(), strings.contains(new StringBuilder("abAbC"), new StringBuffer("ABC")));
        assertFalse(strings.contains(new StringBuffer("abAbC"), new StringBuilder("abd")));
    }
    @ParameterizedTest
    @MethodSource("stringsFactory")
    void testEndsWithAny(final Strings strings) {
        assertFalse(strings.endsWithAny(null, "bc"));
        assertFalse(strings.endsWithAny("", ""));
        assertFalse(strings.endsWithAny("abc", (CharSequence[]) null));
        assertFalse(strings.endsWithAny("abc"));
        assertFalse(strings.endsWithAny("abc", null, "ab"));
        assertTrue(strings.endsWithAny("abc", ""));
        assertTrue(strings.endsWithAny("abc", "x", null, "bc"));
        assertEquals(!strings.isCaseSensitive(), strings.endsWithAny("abc", "x", "BC"));
    }

    @ParameterizedTest
    @MethodSource("stringsFactory")
    void testContainsAny(final Strings strings) {
        assertFalse(strings.containsAny(null, ""));
        assertFalse(strings.containsAny("", ""));
        assertFalse(strings.containsAny("abc", (CharSequence[]) null));
        assertFalse(strings.containsAny("abc"));
        assertFalse(strings.containsAny("abc", (CharSequence) null));
        assertFalse(strings.containsAny("abc", "x", null, "yz"));
        assertTrue(strings.containsAny("abc", ""));
        assertEquals(!strings.isCaseSensitive(), strings.containsAny("abc", "BC"));
        assertTrue(strings.containsAny("abc", "ab", "x", "yz"));
        assertTrue(strings.containsAny("abc", null, ""));
        assertTrue(strings.containsAny("abc", "x", null, new StringBuilder("bc")));
        assertEquals(!strings.isCaseSensitive(), strings.containsAny("abc", "x", "BC"));
    }

    @ParameterizedTest
    @MethodSource("stringsFactory")
    void testEqualsCharSequence(final Strings strings) {
        final CharSequence nullCharSequence = null;
        assertTrue(strings.equals(nullCharSequence, nullCharSequence));
        assertFalse(strings.equals(nullCharSequence, ""));
        assertFalse(strings.equals("", nullCharSequence));
        final StringBuilder builder = new StringBuilder("abc");
        final CharSequence text = builder.toString();
        assertTrue(strings.equals(text, "abc"));
        assertFalse(strings.equals(text, "abd"));
        assertEquals(!strings.isCaseSensitive(), strings.equals(text, "ABC"));
        assertTrue(strings.equals(builder, builder));
        assertTrue(strings.equals(new StringBuilder(), new StringBuffer()));
        assertTrue(strings.equals(builder, new StringBuffer("abc")));
        assertFalse(strings.equals(builder, "ab"));
        assertFalse(strings.equals("abcd", builder));
        assertFalse(strings.equals(builder, new StringBuffer("abd")));
        assertEquals(!strings.isCaseSensitive(), strings.equals(builder, new StringBuffer("aBc")));
    }

    @ParameterizedTest
    @MethodSource("stringsFactory")
    void testEqualsStrings(final Strings strings) {
        final String nullStr = null;
        assertTrue(strings.equals(nullStr, nullStr));
        assertFalse(strings.equals(nullStr, ""));
        assertFalse(strings.equals("", nullStr));
    }

    @ParameterizedTest
    @CsvSource({
        // Shrinking, unchanged and growing replacements; zero, finite and unbounded replacement counts.
        "100, 10, 9,  -1, 100",
        "100, 10, 10, -1, 100",
        "100, 10, 11,  0, 100",
        "100, 10, 11,  1, 101",
        "100, 10, 11,  2, 102",
        "100, 10, 11, -1, 110",
        "100, 100, 101, 64, 101",
        // The historical match estimates and their boundaries.
        "1000, 1, 2, -2147483648, 1016",
        "1000, 1, 2, -1, 1016",
        "1000, 1, 2, 63, 1063",
        "1000, 1, 2, 64, 1064",
        "1000, 1, 2, 65, 1064",
        "1000, 1, 2, 2147483647, 1064",
        // Just below, at and above the 20% growth cap, including its integer-rounding boundary.
        "100, 1, 2, 19, 119",
        "100, 1, 2, 20, 120",
        "100, 1, 2, 21, 120",
        "4, 1, 2147483647, 64, 4",
        "5, 1, 2147483647, 64, 6",
        "6, 1, 2147483647, 64, 7",
        // Growth multiplication and total capacity must not overflow or force a maximum-size allocation.
        "100, 1, 2147483647, 64, 120",
        "1789569699, 1, 2147483647, 64, 2147483638",
        "1789569700, 1, 2147483647, 64, 0",
        "2147483639, 1, 1, 1, 2147483639",
        "2147483640, 1, 1, 1, 0",
        "2147483647, 1, 2147483647, 64, 0"
    })
    void testInitialCapacity(final int textLength, final int searchLength, final int replacementLength, final int max, final int expected) {
        assertEquals(expected, Strings.initialCapacity(textLength, searchLength, replacementLength, max));
    }

    @Test
    void testRemoveEndRepeatedSuffix() {
        assertEquals("file.txt", Strings.CS.removeEnd("file.txt.txt", ".txt"));
    }

    @Test
    void testRemoveEndRepeatedSuffixIgnoreCase() {
        assertEquals("file.txt", Strings.CI.removeEnd("file.txt.TXT", ".txt"));
    }

    @Test
    void testRemoveStartRepeatedPrefix() {
        assertEquals("pre-name", Strings.CS.removeStart("pre-pre-name", "pre-"));
    }

    @Test
    void testRemoveStartRepeatedPrefixIgnoreCase() {
        assertEquals("pre-name", Strings.CI.removeStart("PRE-pre-name", "pre-"));
    }

    @Test
    void testReplaceEqualSearchAndReplacement() {
        final String text = "abc-abc-abc";
        final String replacement = text.substring(0, 3);
        assertSame(text, Strings.CS.replace(text, "abc", "abc"));
        assertSame(text, Strings.CS.replace(text, "abc", replacement, 2));
        assertSame(text, Strings.CS.replaceOnce(text, "abc", replacement));
        assertEquals("ABC-ABC-ABC", Strings.CS.replace(text, "abc", "ABC"));
    }

    @Test
    void testReplaceEqualSearchAndReplacementIgnoreCase() {
        final String text = "ABC-Abc-aBc";
        assertEquals("abc-abc-abc", Strings.CI.replace(text, "abc", "abc"));
        assertEquals("abc-abc-aBc", Strings.CI.replace(text, "abc", "abc", 2));
        assertEquals("abc-Abc-aBc", Strings.CI.replaceOnce(text, "abc", "abc"));
    }

    @ParameterizedTest
    @MethodSource("stringsFactory")
    void testReplaceEntireInput(final Strings strings) {
        final String text = "Abc";
        final String search = strings.isCaseSensitive() ? "Abc" : "ABC";
        final String replacement = "replacement";
        // A full match can reuse the replacement without allocating a builder or copying its contents.
        assertSame(replacement, strings.replace(text, search, replacement));
        assertSame(replacement, strings.replaceOnce(text, search, replacement));
        assertSame("x", strings.replace(text, search, "x", 2));
        assertEquals("", strings.remove(text, search));
        assertEquals(text, strings.replace(text, search, replacement, 0));
        assertEquals(text, strings.replace(text, search, null));
        assertEquals(text, strings.replace(text, "Abd", replacement));
    }

    @ParameterizedTest
    @CsvSource({
        "-2147483648, xAxA, xxxx",
        "-2, xAxA, xxxx",
        "-1, xAxA, xxxx",
        "0, aAaA, aAaA",
        "1, xAaA, xAaA",
        "2, xAxA, xxaA",
        "2147483647, xAxA, xxxx"
    })
    void testReplaceMax(final int max, final String expectedCaseSensitive, final String expectedIgnoreCase) {
        assertEquals(expectedCaseSensitive, Strings.CS.replace("aAaA", "a", "x", max));
        assertEquals(expectedIgnoreCase, Strings.CI.replace("aAaA", "a", "x", max));
    }
}
