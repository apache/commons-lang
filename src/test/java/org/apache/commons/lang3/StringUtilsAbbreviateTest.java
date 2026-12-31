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

import static org.apache.commons.lang3.LangAssertions.assertIllegalArgumentException;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertTrue;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.ValueSource;

/**
 * Tests {@link StringUtils#abbreviate(String, int)} and friends.
 */
class StringUtilsAbbreviateTest extends AbstractLangTest {

    private void assertAbbreviateWithAbbrevMarkerAndOffset(final String expected, final String abbrevMarker, final int offset, final int maxWidth) {
        final String abcdefghijklmno = "abcdefghijklmno";
        final String message = "abbreviate(String,String,int,int) failed";
        final String actual = StringUtils.abbreviate(abcdefghijklmno, abbrevMarker, offset, maxWidth);
        assertTrue(actual.length() <= maxWidth, () -> message + " -- should not be greater than maxWidth");
        assertEquals(expected, actual, message);
    }

    private void assertAbbreviateWithOffset(final String expected, final int offset, final int maxWidth) {
        final String abcdefghijklmno = "abcdefghijklmno";
        final String message = "abbreviate(String,int,int) failed";
        final String actual = StringUtils.abbreviate(abcdefghijklmno, offset, maxWidth);
        assertTrue(actual.length() <= maxWidth, () -> message + " -- should not be greater than maxWidth");
        assertEquals(expected, actual, message);
    }

    @Test
    void testAbbreviate_StringInt() {
        assertNull(StringUtils.abbreviate(null, 10));
        assertEquals("", StringUtils.abbreviate("", 10));
        assertEquals("short", StringUtils.abbreviate("short", 10));
        assertEquals("Now is ...", StringUtils.abbreviate("Now is the time for all good men to come to the aid of their party.", 10));
        final String raspberry = "raspberry peach";
        assertEquals("raspberry p...", StringUtils.abbreviate(raspberry, 14));
        assertEquals("raspberry peach", StringUtils.abbreviate("raspberry peach", 15));
        assertEquals("raspberry peach", StringUtils.abbreviate("raspberry peach", 16));
        assertEquals("abc...", StringUtils.abbreviate("abcdefg", 6));
        assertEquals("abcdefg", StringUtils.abbreviate("abcdefg", 7));
        assertEquals("abcdefg", StringUtils.abbreviate("abcdefg", 8));
        assertEquals("a...", StringUtils.abbreviate("abcdefg", 4));
        assertEquals("", StringUtils.abbreviate("", 4));
        assertIllegalArgumentException(() -> StringUtils.abbreviate("abc", 3), "StringUtils.abbreviate expecting IllegalArgumentException");
    }

    @Test
    void testAbbreviate_StringIntInt() {
        assertNull(StringUtils.abbreviate(null, 10, 12));
        assertEquals("", StringUtils.abbreviate("", 0, 10));
        assertEquals("", StringUtils.abbreviate("", 2, 10));
        assertIllegalArgumentException(() -> StringUtils.abbreviate("abcdefghij", 0, 3),
                "StringUtils.abbreviate expecting IllegalArgumentException");
        assertIllegalArgumentException(() -> StringUtils.abbreviate("abcdefghij", 5, 6),
                "StringUtils.abbreviate expecting IllegalArgumentException");
        final String raspberry = "raspberry peach";
        assertEquals("raspberry peach", StringUtils.abbreviate(raspberry, 11, 15));
        assertNull(StringUtils.abbreviate(null, 7, 14));
        assertAbbreviateWithOffset("abcdefg...", -1, 10);
        assertAbbreviateWithOffset("abcdefg...", 0, 10);
        assertAbbreviateWithOffset("abcdefg...", 1, 10);
        assertAbbreviateWithOffset("abcdefg...", 2, 10);
        assertAbbreviateWithOffset("abcdefg...", 3, 10);
        assertAbbreviateWithOffset("abcdefg...", 4, 10);
        assertAbbreviateWithOffset("...fghi...", 5, 10);
        assertAbbreviateWithOffset("...ghij...", 6, 10);
        assertAbbreviateWithOffset("...hijk...", 7, 10);
        assertAbbreviateWithOffset("...ijklmno", 8, 10);
        assertAbbreviateWithOffset("...ijklmno", 9, 10);
        assertAbbreviateWithOffset("...ijklmno", 10, 10);
        assertAbbreviateWithOffset("...ijklmno", 11, 10);
        assertAbbreviateWithOffset("...ijklmno", 12, 10);
        assertAbbreviateWithOffset("...ijklmno", 13, 10);
        assertAbbreviateWithOffset("...ijklmno", 14, 10);
        assertAbbreviateWithOffset("...ijklmno", 15, 10);
        assertAbbreviateWithOffset("...ijklmno", 16, 10);
        assertAbbreviateWithOffset("...ijklmno", Integer.MAX_VALUE, 10);
        // A narrow result need not include the character at the requested offset.
        assertEquals("a...", StringUtils.abbreviate("abcdef", 4, 4));
        // abbreviating a shorter string allows maxWidth < 7
        assertEquals("...efg", StringUtils.abbreviate("abcdefg", 5, 6));
    }

    @Test
    void testAbbreviate_StringStringInt() {
        assertNull(StringUtils.abbreviate(null, null, 10));
        assertNull(StringUtils.abbreviate(null, "...", 10));
        assertEquals("paranaguac", StringUtils.abbreviate("paranaguacu", null, 10));
        assertEquals("", StringUtils.abbreviate("", "...", 2));
        assertEquals("wai**", StringUtils.abbreviate("waiheke", "**", 5));
        assertEquals("And af,,,,", StringUtils.abbreviate("And after a long time, he finally met his son.", ",,,,", 10));
        final String raspberry = "raspberry peach";
        assertEquals("raspberry pe..", StringUtils.abbreviate(raspberry, "..", 14));
        assertEquals("raspberry peach", StringUtils.abbreviate("raspberry peach", "---*---", 15));
        assertEquals("raspberry peach", StringUtils.abbreviate("raspberry peach", ".", 16));
        assertEquals("abc()(", StringUtils.abbreviate("abcdefg", "()(", 6));
        assertEquals("abcdefg", StringUtils.abbreviate("abcdefg", ";", 7));
        assertEquals("abcdefg", StringUtils.abbreviate("abcdefg", "_-", 8));
        assertEquals("abc.", StringUtils.abbreviate("abcdefg", ".", 4));
        assertEquals("", StringUtils.abbreviate("", 4));
        assertIllegalArgumentException(() -> StringUtils.abbreviate("abcdefghij", "...", 3),
                "StringUtils.abbreviate expecting IllegalArgumentException");
    }

    @Test
    void testAbbreviate_StringStringIntInt() {
        assertNull(StringUtils.abbreviate(null, null, 10, 12));
        assertNull(StringUtils.abbreviate(null, "...", 10, 12));
        assertEquals("", StringUtils.abbreviate("", null, 0, 10));
        assertEquals("", StringUtils.abbreviate("", "...", 2, 10));
        assertEquals("abcdefg", StringUtils.abbreviate("abcdefg", null, 2, 10));
        assertEquals("abcdefg", StringUtils.abbreviate("abcdefg", "", 2, 10));
        assertEquals("abc", StringUtils.abbreviate("abcdefg", null, 0, 3));
        assertEquals("cde", StringUtils.abbreviate("abcdefg", null, 2, 3));
        assertEquals("abc", StringUtils.abbreviate("abcdefg", "", 0, 3));
        assertEquals("cde", StringUtils.abbreviate("abcdefg", "", 2, 3));
        assertIllegalArgumentException(() -> StringUtils.abbreviate("abcdefghij", "::", 0, 2),
                "StringUtils.abbreviate expecting IllegalArgumentException");
        assertIllegalArgumentException(() -> StringUtils.abbreviate("abcdefghij", "!!.", 5, 6),
                "StringUtils.abbreviate expecting IllegalArgumentException");
        final String raspberry = "raspberry peach";
        assertEquals("raspberry peach", StringUtils.abbreviate(raspberry, "--", 12, 15));
        assertNull(StringUtils.abbreviate(null, ";", 7, 14));
        assertAbbreviateWithAbbrevMarkerAndOffset("abcdefgh;;", ";;", -1, 10);
        assertAbbreviateWithAbbrevMarkerAndOffset("abcdefghi.", ".", 0, 10);
        assertAbbreviateWithAbbrevMarkerAndOffset("abcdefgh++", "++", 1, 10);
        assertAbbreviateWithAbbrevMarkerAndOffset("abcdefghi*", "*", 2, 10);
        assertAbbreviateWithAbbrevMarkerAndOffset("abcdef{{{{", "{{{{", 4, 10);
        assertAbbreviateWithAbbrevMarkerAndOffset("abcdef____", "____", 5, 10);
        assertAbbreviateWithAbbrevMarkerAndOffset("==fghijk==", "==", 5, 10);
        assertAbbreviateWithAbbrevMarkerAndOffset("___ghij___", "___", 6, 10);
        assertAbbreviateWithAbbrevMarkerAndOffset("…ghijklmno", "…", 6, 10);
        assertAbbreviateWithAbbrevMarkerAndOffset("/ghijklmno", "/", 7, 10);
        assertAbbreviateWithAbbrevMarkerAndOffset("/ghijklmno", "/", 8, 10);
        assertAbbreviateWithAbbrevMarkerAndOffset("/ghijklmno", "/", 9, 10);
        assertAbbreviateWithAbbrevMarkerAndOffset("///ijklmno", "///", 10, 10);
        assertAbbreviateWithAbbrevMarkerAndOffset("//hijklmno", "//", 10, 10);
        assertAbbreviateWithAbbrevMarkerAndOffset("//hijklmno", "//", 11, 10);
        assertAbbreviateWithAbbrevMarkerAndOffset("...ijklmno", "...", 12, 10);
        assertAbbreviateWithAbbrevMarkerAndOffset("/ghijklmno", "/", 13, 10);
        assertAbbreviateWithAbbrevMarkerAndOffset("/ghijklmno", "/", 14, 10);
        assertAbbreviateWithAbbrevMarkerAndOffset("999ijklmno", "999", 15, 10);
        assertAbbreviateWithAbbrevMarkerAndOffset("_ghijklmno", "_", 16, 10);
        assertAbbreviateWithAbbrevMarkerAndOffset("+ghijklmno", "+", Integer.MAX_VALUE, 10);
        // A narrow result need not include the character at the requested offset.
        assertEquals("a.", StringUtils.abbreviate("abcdef", ".", 2, 2));
        // abbreviating a shorter string allows maxWidth < abbrevMarker.length * 2 + 1
        assertEquals("..de", StringUtils.abbreviate("abcde", "..", 4, 4));
        assertEquals("....fg", StringUtils.abbreviate("abcdefg", "....", 5, 6));
    }

    // Fixed LANG-1463
    @Test
    void testAbbreviateMarkerWithEmptyString() {
        final String greaterThanMaxTest = "much too long text";
        assertEquals("much too long", StringUtils.abbreviate(greaterThanMaxTest, "", 13));
    }

    @Test
    void testAbbreviateMiddle() {
        // javadoc examples
        assertNull(StringUtils.abbreviateMiddle(null, null, 0));
        assertEquals("abc", StringUtils.abbreviateMiddle("abc", null, 0));
        assertEquals("abc", StringUtils.abbreviateMiddle("abc", ".", 0));
        assertEquals("abc", StringUtils.abbreviateMiddle("abc", ".", 3));
        assertEquals("ab.f", StringUtils.abbreviateMiddle("abcdef", ".", 4));
        // JIRA issue (LANG-405) example (slightly different than actual expected result)
        assertEquals("A very long text with un...f the text is complete.", StringUtils.abbreviateMiddle(
                "A very long text with unimportant stuff in the middle but interesting start and end to see if the text is complete.", "...", 50));
        // Test a much longer text :)
        final String longText = "Start text" + StringUtils.repeat("x", 10000) + "Close text";
        assertEquals("Start text->Close text", StringUtils.abbreviateMiddle(longText, "->", 22));
        // Test negative length
        assertEquals("abc", StringUtils.abbreviateMiddle("abc", ".", -1));
        // Test boundaries
        // Fails to change anything as method ensures first and last char are kept
        assertEquals("abc", StringUtils.abbreviateMiddle("abc", ".", 1));
        assertEquals("abc", StringUtils.abbreviateMiddle("abc", ".", 2));
        // Test length of n=1
        assertEquals("a", StringUtils.abbreviateMiddle("a", ".", 1));
        // Test smallest length that can lead to success
        assertEquals("a.d", StringUtils.abbreviateMiddle("abcd", ".", 3));
        // More from LANG-405
        assertEquals("a..f", StringUtils.abbreviateMiddle("abcdef", "..", 4));
        assertEquals("ab.ef", StringUtils.abbreviateMiddle("abcdef", ".", 5));
    }

    @Test
    void testAbbreviateMiddleSurrogatePair() {
        // U+1F600 GRINNING FACE is a single supplementary code point stored as a surrogate pair
        final String grin = "😀";
        // the head cut backs off the pair so the middle is never preceded by a lone high surrogate
        assertEquals("a." + "b", StringUtils.abbreviateMiddle("a" + grin + grin + "b", ".", 4));
        // the tail cut skips the orphaned low surrogate so the middle is never followed by one
        assertEquals(grin + "..", StringUtils.abbreviateMiddle(grin + "abc" + grin, "..", 5));
        // The first or both endpoint characters can be omitted.
        assertEquals(".c", StringUtils.abbreviateMiddle(grin + "abc", ".", 3));
        assertEquals(".", StringUtils.abbreviateMiddle(grin + "abc" + grin, ".", 3));
        // a cut that lands between two whole code points is unchanged
        assertEquals("ab.d", StringUtils.abbreviateMiddle("ab" + grin + "cd", ".", 4));
        assertEquals("ab.f", StringUtils.abbreviateMiddle("abcdef", ".", 4));
        // results stay within length and never contain an unpaired surrogate
        final String source = "a" + grin + "b" + grin + "cd" + grin + "ef";
        for (int len = 3; len < source.length(); len++) {
            final String result = StringUtils.abbreviateMiddle(source, ".", len);
            assertTrue(result.length() <= len, () -> "result longer than length: " + result);
            for (int i = 0; i < result.length(); i++) {
                final char ch = result.charAt(i);
                if (Character.isHighSurrogate(ch)) {
                    assertTrue(i + 1 < result.length() && Character.isLowSurrogate(result.charAt(i + 1)), "lone high surrogate in: " + result);
                    i++; // skip the paired low surrogate
                } else {
                    assertFalse(Character.isLowSurrogate(ch), "lone low surrogate in: " + result);
                }
            }
        }
    }

    @ParameterizedTest
    @ValueSource(ints = { Integer.MIN_VALUE, Integer.MIN_VALUE + 1, Integer.MIN_VALUE + 15, Integer.MIN_VALUE + 16, -1, 0 })
    void testAbbreviateNonPositiveOffset(final int offset) {
        assertAbbreviateWithOffset("abcdefg...", offset, 10);
    }

    @ParameterizedTest
    @ValueSource(ints = { Integer.MIN_VALUE, Integer.MIN_VALUE + 1, Integer.MIN_VALUE + 15, Integer.MIN_VALUE + 16, -1, 0 })
    void testAbbreviateNonPositiveOffsetWithMarker(final int offset) {
        assertAbbreviateWithAbbrevMarkerAndOffset("abcdefgh++", "++", offset, 10);
        assertAbbreviateWithAbbrevMarkerAndOffset("abcdefghij", "", offset, 10);
        assertAbbreviateWithAbbrevMarkerAndOffset("abcdefghij", null, offset, 10);
    }

    @Test
    void testAbbreviateSurrogatePair() {
        // U+1F600 GRINNING FACE is a single supplementary code point stored as a surrogate pair
        final String grin = "😀";
        // the head cut backs off the pair so the marker is never preceded by a lone high surrogate
        assertEquals("...", StringUtils.abbreviate(grin + "abcdef", 4));
        assertEquals(grin + "...", StringUtils.abbreviate(grin + "abcdef", 5));
        assertEquals(".", StringUtils.abbreviate(grin + "abc", ".", 2));
        // A cut starting at an offset inside a surrogate pair skips the entire pair.
        assertEquals("...e...", StringUtils.abbreviate("abcd" + grin + "efghijkl", 5, 7));
        assertEquals(".e.", StringUtils.abbreviate("abcd" + grin + "efghijkl", ".", 5, 3));
        // a trailing supplementary code point is kept whole rather than sliced into a lone low surrogate
        assertEquals("..." + grin, StringUtils.abbreviate("abcdef" + grin, 6, 5));
        // an input that is only the pair is kept whole or dropped, never split into a lone surrogate
        assertEquals(grin, StringUtils.abbreviate(grin, 4));
        assertEquals(grin, StringUtils.abbreviate(grin, 0, 5));
        assertEquals(grin, StringUtils.abbreviate(grin, 1, 4));
        assertEquals(grin, StringUtils.abbreviate(grin, "x", 0, 2));
        assertEquals(grin, StringUtils.abbreviate(grin, "x", 1, 2));
        assertEquals(grin, StringUtils.abbreviate(grin, "", 0, 2));
        assertEquals("", StringUtils.abbreviate(grin, "", 0, 1));
        // results stay within maxWidth and never contain an unpaired surrogate
        for (int width = 4; width <= 8; width++) {
            final String result = StringUtils.abbreviate("a" + grin + "b" + grin + "cd", width);
            assertTrue(result.length() <= width, () -> "result longer than maxWidth: " + result);
            for (int i = 0; i < result.length(); i++) {
                final char ch = result.charAt(i);
                if (Character.isHighSurrogate(ch)) {
                    assertTrue(i + 1 < result.length() && Character.isLowSurrogate(result.charAt(i + 1)), "lone high surrogate in: " + result);
                    i++; // skip the paired low surrogate
                } else {
                    assertFalse(Character.isLowSurrogate(ch), "lone low surrogate in: " + result);
                }
            }
        }
    }

    @Test
    void testAbbreviateWithOffsetBoundaries() {
        final String text = "Now is the time for all good men";
        assertEquals("...the time for...", StringUtils.abbreviate(text, 7, 18));
        assertEquals("...the time for...", StringUtils.abbreviate(text, "...", 7, 18));
        assertAbbreviateWithOffset("a...", 4, 4);
        assertAbbreviateWithAbbrevMarkerAndOffset("a.", ".", 2, 2);
        assertAbbreviateWithAbbrevMarkerAndOffset("..e..", "..", 4, 5);
        assertIllegalArgumentException(() -> StringUtils.abbreviate("abcdefghij", "..", 4, 4), "Two markers require room for at least one code unit");
    }

    @Test
    void testAbbreviateWithOffsetSurrogatePairs() {
        // Moving past the low surrogate leaves exactly enough space for the rest of the text.
        assertEquals("...efgh", StringUtils.abbreviate("abcd😀efgh", 5, 7));
        assertEquals("...efg", StringUtils.abbreviate("abcd😀efg", 5, 6));
        assertEquals("..xy", StringUtils.abbreviate("abc😀xy", "..", 4, 4));
        // One more character still requires a trailing marker.
        assertIllegalArgumentException(() -> StringUtils.abbreviate("abcd😀efgh", 5, 6));
        assertIllegalArgumentException(() -> StringUtils.abbreviate("abc😀xyz", "..", 4, 4));
        // The trailing cut must not retain half of a pair, even if no source characters remain.
        assertEquals("...f...", StringUtils.abbreviate("abcdef😀ghij", 5, 8));
        assertEquals("......", StringUtils.abbreviate("abcd😀😀efgh", 5, 7));
        assertEquals("😀ef😀", StringUtils.abbreviate("abcdefghijk", "😀", 4, 6));
        assertEquals("c", StringUtils.abbreviate("abc😀def", null, 2, 2));
    }

    @Test
    void testEmoji() {
        // LANG-1770. Width counts UTF-16 code units, including the three dots.
        final String foxes = "🦊🦊🦊🦊🦊🦊";
        final String family = "👩🏻‍👨🏻‍👦🏻‍👦🏻";
        final String[] expectedFoxes = { "...", "🦊...", "🦊...", "🦊🦊...", "🦊🦊...", "🦊🦊🦊...", "🦊🦊🦊..." };
        final String[] expectedFamily = { "...", "👩...", "👩...", "👩🏻...", "👩🏻‍...", "👩🏻‍...", "👩🏻‍👨..." };
        for (int width = 4; width <= 10; width++) {
            assertEquals(expectedFoxes[width - 4], StringUtils.abbreviate(foxes, width));
            assertEquals(expectedFamily[width - 4], StringUtils.abbreviate(family, width));
        }
    }
}
