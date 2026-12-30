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

import static org.apache.commons.lang3.StringUtils.INDEX_NOT_FOUND;

/**
 * Operations on {@link CharSequence} that are
 * {@code null} safe.
 *
 * @see CharSequence
 * @since 3.0
 */
public class CharSequenceUtils {

    /**
     * Maximum search length for which a single candidate in a {@link StringBuffer} still uses a bounded prefix to reduce synchronized {@code charAt} calls.
     */
    private static final int STRING_BUFFER_PREFIX_LIMIT = 256;

    /**
     * Whether the running JDK compares supplementary code points as a unit when ignoring case in
     * {@link String#regionMatches(boolean, int, String, int, int)}. The probe compares Deseret capital letter long I (U+10400)
     * with its lowercase form (U+10428) so other {@link CharSequence} implementations follow the same behavior.
     */
    private static final boolean STRING_FOLDS_SUPPLEMENTARY_CASE = new String(Character.toChars(0x10400)).regionMatches(true, 0,
            new String(Character.toChars(0x10428)), 0, 2);

    static final int TO_STRING_LIMIT = 16;

    /**
     * Tests whether two code points are equal ignoring case, matching the folding used by {@link String#regionMatches(boolean, int, String, int, int)}.
     *
     * @param cp1 The first code point.
     * @param cp2 The second code point.
     * @return whether the code points are equal ignoring case.
     */
    private static boolean equalsIgnoreCase(final int cp1, final int cp2) {
        final int u1 = Character.toUpperCase(cp1);
        final int u2 = Character.toUpperCase(cp2);
        return u1 == u2 || Character.toLowerCase(u1) == Character.toLowerCase(u2);
    }

    /**
     * Finds the first occurrence of a search sequence at or after the start index.
     *
     * <p>
     * For {@link String}, {@link StringBuilder}, and {@link StringBuffer} inputs, uses the JDK search methods to locate matches.
     * For a long non-String search sequence, copies only a bounded prefix and compares the rest in place at each prefix match.
     * If only one starting position is possible, skips the prefix search and compares characters directly, except for {@link StringBuffer} inputs
     * with search sequences of at most {@value #STRING_BUFFER_PREFIX_LIMIT} characters.
     * </p>
     *
     * <p>
     * Scans other {@link CharSequence} inputs in place because calling {@code toString()} on a builder such as
     * {@code org.apache.commons.lang3.text.StrBuilder} copies the entire buffer. Callers such as {@code deleteAll} and {@code replaceAll}
     * search once per occurrence, so repeated copies can make the total allocation grow quadratically with the input length.
     * </p>
     *
     * @param cs         The {@link CharSequence} to be processed.
     * @param searchChar The {@link CharSequence} to be searched for.
     * @param start      The start index.
     * @return The index where the search sequence was found, or {@code -1} if there is no such occurrence.
     */
    static int indexOf(final CharSequence cs, final CharSequence searchChar, final int start) {
        if (cs == null || searchChar == null) {
            return INDEX_NOT_FOUND;
        }
        // Check the bounds before toString() can copy a search sequence that cannot fit.
        final int len1 = cs.length();
        final int len2 = searchChar.length();
        final int from = Math.max(start, 0);
        if (len2 == 0) {
            return Math.min(from, len1);
        }
        if (len2 > len1 - from) {
            return INDEX_NOT_FOUND;
        }
        if (cs == searchChar) {
            return 0;
        }
        final int max = len1 - len2;
        if (cs instanceof String || cs instanceof StringBuilder || cs instanceof StringBuffer) {
            if (searchChar instanceof String || len2 <= TO_STRING_LIMIT) {
                return indexOfString(cs, searchChar.toString(), from);
            }
            if (from == max && (!(cs instanceof StringBuffer) || len2 > STRING_BUFFER_PREFIX_LIMIT)) {
                return matchesAfterPrefix(cs, searchChar, len2, from, 0) ? from : INDEX_NOT_FOUND;
            }
            final String prefix = new StringBuilder(TO_STRING_LIMIT).append(searchChar, 0, TO_STRING_LIMIT).toString();
            // Advance by one so overlapping prefixes remain candidates.
            for (int i = indexOfString(cs, prefix, from); i != INDEX_NOT_FOUND && i <= max; i = indexOfString(cs, prefix, i + 1)) {
                if (matchesAfterPrefix(cs, searchChar, len2, i, TO_STRING_LIMIT)) {
                    return i;
                }
                if (i == max) {
                    // No later prefix can leave room for the full search sequence.
                    break;
                }
            }
            return INDEX_NOT_FOUND;
        }
        // Direct scan without copying cs; matches the semantics of String.indexOf(String, int).
        final char char0 = searchChar.charAt(0);
        for (int i = from; i <= max; i++) {
            if (cs.charAt(i) == char0 && matchesAfterPrefix(cs, searchChar, len2, i, 1)) {
                return i;
            }
        }
        return INDEX_NOT_FOUND;
    }

    /**
     * Finds the first occurrence of a Unicode code point in {@code cs} at or after the start index.
     * <p>
     * Indices count UTF-16 code units. Values from {@code 0} through {@code 0xFFFF} match a single {@code char}.
     * For a supplementary code point, the returned index is that of the high surrogate.
     * </p>
     *
     * @param cs         The sequence to search, must not be {@code null}.
     * @param searchChar The Unicode code point to find.
     * @param start      The start index, inclusive. Negative values are treated as zero.
     * @return The matching index, or {@code -1} if the code point is invalid or no match is found.
     * @see String#indexOf(int, int)
     * @since 3.6 updated to behave more like {@link String}.
     */
    static int indexOf(final CharSequence cs, final int searchChar, int start) {
        if (cs instanceof String) {
            return ((String) cs).indexOf(searchChar, start);
        }
        if (!Character.isValidCodePoint(searchChar)) {
            return INDEX_NOT_FOUND;
        }
        final int sz = cs.length();
        start = Math.max(start, 0);
        if (searchChar < Character.MIN_SUPPLEMENTARY_CODE_POINT) {
            for (int i = start; i < sz; i++) {
                if (cs.charAt(i) == searchChar) {
                    return i;
                }
            }
            return INDEX_NOT_FOUND;
        }
        final char high = Character.highSurrogate(searchChar);
        final char low = Character.lowSurrogate(searchChar);
        for (int i = start; i < sz - 1; i++) {
            if (cs.charAt(i) == high && cs.charAt(i + 1) == low) {
                return i;
            }
        }
        return INDEX_NOT_FOUND;
    }

    /**
     * Searches a String, StringBuilder, or StringBuffer using its {@code indexOf} method.
     *
     * @param cs The sequence to search.
     * @param search The string to find.
     * @param from The first candidate index.
     * @return The first matching index, or -1 if there is no match.
     */
    private static int indexOfString(final CharSequence cs, final String search, final int from) {
        if (cs instanceof String) {
            return ((String) cs).indexOf(search, from);
        }
        if (cs instanceof StringBuilder) {
            return ((StringBuilder) cs).indexOf(search, from);
        }
        return ((StringBuffer) cs).indexOf(search, from);
    }

    /**
     * Finds the last occurrence of a search sequence at or before the start index.
     * <p>
     * For a non-negative start index, an empty search sequence matches at {@code Math.min(start, cs.length())}.
     * </p>
     *
     * @param cs         The sequence to search, may be {@code null}.
     * @param searchChar The sequence to find, may be {@code null}.
     * @param start      The start index, inclusive.
     * @return The last matching index, or {@code -1} if either sequence is {@code null}, the start index is negative, or no match is found.
     */
    static int lastIndexOf(final CharSequence cs, final CharSequence searchChar, int start) {
        if (searchChar == null || cs == null || start < 0) {
            return INDEX_NOT_FOUND;
        }
        if (cs == searchChar) {
            return 0;
        }
        final boolean supportsStringSearch = cs instanceof String || cs instanceof StringBuilder || cs instanceof StringBuffer;
        if (supportsStringSearch && searchChar instanceof String) {
            return lastIndexOfString(cs, (String) searchChar, start);
        }

        final int len1 = cs.length();
        final int len2 = searchChar.length();

        if (start > len1) {
            start = len1;
        }

        if (len2 > len1) {
            return INDEX_NOT_FOUND;
        }

        if (len2 == 0) {
            return start;
        }

        if (supportsStringSearch && len2 <= TO_STRING_LIMIT) {
            return lastIndexOfString(cs, searchChar.toString(), start);
        }

        final char char0 = searchChar.charAt(0);
        for (int i = Math.min(start, len1 - len2); i >= 0; i--) {
            if (cs.charAt(i) == char0 && matchesAfterPrefix(cs, searchChar, len2, i, 1)) {
                return i;
            }
        }
        return INDEX_NOT_FOUND;
    }

    /**
     * Finds the last occurrence of a Unicode code point in {@code cs} at or before the start index.
     * <p>
     * Indices count UTF-16 code units. Values from {@code 0} through {@code 0xFFFF} match a single {@code char}.
     * For a supplementary code point, the returned index is that of the high surrogate.
     * </p>
     *
     * @param cs         The sequence to search, must not be {@code null}.
     * @param searchChar The Unicode code point to find.
     * @param start      The start index, inclusive. A negative value returns {@code -1}.
     * @return The matching index, or {@code -1} if the code point is invalid or no match is found.
     * @see String#lastIndexOf(int, int)
     * @since 3.6 updated to behave more like {@link String}.
     */
    static int lastIndexOf(final CharSequence cs, final int searchChar, final int start) {
        if (cs instanceof String) {
            return ((String) cs).lastIndexOf(searchChar, start);
        }
        if (start < 0 || !Character.isValidCodePoint(searchChar)) {
            return INDEX_NOT_FOUND;
        }
        final int sz = cs.length();
        if (searchChar < Character.MIN_SUPPLEMENTARY_CODE_POINT) {
            for (int i = Math.min(start, sz - 1); i >= 0; --i) {
                if (cs.charAt(i) == searchChar) {
                    return i;
                }
            }
            return INDEX_NOT_FOUND;
        }
        final char high = Character.highSurrogate(searchChar);
        final char low = Character.lowSurrogate(searchChar);
        // The last possible high surrogate is at sz - 2.
        for (int i = Math.min(start, sz - 2); i >= 0; i--) {
            if (cs.charAt(i) == high && cs.charAt(i + 1) == low) {
                return i;
            }
        }
        return INDEX_NOT_FOUND;
    }

    /**
     * Searches a String, StringBuilder, or StringBuffer using its {@code lastIndexOf} method.
     *
     * @param cs The sequence to search.
     * @param search The string to find.
     * @param from The last candidate index.
     * @return The last matching index, or -1 if there is no match.
     */
    private static int lastIndexOfString(final CharSequence cs, final String search, final int from) {
        if (cs instanceof String) {
            return ((String) cs).lastIndexOf(search, from);
        }
        if (cs instanceof StringBuilder) {
            return ((StringBuilder) cs).lastIndexOf(search, from);
        }
        return ((StringBuffer) cs).lastIndexOf(search, from);
    }

    /**
     * Checks the rest of a candidate match from both ends after the prefix has matched.
     *
     * @param cs The sequence being searched.
     * @param search The sequence to find.
     * @param length The search sequence length.
     * @param start The candidate index.
     * @param prefixLength The number of characters already matched.
     * @return Whether the remaining characters match.
     */
    private static boolean matchesAfterPrefix(final CharSequence cs, final CharSequence search, final int length, final int start, final int prefixLength) {
        int i = prefixLength;
        int j = length - 1;
        for (; i < j; i++, j--) {
            if (cs.charAt(start + i) != search.charAt(i) || cs.charAt(start + j) != search.charAt(j)) {
                return false;
            }
        }
        return i != j || cs.charAt(start + i) == search.charAt(i);
    }

    /**
     * Tests if two string regions are equal.
     * <p>
     * As in {@link String#regionMatches(boolean, int, String, int, int)}, a negative length matches without comparing characters
     * if both start indices are non-negative and neither start index plus the length exceeds the corresponding sequence length.
     * </p>
     *
     * @param cs         The {@link CharSequence} to be processed.
     * @param ignoreCase whether or not to be case-insensitive.
     * @param thisStart  The index to start on the {@code cs} CharSequence.
     * @param substring  The {@link CharSequence} to be looked for.
     * @param start      The index to start on the {@code substring} CharSequence.
     * @param length     character length of the region.
     * @return whether the region matched.
     * @see String#regionMatches(boolean, int, String, int, int)
     */
    static boolean regionMatches(final CharSequence cs, final boolean ignoreCase, final int thisStart, final CharSequence substring, final int start,
            final int length) {
        // Green implementation of regionMatches.
        if (cs instanceof String && substring instanceof String) {
            return ((String) cs).regionMatches(ignoreCase, thisStart, (String) substring, start, length);
        }
        // Read both lengths before checking offsets to preserve null handling.
        final int srcLen = cs.length();
        final int otherLen = substring.length();
        // Subtract non-negative offsets to avoid overflow when checking the region ends.
        if (thisStart < 0 || start < 0 || length > srcLen - thisStart || length > otherLen - start) {
            return false;
        }
        final int end1 = thisStart + length;
        final int end2 = start + length;
        int index1 = thisStart;
        int index2 = start;
        while (index1 < end1 && index2 < end2) {
            final char c1 = cs.charAt(index1);
            final char c2 = substring.charAt(index2);
            if (c1 == c2) {
                index1++;
                index2++;
                continue;
            }
            if (!ignoreCase) {
                return false;
            }
            // The same case-insensitive check as String#regionMatches(boolean, int, String, int, int).
            if (!equalsIgnoreCase(c1, c2)) {
                // Only fold a supplementary code point split across a surrogate pair where String itself does, so
                // every CharSequence type gives the same result that String does on the running JDK (see field).
                if (!STRING_FOLDS_SUPPLEMENTARY_CASE || !Character.isSurrogate(c1) && !Character.isSurrogate(c2)) {
                    return false;
                }
                int cp1 = c1;
                if (Character.isHighSurrogate(c1) && index1 + 1 < end1) {
                    final char low = cs.charAt(index1 + 1);
                    if (Character.isLowSurrogate(low)) {
                        cp1 = Character.toCodePoint(c1, low);
                        index1++;
                    }
                } else if (Character.isLowSurrogate(c1) && index1 > thisStart) {
                    final char high = cs.charAt(index1 - 1);
                    if (Character.isHighSurrogate(high)) {
                        cp1 = Character.toCodePoint(high, c1);
                    }
                }
                int cp2 = c2;
                if (Character.isHighSurrogate(c2) && index2 + 1 < end2) {
                    final char low = substring.charAt(index2 + 1);
                    if (Character.isLowSurrogate(low)) {
                        cp2 = Character.toCodePoint(c2, low);
                        index2++;
                    }
                } else if (Character.isLowSurrogate(c2) && index2 > start) {
                    final char high = substring.charAt(index2 - 1);
                    if (Character.isHighSurrogate(high)) {
                        cp2 = Character.toCodePoint(high, c2);
                    }
                }
                if (!equalsIgnoreCase(cp1, cp2)) {
                    return false;
                }
            }
            index1++;
            index2++;
        }
        return true;
    }

    /**
     * Returns the subsequence of {@code cs} from {@code start} to the end of the sequence.
     * <p>
     * This is the {@link CharSequence} equivalent of {@link String#substring(int)}.
     * If {@code start == cs.length()}, the result is an empty sequence.
     * </p>
     *
     * @param cs    The source sequence, may be {@code null}.
     * @param start The start index, inclusive.
     * @return The subsequence, or {@code null} if {@code cs} is {@code null}, regardless of {@code start}.
     * @throws IndexOutOfBoundsException if {@code cs} is non-null and {@code start} is negative or greater than {@code cs.length()}.
     */
    public static CharSequence subSequence(final CharSequence cs, final int start) {
        return cs == null ? null : cs.subSequence(start, cs.length());
    }

    /**
     * Converts a character sequence to a {@code char} array.
     *
     * @param source The sequence to convert, may be {@code null}.
     * @return The characters of the sequence, or an empty array if {@code source} is {@code null} or empty.
     * @since 3.11
     */
    public static char[] toCharArray(final CharSequence source) {
        // See CharSequenceUtilsBenchmark
        final int len = StringUtils.length(source);
        if (len == 0) {
            return ArrayUtils.EMPTY_CHAR_ARRAY;
        }
        if (source instanceof String) {
            return ((String) source).toCharArray();
        }
        final char[] array = new char[len];
        if (source instanceof StringBuilder) {
            ((StringBuilder) source).getChars(0, len, array, 0);
        } else if (source instanceof StringBuffer) {
            ((StringBuffer) source).getChars(0, len, array, 0);
        } else {
            for (int i = 0; i < len; i++) {
                array[i] = source.charAt(i);
            }
        }
        return array;
    }

    /**
     * {@link CharSequenceUtils} instances should NOT be constructed in
     * standard programming.
     *
     * <p>
     * This constructor is public to permit tools that require a JavaBean
     * instance to operate.
     * </p>
     *
     * @deprecated TODO Make private in 4.0.
     */
    @Deprecated
    public CharSequenceUtils() {
        // empty
    }
}
