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

package org.apache.commons.lang3.unit;

import static org.apache.commons.lang3.LangAssertions.assertNullPointerException;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertThrowsExactly;

import java.math.BigInteger;
import java.nio.CharBuffer;
import java.util.Locale;
import java.util.Random;
import java.util.stream.LongStream;
import java.util.stream.Stream;

import org.apache.commons.lang3.AbstractLangTest;
import org.apache.commons.lang3.SerializationUtils;
import org.apache.commons.lang3.StringUtils;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.EnumSource;
import org.junit.jupiter.params.provider.EnumSource.Mode;
import org.junit.jupiter.params.provider.MethodSource;
import org.junit.jupiter.params.provider.ValueSource;
import org.junitpioneer.jupiter.DefaultLocale;
import org.junitpioneer.jupiter.WritesDefaultLocale;

/**
 * Tests {@link DataSize}.
 */
class DataSizeTest extends AbstractLangTest {

    /**
     * Checks factory results and overflow against arbitrary-precision multiplication.
     *
     * @param amount The amount in the specified unit.
     * @param unit The unit of the amount.
     */
    private static void assertOfMatchesBigInteger(final long amount, final DataUnit unit) {
        final BigInteger expected = BigInteger.valueOf(amount).multiply(BigInteger.valueOf(unit.getBytes()));
        final String message = amount + " " + unit;
        if (expected.compareTo(BigInteger.valueOf(Long.MIN_VALUE)) < 0 || expected.compareTo(BigInteger.valueOf(Long.MAX_VALUE)) > 0) {
            assertThrows(ArithmeticException.class, () -> DataSize.of(amount, unit), message);
        } else {
            final DataSize size = DataSize.of(amount, unit);
            assertEquals(expected.longValueExact(), size.toBytes(), message);
            assertEquals(amount, size.to(unit), message);
        }
    }

    /**
     * Supplies values around every representable positive power of two and both long limits.
     *
     * @return The distinct boundary byte counts in ascending order.
     */
    private static LongStream boundaryByteCounts() {
        final LongStream limits = LongStream.of(Long.MIN_VALUE, Long.MIN_VALUE + 1, Long.MIN_VALUE + 2, Long.MAX_VALUE - 2, Long.MAX_VALUE - 1, Long.MAX_VALUE);
        final LongStream powersOfTwo = LongStream.rangeClosed(0, 62).flatMap(exponent -> {
            final long power = 1L << exponent;
            return LongStream.of(-power - 1, -power, -power + 1, power - 1, power, power + 1);
        });
        return LongStream.concat(limits, powersOfTwo).distinct().sorted();
    }

    /**
     * Supplies non-String character sequences containing a data size.
     *
     * @return The character sequences.
     */
    private static Stream<CharSequence> parseCharSequences() {
        return Stream.of(new StringBuilder("2 KiB"), new StringBuffer("2 KiB"), CharBuffer.wrap("2 KiB"));
    }

    @ParameterizedTest
    @ValueSource(longs = {Long.MIN_VALUE, Long.MIN_VALUE + 1, -(1L << 53) - 1, -(1L << 53), (1L << 53) - 1, 1L << 53,
        Long.MAX_VALUE - 2, Long.MAX_VALUE - 1})
    void testAdjacentPrecisionBoundaries(final long bytes) {
        final DataSize lower = DataSize.ofBytes(bytes);
        final DataSize upper = DataSize.ofBytes(bytes + 1);
        assertNotEquals(lower, upper);
        assertNotEquals(upper, lower);
        assertEquals(-1, Integer.signum(lower.compareTo(upper)));
        assertEquals(1, Integer.signum(upper.compareTo(lower)));
    }

    @ParameterizedTest
    @CsvSource({
        "-9223372036854775808, 9223372036854775807, -1",
        "9223372036854775807, -9223372036854775808, 1",
        "-9223372036854775808, -9223372036854775808, 0",
        "9223372036854775807, 9223372036854775807, 0",
        "-1, 0, -1",
        "0, 1, -1",
        "1, 0, 1",
        "0, -1, 1",
        "0, 0, 0"
    })
    void testCompareTo(final long first, final long second, final int expected) {
        assertEquals(expected, Integer.signum(DataSize.ofBytes(first).compareTo(DataSize.ofBytes(second))));
    }

    @Test
    void testCompareToNull() {
        assertNullPointerException(() -> DataSize.ZERO.compareTo(null));
    }

    @Test
    void testDecimalAndBinaryUnits() {
        assertEquals(1000, DataSize.of(1, DataUnit.KILOBYTES).toBytes());
        assertEquals(1024, DataSize.of(1, DataUnit.KIBIBYTES).toBytes());
        assertNotEquals(DataSize.of(1, DataUnit.KILOBYTES), DataSize.of(1, DataUnit.KIBIBYTES));
        assertEquals(0, DataSize.of(1, DataUnit.KILOBYTES).to(DataUnit.KIBIBYTES));
        assertEquals(1, DataSize.of(1, DataUnit.KIBIBYTES).to(DataUnit.KILOBYTES));
    }

    @Test
    void testEqualsAndHashCode() {
        final DataSize size = DataSize.of(1, DataUnit.KIBIBYTES);
        final DataSize equal = DataSize.ofBytes(1024);
        assertEquals(size, size);
        assertEquals(size, equal);
        assertEquals(equal, size);
        assertEquals(size.hashCode(), equal.hashCode());
        assertEquals(0, size.compareTo(equal));
        assertEquals(DataSize.of(128, DataUnit.KIBIBYTES), DataSize.ofBytes(131072));
        assertNotEquals(size, DataSize.of(1, DataUnit.KILOBYTES));
        assertNotEquals(size, DataSize.ofBytes(-1024));
        assertNotEquals(size, DataSize.ofBytes((1L << 32) + 1024));
        assertNotEquals(size, null);
        assertNotEquals(size, "1024B");
        assertNotEquals(DataSize.ofBytes(Long.MIN_VALUE), DataSize.ofBytes(Long.MAX_VALUE));
    }

    @ParameterizedTest
    @MethodSource("boundaryByteCounts")
    void testIsNegativeAndIsZero(final long bytes) {
        final DataSize size = DataSize.ofBytes(bytes);
        assertEquals(bytes < 0, size.isNegative());
        assertEquals(bytes == 0, size.isZero());
    }

    @ParameterizedTest
    @EnumSource(DataUnit.class)
    void testOf(final DataUnit unit) {
        final BigInteger factor = BigInteger.valueOf(unit.getBytes());
        for (final long amount : new long[] {-7, -1, 0, 1, 7}) {
            final DataSize size = DataSize.of(amount, unit);
            assertEquals(factor.multiply(BigInteger.valueOf(amount)).longValueExact(), size.toBytes());
            assertEquals(amount, size.to(unit));
        }
    }

    @ParameterizedTest
    @EnumSource(value = DataUnit.class, names = "BYTES", mode = Mode.EXCLUDE)
    void testOfBoundaries(final DataUnit unit) {
        final BigInteger factor = BigInteger.valueOf(unit.getBytes());
        final long minimum = BigInteger.valueOf(Long.MIN_VALUE).divide(factor).longValueExact();
        final long maximum = BigInteger.valueOf(Long.MAX_VALUE).divide(factor).longValueExact();
        assertEquals(BigInteger.valueOf(minimum).multiply(factor).longValueExact(), DataSize.of(minimum, unit).toBytes());
        assertEquals(BigInteger.valueOf(maximum).multiply(factor).longValueExact(), DataSize.of(maximum, unit).toBytes());
        assertThrows(ArithmeticException.class, () -> DataSize.of(minimum - 1, unit));
        assertThrows(ArithmeticException.class, () -> DataSize.of(maximum + 1, unit));
        assertThrows(ArithmeticException.class, () -> DataSize.of(Long.MIN_VALUE, unit));
        assertThrows(ArithmeticException.class, () -> DataSize.of(Long.MAX_VALUE, unit));
    }

    @ParameterizedTest
    @MethodSource("boundaryByteCounts")
    void testOfBytes(final long bytes) {
        assertEquals(bytes, DataSize.ofBytes(bytes).toBytes());
        assertEquals(bytes, DataSize.of(bytes, DataUnit.BYTES).toBytes());
    }

    @ParameterizedTest
    @ValueSource(longs = {Long.MIN_VALUE, -1, 0, 1, Long.MAX_VALUE})
    void testOfNullUnit(final long amount) {
        assertNullPointerException(() -> DataSize.of(amount, null));
    }

    @ParameterizedTest
    @ValueSource(strings = {"9223372036854775808", "+9223372036854775808", "-9223372036854775809",
        "0009223372036854775808", "+0009223372036854775808", "-0009223372036854775809"})
    void testParseAmountOverflow(final String amount) {
        assertThrows(NumberFormatException.class, () -> DataSize.parse(amount));
        for (final DataUnit unit : DataUnit.values()) {
            assertThrows(NumberFormatException.class, () -> DataSize.parse(amount + unit.getSymbol()));
            assertThrows(NumberFormatException.class, () -> DataSize.parse(amount + " " + unit.name()));
        }
    }

    @ParameterizedTest
    @EnumSource(value = DataUnit.class, names = "BYTES", mode = Mode.EXCLUDE)
    void testParseBoundaries(final DataUnit unit) {
        final BigInteger factor = BigInteger.valueOf(unit.getBytes());
        final long minimum = BigInteger.valueOf(Long.MIN_VALUE).divide(factor).longValueExact();
        final long maximum = BigInteger.valueOf(Long.MAX_VALUE).divide(factor).longValueExact();
        for (final String suffix : new String[] {unit.name(), " " + unit.name(), unit.getSymbol(), " " + unit.getSymbol()}) {
            assertEquals(BigInteger.valueOf(minimum).multiply(factor).longValueExact(), DataSize.parse(minimum + suffix).toBytes(), suffix);
            assertEquals(BigInteger.valueOf(maximum).multiply(factor).longValueExact(), DataSize.parse(maximum + suffix).toBytes(), suffix);
            assertThrows(ArithmeticException.class, () -> DataSize.parse(minimum - 1 + suffix), suffix);
            assertThrows(ArithmeticException.class, () -> DataSize.parse(maximum + 1 + suffix), suffix);
        }
    }

    @ParameterizedTest
    @MethodSource("boundaryByteCounts")
    void testParseBytes(final long bytes) {
        for (final String suffix : new String[] {"", "B", " B", "BYTES", " BYTES"}) {
            assertEquals(bytes, DataSize.parse(bytes + suffix).toBytes());
            if (bytes >= 0) {
                assertEquals(bytes, DataSize.parse("+" + bytes + suffix).toBytes());
            }
        }
    }

    @ParameterizedTest
    @CsvSource({"2 KiB, 2048", "-2 MB, -2000000"})
    void testParseCharBuffer(final String text, final long expected) {
        final CharBuffer buffer = CharBuffer.wrap("[" + text + "]", 1, text.length() + 1).asReadOnlyBuffer();
        buffer.mark();
        assertEquals(expected, DataSize.parse(buffer).toBytes());
        assertEquals(1, buffer.position());
        assertEquals(text.length() + 1, buffer.limit());
        assertSame(buffer, buffer.reset());
    }

    @ParameterizedTest
    @ValueSource(strings = {"", "2 KB"})
    void testParseCharBufferInvalid(final String text) {
        final CharBuffer buffer = CharBuffer.wrap("[" + text + "]", 1, text.length() + 1).asReadOnlyBuffer();
        buffer.mark();
        assertThrows(IllegalArgumentException.class, () -> DataSize.parse(buffer));
        assertEquals(1, buffer.position());
        assertEquals(text.length() + 1, buffer.limit());
        assertSame(buffer, buffer.reset());
    }

    @ParameterizedTest
    @MethodSource("parseCharSequences")
    void testParseCharSequence(final CharSequence text) {
        assertEquals(2048, DataSize.parse(text).toBytes());
    }

    @ParameterizedTest
    @CsvSource({
        "42, 42",
        "42B, 42",
        "42 BYTES, 42",
        "2kB, 2000",
        "2 KILOBYTES, 2000",
        "2KiB, 2048",
        "2 KIBIBYTES, 2048",
        "+3 MB, 3000000",
        "-2 MEBIBYTES, -2097152",
        "00042, 42",
        "+00042, 42",
        "-00042, -42",
        "00042B, 42",
        "+0002 kB, 2000",
        "-0002 KIBIBYTES, -2048"
    })
    void testParseExamples(final String text, final long expected) {
        assertEquals(expected, DataSize.parse(text).toBytes());
    }

    @ParameterizedTest
    @EnumSource(DataUnit.class)
    @DefaultLocale("tr")
    void testParseIndependentOfLocale(final DataUnit unit) {
        assertEquals(unit.getBytes(), DataSize.parse("1 " + unit.name()).toBytes());
        assertEquals(unit.getBytes(), DataSize.parse("1 " + unit.getSymbol()).toBytes());
        assertThrows(IllegalArgumentException.class, () -> DataSize.parse("1 " + unit.name().toLowerCase(Locale.ROOT)));
        assertThrows(IllegalArgumentException.class, () -> DataSize.parse("1 " + unit.getSymbol().toLowerCase(Locale.ROOT)));
    }

    @ParameterizedTest
    @ValueSource(strings = {"", " ", "B", "BYTES", "+", "-", "+B", "- B", " 1B", "1B ", "1 ", "1  B", "1\tB", "1\nB", "1\rB", "1B\n",
        "1\u00a0B", "1\u2003B", "1\u0000B", "1 2B", "+ 1B", "1 KILO BYTES", "1 K i B", "1.5MB", ".5MB", "1e3B", "1E3B", "1,000B", "1_000B",
        "0x10B", "--1B", "++1B", "+-1B", "1B2", "1B!", "1B 2B", "1ZB", "1BYTE", "1bytes", "1kilobytes", "1b", "1KB", "1kb", "1Kib", "1kIB",
        "\u0661B", "\uff11B", "\u22121B", "\uff0b1B", "1K\u0130B", "1\u0085B", "1B\u2028", "1B\r\n", "0XB", "0 bytes", "-0KB", "+0 ZB", "1NOTAUNITX"})
    void testParseInvalid(final String text) {
        assertThrows(IllegalArgumentException.class, () -> DataSize.parse(text));
    }

    @ParameterizedTest
    @ValueSource(longs = {Long.MIN_VALUE, -1, 0, 1, Long.MAX_VALUE})
    void testParseLeadingZeros(final long bytes) {
        final String magnitude = StringUtils.repeat('0', 32) + BigInteger.valueOf(bytes).abs();
        final String amount = (bytes < 0 ? "-" : "") + magnitude;
        for (final String suffix : new String[] {"", "B", " B", "BYTES", " BYTES"}) {
            assertEquals(bytes, DataSize.parse(amount + suffix).toBytes());
            if (bytes >= 0) {
                assertEquals(bytes, DataSize.parse("+" + amount + suffix).toBytes());
            }
        }
    }

    @Test
    void testParseNull() {
        assertNullPointerException(() -> DataSize.parse(null));
    }

    @ParameterizedTest
    @ValueSource(ints = {20, 21, 1000})
    void testParseTooManySignificantDigits(final int digits) {
        final String magnitude = "1" + StringUtils.repeat('0', digits - 1);
        for (final String padding : new String[] {"", StringUtils.repeat('0', 32)}) {
            for (final String sign : new String[] {"", "+", "-"}) {
                for (final String suffix : new String[] {"", "B", " B", "BYTES", " BYTES", "KiB", " KIBIBYTES"}) {
                    final String text = sign + padding + magnitude + suffix;
                    assertThrowsExactly(IllegalArgumentException.class, () -> DataSize.parse(text), text);
                }
            }
        }
    }

    @ParameterizedTest
    @ValueSource(ints = {10, 11, 1000})
    void testParseTooManyUnitLetters(final int letters) {
        final String unit = "KILOBYTES" + StringUtils.repeat('X', letters - 9);
        for (final String amount : new String[] {"0", "1", "+1", "-1"}) {
            for (final String separator : new String[] {"", " "}) {
                final String text = amount + separator + unit;
                assertThrowsExactly(IllegalArgumentException.class, () -> DataSize.parse(text), text);
            }
        }
    }

    @ParameterizedTest
    @MethodSource("boundaryByteCounts")
    void testParseToString(final long bytes) {
        final DataSize size = DataSize.ofBytes(bytes);
        assertEquals(size, DataSize.parse(size.toString()));
    }

    @ParameterizedTest
    @EnumSource(DataUnit.class)
    void testParseUnits(final DataUnit unit) {
        for (final String suffix : new String[] {unit.name(), " " + unit.name(), unit.getSymbol(), " " + unit.getSymbol()}) {
            for (final long amount : new long[] {-7, -1, 0, 1, 7}) {
                final long expected = BigInteger.valueOf(amount).multiply(BigInteger.valueOf(unit.getBytes())).longValueExact();
                assertEquals(expected, DataSize.parse(amount + suffix).toBytes(), amount + suffix);
                if (amount >= 0) {
                    assertEquals(expected, DataSize.parse("+" + amount + suffix).toBytes(), "+" + amount + suffix);
                }
            }
        }
    }

    @ParameterizedTest
    @ValueSource(strings = {"0", "+0", "-0", "000", "+000", "-000", "00000000000000000000", "+00000000000000000000", "-00000000000000000000"})
    void testParseZero(final String amount) {
        assertSame(DataSize.ZERO, DataSize.parse(amount));
        for (final DataUnit unit : DataUnit.values()) {
            for (final String suffix : new String[] {unit.name(), " " + unit.name(), unit.getSymbol(), " " + unit.getSymbol()}) {
                assertSame(DataSize.ZERO, DataSize.parse(amount + suffix), amount + suffix);
            }
        }
    }

    @ParameterizedTest
    @EnumSource(DataUnit.class)
    void testPrecisionBoundaries(final DataUnit unit) {
        final BigInteger factor = BigInteger.valueOf(unit.getBytes());
        for (final long bytes : boundaryByteCounts().toArray()) {
            assertOfMatchesBigInteger(bytes, unit);
            final long expected = BigInteger.valueOf(bytes).divide(factor).longValueExact();
            assertEquals(expected, DataSize.ofBytes(bytes).to(unit), () -> bytes + " bytes to " + unit);
        }
    }

    @ParameterizedTest
    @EnumSource(DataUnit.class)
    void testSamplesAgainstBigInteger(final DataUnit unit) {
        // A fixed seed makes failures reproducible and gives every unit the same full-width samples.
        final Random random = new Random(0xDA7A51E);
        final BigInteger factor = BigInteger.valueOf(unit.getBytes());
        for (int i = 0; i < 256; i++) {
            final long bytes = random.nextLong();
            final long expected = BigInteger.valueOf(bytes).divide(factor).longValueExact();
            assertEquals(expected, DataSize.ofBytes(bytes).to(unit), () -> bytes + " bytes to " + unit);
            assertOfMatchesBigInteger(bytes, unit);
            // Scale the sample into the representable range so large units also exercise successful construction.
            assertOfMatchesBigInteger(expected, unit);
        }
    }

    @ParameterizedTest
    @MethodSource("boundaryByteCounts")
    void testSerialization(final long bytes) {
        final DataSize size = DataSize.ofBytes(bytes);
        final DataSize copy = SerializationUtils.roundtrip(size);
        assertEquals(size, copy);
        assertEquals(size.hashCode(), copy.hashCode());
        assertEquals(0, size.compareTo(copy));
        assertEquals(bytes, copy.toBytes());
    }

    @ParameterizedTest
    @EnumSource(DataUnit.class)
    void testTo(final DataUnit unit) {
        final long factor = unit.getBytes();
        for (final long bytes : new long[] {Long.MIN_VALUE, -factor - 1, -factor, -factor + 1, -1, 0, 1, factor - 1, factor, factor + 1, Long.MAX_VALUE}) {
            final long expected = BigInteger.valueOf(bytes).divide(BigInteger.valueOf(factor)).longValueExact();
            assertEquals(expected, DataSize.ofBytes(bytes).to(unit), () -> bytes + " bytes to " + unit);
        }
    }

    @ParameterizedTest
    @EnumSource(DataUnit.class)
    void testToBetweenUnits(final DataUnit source) {
        for (final DataUnit target : DataUnit.values()) {
            for (final long amount : new long[] {-7, -1, 0, 1, 7}) {
                final long expected = BigInteger.valueOf(amount).multiply(BigInteger.valueOf(source.getBytes()))
                    .divide(BigInteger.valueOf(target.getBytes())).longValueExact();
                assertEquals(expected, DataSize.of(amount, source).to(target), () -> amount + " " + source + " to " + target);
            }
        }
    }

    @Test
    void testToNullUnit() {
        assertNullPointerException(() -> DataSize.ZERO.to(null));
        assertNullPointerException(() -> DataSize.ofBytes(1).to(null));
    }

    @ParameterizedTest
    @CsvSource({
        "-9223372036854775808, -9223372036854775808B",
        "-1024, -1024B",
        "0, 0B",
        "1024, 1024B",
        "9223372036854775807, 9223372036854775807B"
    })
    void testToString(final long bytes, final String expected) {
        assertEquals(expected, DataSize.ofBytes(bytes).toString());
    }

    @Test
    @WritesDefaultLocale
    void testToStringIndependentOfLocale() {
        final Locale defaultLocale = Locale.getDefault();
        final Locale displayLocale = Locale.getDefault(Locale.Category.DISPLAY);
        final Locale formatLocale = Locale.getDefault(Locale.Category.FORMAT);
        try {
            Locale.setDefault(Locale.forLanguageTag("ar-EG"));
            for (final long bytes : boundaryByteCounts().toArray()) {
                assertEquals(BigInteger.valueOf(bytes).toString() + "B", DataSize.ofBytes(bytes).toString());
            }
            assertEquals("1000000B", DataSize.of(1, DataUnit.MEGABYTES).toString());
            assertEquals("1048576B", DataSize.of(1, DataUnit.MEBIBYTES).toString());
        } finally {
            // Restore the category-specific defaults after the general default, which resets both categories.
            Locale.setDefault(defaultLocale);
            Locale.setDefault(Locale.Category.DISPLAY, displayLocale);
            Locale.setDefault(Locale.Category.FORMAT, formatLocale);
        }
    }

    @Test
    void testToStringIndependentOfUnit() {
        assertEquals("1000B", DataSize.of(1, DataUnit.KILOBYTES).toString());
        assertEquals("1024B", DataSize.of(1, DataUnit.KIBIBYTES).toString());
        assertEquals("1000000B", DataSize.of(1000, DataUnit.KILOBYTES).toString());
        assertEquals("1000000B", DataSize.of(1, DataUnit.MEGABYTES).toString());
    }

    @ParameterizedTest
    @EnumSource(DataUnit.class)
    void testZero(final DataUnit unit) {
        assertEquals(0, DataSize.ZERO.toBytes());
        assertEquals(0, DataSize.ZERO.to(unit));
        assertSame(DataSize.ZERO, DataSize.of(0, unit));
        assertSame(DataSize.ZERO, DataSize.ofBytes(0));
    }
}
