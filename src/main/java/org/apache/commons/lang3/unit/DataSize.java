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

import java.io.Serializable;
import java.util.Objects;
import java.util.regex.Matcher;
import java.util.regex.Pattern;

/**
 * An immutable data size measured in bytes.
 *
 * <p>
 * A data size stores a signed {@code long} byte count. Equality, ordering, and hashing depend only on the byte count, regardless of the unit used to create
 * the instance. This class is thread-safe.
 * </p>
 *
 * <p>
 * Negative values allow this type to represent changes and differences, such as changes in storage usage or adjustments to a byte counter. For example,
 * when storage usage falls from 5 MiB to 3 MiB, the new size minus the old size is -2 MiB. Keeping the sign distinguishes a decrease from an increase.
 * Applications that require an absolute, non-negative size can use {@link #isNegative()} to validate values.
 * </p>
 *
 * <p>
 * Decimal units use powers of 1000, while binary units use powers of 1024. For example, one {@link DataUnit#KILOBYTES kilobyte} is 1000 bytes and one
 * {@link DataUnit#KIBIBYTES kibibyte} is 1024 bytes. Factory methods throw {@link ArithmeticException} if the byte count overflows a {@code long}. Conversions
 * to larger units truncate toward zero.
 * </p>
 *
 * <pre>{@code
 * DataSize.of(2, DataUnit.KILOBYTES).toBytes()   // 2000
 * DataSize.of(2, DataUnit.KIBIBYTES).toBytes()   // 2048
 * DataSize.ofBytes(2048).to(DataUnit.KIBIBYTES)  // 2
 * DataSize.ofBytes(-1500).to(DataUnit.KILOBYTES) // -1
 * }</pre>
 *
 * @since 3.23.0
 * @see DataUnit
 */
public final class DataSize implements Comparable<DataSize>, Serializable {

    /**
     * A size of zero bytes.
     */
    public static final DataSize ZERO = new DataSize(0);

    private static final long serialVersionUID = 1L;

    /**
     * A signed decimal integer with at most 19 significant digits, optionally followed by a space and a unit name or symbol.
     * The longest supported unit names contain nine letters. Leading zeros are matched possessively to avoid backtracking through them.
     */
    private static final Pattern PARSE_PATTERN = Pattern.compile("([+-]?(?:0++|0*+[1-9][0-9]{0,18}))(?: ?([a-zA-Z]{1,9}))?");

    /**
     * Creates a data size from an amount in the specified unit.
     *
     * <p>
     * Negative amounts can represent decreases in data usage. For example, {@code of(-2, DataUnit.MEBIBYTES)} can represent a reduction of 2 MiB.
     * </p>
     *
     * @param amount The amount, positive, zero, or negative.
     * @param unit The unit of the amount, not null.
     * @return The data size, not null.
     * @throws ArithmeticException if the byte count overflows a {@code long}.
     * @throws NullPointerException if {@code unit} is null.
     */
    public static DataSize of(final long amount, final DataUnit unit) {
        return ofBytes(Math.multiplyExact(amount, Objects.requireNonNull(unit, "unit").getBytes()));
    }

    /**
     * Creates a data size from a byte count.
     *
     * <p>
     * Negative byte counts preserve the direction of size differences. For example, {@code ofBytes(-512)} can represent 512 fewer bytes used after an update.
     * </p>
     *
     * @param bytes The byte count, positive, zero, or negative.
     * @return The data size, not null.
     */
    public static DataSize ofBytes(final long bytes) {
        return bytes == 0 ? ZERO : new DataSize(bytes);
    }

    /**
     * Parses a data size from a signed decimal integer and an optional unit.
     *
     * <p>
     * The amount consists of one or more ASCII digits, optionally preceded by {@code +} or {@code -}. Any number of leading zeros is accepted. At most
     * 19 significant digits are allowed, excluding leading zeros, and the amount must fit in a {@code long}. The unit contains one to nine ASCII letters
     * and must match a {@link DataUnit} constant name or {@linkplain DataUnit#getSymbol() symbol} case-sensitively. It may be separated from the amount by
     * a single ASCII space ({@code U+0020}). An omitted unit means bytes. No other whitespace, fractions, exponents, or grouping separators are accepted.
     * </p>
     *
     * <p>
     * Decimal and binary units retain their distinct meanings: {@code kB} denotes 1000 bytes and {@code KiB} denotes 1024 bytes.
     * </p>
     *
     * <p>
     * Negative amounts allow textual changes in data usage to be parsed directly. For example, {@code "-2 MiB"} can represent a reduction of 2 MiB in storage
     * usage. The sign is preserved in the resulting byte count, and {@link #isNegative()} can be used when an application requires a non-negative size.
     * </p>
     *
     * <pre>{@code
     * DataSize.parse("42").toBytes()            // 42
     * DataSize.parse("42 BYTES").toBytes()      // 42
     * DataSize.parse("2kB").toBytes()           // 2000
     * DataSize.parse("2 KILOBYTES").toBytes()   // 2000
     * DataSize.parse("2KiB").toBytes()          // 2048
     * DataSize.parse("2 KIBIBYTES").toBytes()   // 2048
     * DataSize.parse("+3 MB").toBytes()         // 3000000
     * DataSize.parse("-2 MEBIBYTES").toBytes()  // -2097152
     * DataSize.parse("00042").toBytes()         // 42
     * DataSize.parse("+0002 kB").toBytes()      // 2000
     * DataSize.parse("-0002 KIBIBYTES").toBytes() // -2048
     * }</pre>
     *
     * @param text The text to parse, not null.
     * @return The data size, not null.
     * @throws NullPointerException if {@code text} is null.
     * @throws IllegalArgumentException if the syntax is invalid, including more than 19 significant digits, or the unit is unknown.
     * @throws NumberFormatException if the amount has at most 19 significant digits but is outside the range of a {@code long}.
     * @throws ArithmeticException if the byte count overflows a {@code long}.
     */
    public static DataSize parse(final CharSequence text) {
        final String input = Objects.requireNonNull(text, "text").toString();
        final Matcher matcher = PARSE_PATTERN.matcher(input);
        if (!matcher.matches()) {
            throw new IllegalArgumentException("Invalid data size: " + input);
        }
        final long amount = Long.parseLong(matcher.group(1));
        final String suffix = matcher.group(2);
        if (suffix == null) {
            return ofBytes(amount);
        }
        for (final DataUnit unit : DataUnit.values()) {
            if (suffix.equals(unit.name()) || suffix.equals(unit.getSymbol())) {
                return of(amount, unit);
            }
        }
        throw new IllegalArgumentException("Unknown data unit: " + suffix);
    }

    /**
     * The byte count.
     */
    private final long bytes;

    /**
     * Constructs a data size.
     *
     * @param bytes The byte count.
     */
    private DataSize(final long bytes) {
        this.bytes = bytes;
    }

    /**
     * Compares this data size with another by byte count.
     *
     * @param other The other data size, not null.
     * @return A negative integer, zero, or a positive integer if this size is less than, equal to, or greater than the other size.
     * @throws NullPointerException if {@code other} is null.
     */
    @Override
    public int compareTo(final DataSize other) {
        return Long.compare(bytes, Objects.requireNonNull(other, "other").bytes);
    }

    /**
     * Tests whether another object is a data size with the same byte count.
     *
     * @param obj The object to compare with, may be null.
     * @return Whether the object is an equal data size.
     */
    @Override
    public boolean equals(final Object obj) {
        return this == obj || obj instanceof DataSize && bytes == ((DataSize) obj).bytes;
    }

    /**
     * Computes a hash code from the byte count.
     *
     * @return The hash code.
     */
    @Override
    public int hashCode() {
        return Long.hashCode(bytes);
    }

    /**
     * Tests whether this data size is negative.
     *
     * <p>
     * When this value represents a change calculated as the new size minus the old size, a negative value indicates a decrease.
     * </p>
     *
     * @return Whether the byte count is less than zero.
     */
    public boolean isNegative() {
        return bytes < 0;
    }

    /**
     * Tests whether this data size is zero.
     *
     * @return Whether the byte count is zero.
     */
    public boolean isZero() {
        return bytes == 0;
    }

    /**
     * Converts this data size to a whole number of the specified unit.
     *
     * <p>
     * Any fractional part is discarded by truncating toward zero. For example, 1500 bytes converts to 1 kilobyte, and -1500 bytes converts to -1 kilobyte.
     * A negative difference smaller in magnitude than one target unit converts to zero; use {@link #isNegative()} to test the sign of the original value.
     * </p>
     *
     * @param unit The target unit, not null.
     * @return The number of whole units.
     * @throws NullPointerException if {@code unit} is null.
     */
    public long to(final DataUnit unit) {
        return bytes / Objects.requireNonNull(unit, "unit").getBytes();
    }

    /**
     * Gets the signed byte count.
     *
     * @return The byte count, positive, zero, or negative.
     */
    public long toBytes() {
        return bytes;
    }

    /**
     * Formats this data size as its decimal byte count followed by {@code B}.
     *
     * <p>
     * The result is exact and independent of the locale and the unit used to create this instance. For example, one kibibyte is formatted as {@code 1024B}.
     * Negative values retain their minus sign, allowing signed changes to be formatted and parsed again with {@link #parse(CharSequence)}.
     * </p>
     *
     * @return The byte count followed by {@code B}.
     */
    @Override
    public String toString() {
        return bytes + DataUnit.BYTES.getSymbol();
    }
}
