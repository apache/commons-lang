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

/**
 * An immutable data size measured in bytes.
 *
 * <p>
 * A data size stores a signed {@code long} byte count. Negative values can represent differences between sizes. Equality, ordering, and hashing depend only on
 * the byte count, regardless of the unit used to create the instance. This class is thread-safe.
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
     * Creates a data size from an amount in the specified unit.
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
     * @param bytes The byte count, positive, zero, or negative.
     * @return The data size, not null.
     */
    public static DataSize ofBytes(final long bytes) {
        return bytes == 0 ? ZERO : new DataSize(bytes);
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
     * Gets the byte count.
     *
     * @return The byte count.
     */
    public long toBytes() {
        return bytes;
    }

    /**
     * Formats this data size as its decimal byte count followed by {@code B}.
     *
     * <p>
     * The result is exact and independent of the locale and the unit used to create this instance. For example, one kibibyte is formatted as {@code 1024B}.
     * </p>
     *
     * @return The byte count followed by {@code B}.
     */
    @Override
    public String toString() {
        return bytes + DataUnit.BYTES.getSymbol();
    }
}
