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

/**
 * Units of data size with distinct decimal and binary prefixes.
 *
 * <p>
 * Decimal prefixes denote powers of 1000, and binary prefixes denote powers of 1024. The symbols distinguish these units, for example {@code kB} for a
 * kilobyte and {@code KiB} for a kibibyte. All units are whole multiples of a byte. The supported prefixes extend through exa and exbi, whose byte counts
 * fit in a {@code long}.
 * </p>
 *
 * @since 3.23.0
 * @see DataSize
 */
public enum DataUnit {

    /**
     * Bytes ({@code B}).
     */
    BYTES(1, "B"),

    /**
     * Kilobytes ({@code kB}), each containing 10<sup>3</sup> bytes.
     */
    KILOBYTES(1_000L, "kB"),

    /**
     * Megabytes ({@code MB}), each containing 10<sup>6</sup> bytes.
     */
    MEGABYTES(1_000_000L, "MB"),

    /**
     * Gigabytes ({@code GB}), each containing 10<sup>9</sup> bytes.
     */
    GIGABYTES(1_000_000_000L, "GB"),

    /**
     * Terabytes ({@code TB}), each containing 10<sup>12</sup> bytes.
     */
    TERABYTES(1_000_000_000_000L, "TB"),

    /**
     * Petabytes ({@code PB}), each containing 10<sup>15</sup> bytes.
     */
    PETABYTES(1_000_000_000_000_000L, "PB"),

    /**
     * Exabytes ({@code EB}), each containing 10<sup>18</sup> bytes.
     */
    EXABYTES(1_000_000_000_000_000_000L, "EB"),

    /**
     * Kibibytes ({@code KiB}), each containing 2<sup>10</sup> bytes.
     */
    KIBIBYTES(1L << 10, "KiB"),

    /**
     * Mebibytes ({@code MiB}), each containing 2<sup>20</sup> bytes.
     */
    MEBIBYTES(1L << 20, "MiB"),

    /**
     * Gibibytes ({@code GiB}), each containing 2<sup>30</sup> bytes.
     */
    GIBIBYTES(1L << 30, "GiB"),

    /**
     * Tebibytes ({@code TiB}), each containing 2<sup>40</sup> bytes.
     */
    TEBIBYTES(1L << 40, "TiB"),

    /**
     * Pebibytes ({@code PiB}), each containing 2<sup>50</sup> bytes.
     */
    PEBIBYTES(1L << 50, "PiB"),

    /**
     * Exbibytes ({@code EiB}), each containing 2<sup>60</sup> bytes.
     */
    EXBIBYTES(1L << 60, "EiB");

    /**
     * The number of bytes in one unit.
     */
    private final long bytes;

    /**
     * The unit symbol.
     */
    private final String symbol;

    /**
     * Constructs a data unit.
     *
     * @param bytes The number of bytes in one unit.
     * @param symbol The unit symbol.
     */
    DataUnit(final long bytes, final String symbol) {
        this.bytes = bytes;
        this.symbol = symbol;
    }

    /**
     * Gets the number of bytes in one unit.
     *
     * @return The number of bytes in one unit.
     */
    public long getBytes() {
        return bytes;
    }

    /**
     * Gets the unit symbol.
     *
     * @return The unit symbol, for example {@code kB} or {@code KiB}.
     */
    public String getSymbol() {
        return symbol;
    }
}
