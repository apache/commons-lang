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

import java.util.UUID;

/**
 * Static methods to convert a type into another, with endianness and bit ordering awareness.
 *
 * <p>
 * The methods names follow a naming rule:
 * </p>
 * <pre>{@code
 * <source type>[source endianness][source bit ordering]To<destination type>[destination endianness][destination bit ordering]
 * }</pre>
 * <p>
 * Source/destination type fields is one of the following:
 * </p>
 * <ul>
 * <li>binary: an array of booleans</li>
 * <li>byte or byteArray</li>
 * <li>int or intArray</li>
 * <li>long or longArray</li>
 * <li>hex: a String containing hexadecimal digits (lowercase in destination)</li>
 * <li>hexDigit: a {@code char} containing a hexadecimal digit (lowercase in destination)</li>
 * <li>uuid</li>
 * </ul>
 * <p>
 * Endianness field: little-endian is the default, in this case the field is absent. In case of big-endian, the field is "Be".
 * </p>
 * <p>
 * Bit ordering: LSB0 is the default, in this case the field is absent. In case of MSB0, the field is "Msb0" (Camel-case).
 * </p>
 * <p>
 * Example: intBeMsb0ToHex convert an {@code int} with big-endian byte order and MSB0 bit order into its hexadecimal string representation
 * </p>
 * <p>
 * Most of the methods provide only default encoding for destination, this limits the number of ways to do one thing. Unless you are dealing with data from/to
 * outside of the JVM platform, you should not need to use "Be" and "Msb0" methods.
 * </p>
 * <p>
 * Development status: work on going, only a part of the little-endian, LSB0 methods implemented so far.
 * </p>
 *
 * @since 3.2
 */
public class Conversion {

    private static final boolean[] TTTT = { true, true, true, true };
    private static final boolean[] FTTT = { false, true, true, true };
    private static final boolean[] TFTT = { true, false, true, true };
    private static final boolean[] FFTT = { false, false, true, true };
    private static final boolean[] TTFT = { true, true, false, true };
    private static final boolean[] FTFT = { false, true, false, true };
    private static final boolean[] TFFT = { true, false, false, true };
    private static final boolean[] FFFT = { false, false, false, true };
    private static final boolean[] TTTF = { true, true, true, false };
    private static final boolean[] FTTF = { false, true, true, false };
    private static final boolean[] TFTF = { true, false, true, false };
    private static final boolean[] FFTF = { false, false, true, false };
    private static final boolean[] TTFF = { true, true, false, false };
    private static final boolean[] FTFF = { false, true, false, false };
    private static final boolean[] TFFF = { true, false, false, false };
    private static final boolean[] FFFF = { false, false, false, false };

    /**
     * Converts the first 4 bits of a binary (represented as boolean array) in big-endian MSB0 bit ordering to a hexadecimal digit.
     *
     * <p>
     * (1, 0, 0, 0) is converted as follow: '8' (1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 0) is converted to '4'.
     * </p>
     *
     * @param src The binary to convert.
     * @return A hexadecimal digit representing the selected bits.
     * @throws IllegalArgumentException Thrown if {@code src} is empty.
     * @throws NullPointerException     Thrown if {@code src} is {@code null}.
     */
    public static char binaryBeMsb0ToHexDigit(final boolean[] src) {
        return binaryBeMsb0ToHexDigit(src, 0);
    }

    /**
     * Converts a binary (represented as boolean array) in big-endian MSB0 bit ordering to a hexadecimal digit.
     *
     * <p>
     * (1, 0, 0, 0) with srcPos = 0 is converted as follow: '8' (1, 0, 0, 0, 0, 0, 0, 0, 0, 0, 0, 1, 0, 1, 0, 0) with srcPos = 2 is converted to '5'.
     * </p>
     *
     * @param src    The binary to convert.
     * @param srcPos The position of the LSB to start the conversion.
     * @return A hexadecimal digit representing the selected bits.
     * @throws IllegalArgumentException  Thrown if {@code src} is empty.
     * @throws NullPointerException      Thrown if {@code src} is {@code null}.
     * @throws IndexOutOfBoundsException Thrown if {@code srcPos} is outside the array.
     */
    public static char binaryBeMsb0ToHexDigit(final boolean[] src, final int srcPos) {
        // JDK 9: Objects.checkIndex(int index, int length)
        if (Integer.compareUnsigned(srcPos, src.length) >= 0) {
            // Throw the correct exception
            if (src.length == 0) {
                throw new IllegalArgumentException("Cannot convert an empty array.");
            }
            throw new IndexOutOfBoundsException(srcPos + " is not within array length " + src.length);
        }
        // Little-endian bit 0 position
        final int pos = src.length - 1 - srcPos;
        if (3 <= pos && src[pos - 3]) {
            if (src[pos - 2]) {
                if (src[pos - 1]) {
                    return src[pos] ? 'f' : 'e';
                }
                return src[pos] ? 'd' : 'c';
            }
            if (src[pos - 1]) {
                return src[pos] ? 'b' : 'a';
            }
            return src[pos] ? '9' : '8';
        }
        if (2 <= pos && src[pos - 2]) {
            if (src[pos - 1]) {
                return src[pos] ? '7' : '6';
            }
            return src[pos] ? '5' : '4';
        }
        if (1 <= pos && src[pos - 1]) {
            return src[pos] ? '3' : '2';
        }
        return src[pos] ? '1' : '0';
    }

    /**
     * Converts binary (represented as boolean array) into a byte using the default (little-endian, LSB0) byte and bit ordering.
     *
     * <p>
     * For a non-null {@code src}, this method returns {@code dstInit} without checking {@code dstPos} if {@code nBools} is zero or if
     * {@code nBools} is positive, {@code src} is empty, and {@code srcPos} is zero.
     * </p>
     *
     * @param src     The binary to convert.
     * @param srcPos  The position in {@code src}, in boolean unit, from where to start the conversion.
     * @param dstInit initial value of the destination byte.
     * @param dstPos  The position of the LSB, in bits, in the result byte.
     * @param nBools  The non-negative number of booleans to convert.
     * @return A byte containing the selected bits.
     * @throws NullPointerException           Thrown if {@code src} is {@code null}.
     * @throws IllegalArgumentException       Thrown if {@code nBools < 0}, or if the method does not return early and
     *                                        {@code (dstPos < 0 || nBools - 1L + dstPos >= 8)}.
     * @throws ArrayIndexOutOfBoundsException Thrown if the conversion attempts to read outside {@code src}.
     */
    public static byte binaryToByte(final boolean[] src, final int srcPos, final byte dstInit, final int dstPos, final int nBools) {
        if (isEmptyConversion(src.length, srcPos, nBools)) {
            return dstInit;
        }
        checkBitPosition("dstPos", dstPos, nBools, 1, Byte.SIZE, "nBools - 1 + dstPos >= 8");
        byte out = dstInit;
        for (int i = 0; i < nBools; i++) {
            final int shift = i + dstPos;
            final int bits = (src[i + srcPos] ? 1 : 0) << shift;
            final int mask = 0x1 << shift;
            out = (byte) (out & ~mask | bits);
        }
        return out;
    }

    /**
     * Converts binary (represented as boolean array) to a hexadecimal digit using the default (LSB0) bit ordering.
     *
     * <p>
     * (1, 0, 0, 0) is converted as follow: '1'.
     * </p>
     *
     * @param src The binary to convert.
     * @return A hexadecimal digit representing the selected bits.
     * @throws IllegalArgumentException Thrown if {@code src} is empty.
     * @throws NullPointerException     Thrown if {@code src} is {@code null}.
     */
    public static char binaryToHexDigit(final boolean[] src) {
        return binaryToHexDigit(src, 0);
    }

    /**
     * Converts binary (represented as boolean array) to a hexadecimal digit using the default (LSB0) bit ordering.
     *
     * <p>
     * (1, 0, 0, 0) is converted as follow: '1'.
     * </p>
     *
     * @param src    The binary to convert.
     * @param srcPos The position of the LSB to start the conversion.
     * @return A hexadecimal digit representing the selected bits.
     * @throws IllegalArgumentException Thrown if {@code src} is empty.
     * @throws NullPointerException     Thrown if {@code src} is {@code null}.
     */
    public static char binaryToHexDigit(final boolean[] src, final int srcPos) {
        if (src.length == 0) {
            throw new IllegalArgumentException("Cannot convert an empty array.");
        }
        if (src.length > srcPos + 3 && src[srcPos + 3]) {
            if (src[srcPos + 2]) {
                if (src[srcPos + 1]) {
                    return src[srcPos] ? 'f' : 'e';
                }
                return src[srcPos] ? 'd' : 'c';
            }
            if (src[srcPos + 1]) {
                return src[srcPos] ? 'b' : 'a';
            }
            return src[srcPos] ? '9' : '8';
        }
        if (src.length > srcPos + 2 && src[srcPos + 2]) {
            if (src[srcPos + 1]) {
                return src[srcPos] ? '7' : '6';
            }
            return src[srcPos] ? '5' : '4';
        }
        if (src.length > srcPos + 1 && src[srcPos + 1]) {
            return src[srcPos] ? '3' : '2';
        }
        return src[srcPos] ? '1' : '0';
    }

    /**
     * Converts binary (represented as boolean array) to a hexadecimal digit using the MSB0 bit ordering.
     *
     * <p>
     * (1, 0, 0, 0) is converted as follow: '8'.
     * </p>
     *
     * @param src The binary to convert.
     * @return A hexadecimal digit representing the selected bits.
     * @throws IllegalArgumentException Thrown if {@code src} is empty, {@code src.length < 4} or {@code src.length > 8}.
     * @throws NullPointerException     Thrown if {@code src} is {@code null}.
     */
    public static char binaryToHexDigitMsb0_4bits(final boolean[] src) {
        return binaryToHexDigitMsb0_4bits(src, 0);
    }

    /**
     * Converts binary (represented as boolean array) to a hexadecimal digit using the MSB0 bit ordering.
     *
     * <p>
     * (1, 0, 0, 0) is converted as follow: '8' (1, 0, 0, 1, 1, 0, 1, 0) with srcPos = 3 is converted to 'd'
     * </p>
     *
     * @param src    The binary to convert.
     * @param srcPos The position of the LSB to start the conversion.
     * @return A hexadecimal digit representing the selected bits.
     * @throws IllegalArgumentException Thrown if {@code src} is empty, {@code src.length > 8} or {@code src.length - srcPos < 4}.
     * @throws NullPointerException     Thrown if {@code src} is {@code null}.
     */
    public static char binaryToHexDigitMsb0_4bits(final boolean[] src, final int srcPos) {
        if (src.length > Byte.SIZE) {
            throw new IllegalArgumentException("src.length > 8: src.length=" + src.length);
        }
        if (src.length - srcPos < 4) {
            throw new IllegalArgumentException("src.length - srcPos < 4: src.length=" + src.length + ", srcPos=" + srcPos);
        }
        if (src[srcPos + 3]) {
            if (src[srcPos + 2]) {
                if (src[srcPos + 1]) {
                    return src[srcPos] ? 'f' : '7';
                }
                return src[srcPos] ? 'b' : '3';
            }
            if (src[srcPos + 1]) {
                return src[srcPos] ? 'd' : '5';
            }
            return src[srcPos] ? '9' : '1';
        }
        if (src[srcPos + 2]) {
            if (src[srcPos + 1]) {
                return src[srcPos] ? 'e' : '6';
            }
            return src[srcPos] ? 'a' : '2';
        }
        if (src[srcPos + 1]) {
            return src[srcPos] ? 'c' : '4';
        }
        return src[srcPos] ? '8' : '0';
    }

    /**
     * Converts binary (represented as boolean array) into an int using the default (little endian, LSB0) byte and bit ordering.
     *
     * <p>
     * For a non-null {@code src}, this method returns {@code dstInit} without checking {@code dstPos} if {@code nBools} is zero or if
     * {@code nBools} is positive, {@code src} is empty, and {@code srcPos} is zero.
     * </p>
     *
     * @param src     The binary to convert.
     * @param srcPos  The position in {@code src}, in boolean unit, from where to start the conversion.
     * @param dstInit initial value of the destination int.
     * @param dstPos  The position of the LSB, in bits, in the result int.
     * @param nBools  The non-negative number of booleans to convert.
     * @return An int containing the selected bits.
     * @throws NullPointerException           Thrown if {@code src} is {@code null}.
     * @throws IllegalArgumentException       Thrown if {@code nBools < 0}, or if the method does not return early and
     *                                        {@code (dstPos < 0 || nBools - 1L + dstPos >= 32)}.
     * @throws ArrayIndexOutOfBoundsException Thrown if the conversion attempts to read outside {@code src}.
     */
    public static int binaryToInt(final boolean[] src, final int srcPos, final int dstInit, final int dstPos, final int nBools) {
        if (isEmptyConversion(src.length, srcPos, nBools)) {
            return dstInit;
        }
        checkBitPosition("dstPos", dstPos, nBools, 1, Integer.SIZE, "nBools - 1 + dstPos >= 32");
        int out = dstInit;
        for (int i = 0; i < nBools; i++) {
            final int shift = i + dstPos;
            final int bits = (src[i + srcPos] ? 1 : 0) << shift;
            final int mask = 0x1 << shift;
            out = out & ~mask | bits;
        }
        return out;
    }

    /**
     * Converts binary (represented as boolean array) into a long using the default (little endian, LSB0) byte and bit ordering.
     *
     * <p>
     * For a non-null {@code src}, this method returns {@code dstInit} without checking {@code dstPos} if {@code nBools} is zero or if
     * {@code nBools} is positive, {@code src} is empty, and {@code srcPos} is zero.
     * </p>
     *
     * @param src     The binary to convert.
     * @param srcPos  The position in {@code src}, in boolean unit, from where to start the conversion.
     * @param dstInit initial value of the destination long.
     * @param dstPos  The position of the LSB, in bits, in the result long.
     * @param nBools  The non-negative number of booleans to convert.
     * @return A long containing the selected bits.
     * @throws NullPointerException           Thrown if {@code src} is {@code null}.
     * @throws IllegalArgumentException       Thrown if {@code nBools < 0}, or if the method does not return early and
     *                                        {@code (dstPos < 0 || nBools - 1L + dstPos >= 64)}.
     * @throws ArrayIndexOutOfBoundsException Thrown if the conversion attempts to read outside {@code src}.
     */
    public static long binaryToLong(final boolean[] src, final int srcPos, final long dstInit, final int dstPos, final int nBools) {
        if (isEmptyConversion(src.length, srcPos, nBools)) {
            return dstInit;
        }
        checkBitPosition("dstPos", dstPos, nBools, 1, Long.SIZE, "nBools - 1 + dstPos >= 64");
        long out = dstInit;
        for (int i = 0; i < nBools; i++) {
            final int shift = i + dstPos;
            final long bits = (src[i + srcPos] ? 1L : 0) << shift;
            final long mask = 0x1L << shift;
            out = out & ~mask | bits;
        }
        return out;
    }

    /**
     * Converts binary (represented as boolean array) into a short using the default (little endian, LSB0) byte and bit ordering.
     *
     * <p>
     * For a non-null {@code src}, this method returns {@code dstInit} without checking {@code dstPos} if {@code nBools} is zero or if
     * {@code nBools} is positive, {@code src} is empty, and {@code srcPos} is zero.
     * </p>
     *
     * @param src     The binary to convert.
     * @param srcPos  The position in {@code src}, in boolean unit, from where to start the conversion.
     * @param dstInit initial value of the destination short.
     * @param dstPos  The position of the LSB, in bits, in the result short.
     * @param nBools  The non-negative number of booleans to convert.
     * @return A short containing the selected bits.
     * @throws NullPointerException           Thrown if {@code src} is {@code null}.
     * @throws IllegalArgumentException       Thrown if {@code nBools < 0}, or if the method does not return early and
     *                                        {@code (dstPos < 0 || nBools - 1L + dstPos >= 16)}.
     * @throws ArrayIndexOutOfBoundsException Thrown if the conversion attempts to read outside {@code src}.
     */
    public static short binaryToShort(final boolean[] src, final int srcPos, final short dstInit, final int dstPos, final int nBools) {
        if (isEmptyConversion(src.length, srcPos, nBools)) {
            return dstInit;
        }
        checkBitPosition("dstPos", dstPos, nBools, 1, Short.SIZE, "nBools - 1 + dstPos >= 16");
        short out = dstInit;
        for (int i = 0; i < nBools; i++) {
            final int shift = i + dstPos;
            final int bits = (src[i + srcPos] ? 1 : 0) << shift;
            final int mask = 0x1 << shift;
            out = (short) (out & ~mask | bits);
        }
        return out;
    }

    /**
     * Converts an array of byte into an int using the default (little-endian, LSB0) byte and bit ordering.
     *
     * <p>
     * For a non-null {@code src}, this method returns {@code dstInit} without checking {@code dstPos} if {@code nBytes} is zero or if
     * {@code nBytes} is positive, {@code src} is empty, and {@code srcPos} is zero.
     * </p>
     *
     * @param src     The byte array to convert.
     * @param srcPos  The position in {@code src}, in byte unit, from where to start the conversion.
     * @param dstInit initial value of the destination int.
     * @param dstPos  The position of the LSB, in bits, in the result int.
     * @param nBytes  The non-negative number of bytes to convert.
     * @return An int containing the selected bits.
     * @throws NullPointerException           Thrown if {@code src} is {@code null}.
     * @throws IllegalArgumentException       Thrown if {@code nBytes < 0}, or if the method does not return early and
     *                                        {@code (dstPos < 0 || (nBytes - 1L) * 8 + dstPos >= 32)}.
     * @throws ArrayIndexOutOfBoundsException Thrown if the conversion attempts to read outside {@code src}.
     */
    public static int byteArrayToInt(final byte[] src, final int srcPos, final int dstInit, final int dstPos, final int nBytes) {
        if (isEmptyConversion(src.length, srcPos, nBytes)) {
            return dstInit;
        }
        checkBitPosition("dstPos", dstPos, nBytes, Byte.SIZE, Integer.SIZE, "(nBytes - 1) * 8 + dstPos >= 32");
        int out = dstInit;
        for (int i = 0; i < nBytes; i++) {
            final int shift = i * Byte.SIZE + dstPos;
            final int bits = (0xff & src[i + srcPos]) << shift;
            final int mask = 0xff << shift;
            out = out & ~mask | bits;
        }
        return out;
    }

    /**
     * Converts an array of byte into a long using the default (little-endian, LSB0) byte and bit ordering.
     *
     * <p>
     * For a non-null {@code src}, this method returns {@code dstInit} without checking {@code dstPos} if {@code nBytes} is zero or if
     * {@code nBytes} is positive, {@code src} is empty, and {@code srcPos} is zero.
     * </p>
     *
     * @param src     The byte array to convert.
     * @param srcPos  The position in {@code src}, in byte unit, from where to start the conversion.
     * @param dstInit initial value of the destination long.
     * @param dstPos  The position of the LSB, in bits, in the result long.
     * @param nBytes  The non-negative number of bytes to convert.
     * @return A long containing the selected bits.
     * @throws NullPointerException           Thrown if {@code src} is {@code null}.
     * @throws IllegalArgumentException       Thrown if {@code nBytes < 0}, or if the method does not return early and
     *                                        {@code (dstPos < 0 || (nBytes - 1L) * 8 + dstPos >= 64)}.
     * @throws ArrayIndexOutOfBoundsException Thrown if the conversion attempts to read outside {@code src}.
     */
    public static long byteArrayToLong(final byte[] src, final int srcPos, final long dstInit, final int dstPos, final int nBytes) {
        if (isEmptyConversion(src.length, srcPos, nBytes)) {
            return dstInit;
        }
        checkBitPosition("dstPos", dstPos, nBytes, Byte.SIZE, Long.SIZE, "(nBytes - 1) * 8 + dstPos >= 64");
        long out = dstInit;
        for (int i = 0; i < nBytes; i++) {
            final int shift = i * Byte.SIZE + dstPos;
            final long bits = (0xffL & src[i + srcPos]) << shift;
            final long mask = 0xffL << shift;
            out = out & ~mask | bits;
        }
        return out;
    }

    /**
     * Converts an array of byte into a short using the default (little-endian, LSB0) byte and bit ordering.
     *
     * <p>
     * For a non-null {@code src}, this method returns {@code dstInit} without checking {@code dstPos} if {@code nBytes} is zero or if
     * {@code nBytes} is positive, {@code src} is empty, and {@code srcPos} is zero.
     * </p>
     *
     * @param src     The byte array to convert.
     * @param srcPos  The position in {@code src}, in byte unit, from where to start the conversion.
     * @param dstInit initial value of the destination short.
     * @param dstPos  The position of the LSB, in bits, in the result short.
     * @param nBytes  The non-negative number of bytes to convert.
     * @return A short containing the selected bits.
     * @throws NullPointerException           Thrown if {@code src} is {@code null}.
     * @throws IllegalArgumentException       Thrown if {@code nBytes < 0}, or if the method does not return early and
     *                                        {@code (dstPos < 0 || (nBytes - 1L) * 8 + dstPos >= 16)}.
     * @throws ArrayIndexOutOfBoundsException Thrown if the conversion attempts to read outside {@code src}.
     */
    public static short byteArrayToShort(final byte[] src, final int srcPos, final short dstInit, final int dstPos, final int nBytes) {
        if (isEmptyConversion(src.length, srcPos, nBytes)) {
            return dstInit;
        }
        checkBitPosition("dstPos", dstPos, nBytes, Byte.SIZE, Short.SIZE, "(nBytes - 1) * 8 + dstPos >= 16");
        short out = dstInit;
        for (int i = 0; i < nBytes; i++) {
            final int shift = i * Byte.SIZE + dstPos;
            final int bits = (0xff & src[i + srcPos]) << shift;
            final int mask = 0xff << shift;
            out = (short) (out & ~mask | bits);
        }
        return out;
    }

    /**
     * Converts bytes from an array into a UUID using the default (little-endian, LSB0) byte and bit ordering.
     *
     * @param src    The byte array to convert.
     * @param srcPos The position in {@code src} where to copy the result from.
     * @return A UUID.
     * @throws NullPointerException     Thrown if {@code src} is {@code null}.
     * @throws IllegalArgumentException Thrown if array does not contain at least 16 bytes beginning with {@code srcPos}.
     */
    public static UUID byteArrayToUuid(final byte[] src, final int srcPos) {
        if (src.length - srcPos < 16) {
            throw new IllegalArgumentException("Need at least 16 bytes for UUID");
        }
        return new UUID(byteArrayToLong(src, srcPos, 0, 0, Byte.SIZE), byteArrayToLong(src, srcPos + 8, 0, 0, Byte.SIZE));
    }

    /**
     * Converts a byte into an array of boolean using the default (little-endian, LSB0) byte and bit ordering.
     *
     * @param src    The byte to convert.
     * @param srcPos The position in {@code src}, in bits, from where to start the conversion.
     * @param dst    The destination array.
     * @param dstPos The position in {@code dst} where to copy the result.
     * @param nBools The non-negative number of booleans to copy to {@code dst}.
     * @return {@code dst}, unchanged if {@code nBools} is zero.
     * @throws NullPointerException           Thrown if {@code nBools > 0}, the source bit positions are valid, and {@code dst} is {@code null}.
     * @throws IllegalArgumentException       Thrown if {@code nBools < 0}, or if {@code nBools > 0} and {@code (srcPos < 0 || nBools - 1L + srcPos >= 8)}.
     * @throws ArrayIndexOutOfBoundsException Thrown if the conversion attempts to write outside {@code dst}.
     */
    public static boolean[] byteToBinary(final byte src, final int srcPos, final boolean[] dst, final int dstPos, final int nBools) {
        if (0 == nBools) {
            return dst;
        }
        checkBitPosition("srcPos", srcPos, nBools, 1, Byte.SIZE, "nBools -  1 + srcPos >= 8");
        for (int i = 0; i < nBools; i++) {
            final int shift = i + srcPos;
            dst[dstPos + i] = (0x1 & src >> shift) != 0;
        }
        return dst;
    }

    /**
     * Converts a byte into a hexadecimal string using the default (little-endian, LSB0) byte and bit ordering.
     *
     * <p>
     * The result is initialized from {@code dstInit}. Converted digits replace characters starting at {@code dstPos} and are appended as needed.
     * If {@code nHexs} is zero, {@code dstInit} is returned without validating the other arguments.
     * </p>
     *
     * @param src     The byte to convert.
     * @param srcPos  The position in {@code src}, in bits, from where to start the conversion.
     * @param dstInit The initial value for the result String.
     * @param dstPos  The position in the result string where to start writing hexadecimal digits.
     * @param nHexs   The non-negative number of hexadecimal digits to write.
     * @return A {@link String} with the converted hex digits based on {@code dstInit}, or {@code dstInit} if {@code nHexs} is zero.
     * @throws IllegalArgumentException        Thrown if {@code nHexs < 0}, or if {@code nHexs > 0} and {@code (srcPos < 0 || (nHexs - 1L) * 4 + srcPos >= 8)}.
     * @throws NullPointerException            Thrown if {@code nHexs > 0}, the source bit positions are valid, and {@code dstInit} is {@code null}.
     * @throws StringIndexOutOfBoundsException Thrown if {@code nHexs > 0} and {@code (dstPos < 0 || dstInit.length() < dstPos)}.
     */
    public static String byteToHex(final byte src, final int srcPos, final String dstInit, final int dstPos, final int nHexs) {
        if (0 == nHexs) {
            return dstInit;
        }
        checkBitPosition("srcPos", srcPos, nHexs, 4, Byte.SIZE, "(nHexs - 1) * 4 + srcPos >= 8");
        final StringBuilder sb = new StringBuilder(dstInit);
        int append = sb.length();
        for (int i = 0; i < nHexs; i++) {
            final int shift = i * 4 + srcPos;
            final int bits = 0xF & src >> shift;
            if (dstPos + i == append) {
                ++append;
                sb.append(intToHexDigit(bits));
            } else {
                sb.setCharAt(dstPos + i, intToHexDigit(bits));
            }
        }
        return sb.toString();
    }

    /**
     * Checks the element count and the starting bit positions of the first and last elements in a primitive value.
     *
     * <p>
     * The last element may extend beyond the most significant bit. The calculation uses {@code long} arithmetic to prevent overflow.
     * </p>
     *
     * @param name           The name of the bit position parameter.
     * @param pos            The starting bit position.
     * @param count          The number of elements to convert.
     * @param bitsPerElement The number of bits per element.
     * @param width          The width of the primitive in bits.
     * @param message        The exception message when the last element starts beyond the primitive.
     * @throws IllegalArgumentException Thrown if {@code pos} or {@code count} is negative, or if the last element starts at or beyond {@code width}.
     */
    private static void checkBitPosition(final String name, final int pos, final int count, final int bitsPerElement, final int width, final String message) {
        if (pos < 0) {
            throw new IllegalArgumentException(name + " < 0: " + pos);
        }
        checkCount(count);
        if ((count - 1L) * bitsPerElement + pos >= width) {
            throw new IllegalArgumentException(message);
        }
    }

    /**
     * Checks that the number of elements to convert is non-negative.
     *
     * @param count The number of elements to convert.
     * @throws IllegalArgumentException Thrown if {@code count} is negative.
     */
    private static void checkCount(final int count) {
        if (count < 0) {
            throw new IllegalArgumentException("count < 0: " + count);
        }
    }

    /**
     * Converts a hexadecimal digit into binary (represented as boolean array) using the MSB0 bit ordering.
     *
     * <p>
     * '1' is converted as follow: (0, 0, 0, 1).
     * </p>
     *
     * @param hexChar The hexadecimal digit to convert.
     * @return A boolean array with the binary representation of {@code hexDigit}.
     * @throws IllegalArgumentException Thrown if {@code hexDigit} is not a hexadecimal digit.
     */
    public static boolean[] hexDigitMsb0ToBinary(final char hexChar) {
        switch (hexChar) {
        case '0':
            return FFFF.clone();
        case '1':
            return FFFT.clone();
        case '2':
            return FFTF.clone();
        case '3':
            return FFTT.clone();
        case '4':
            return FTFF.clone();
        case '5':
            return FTFT.clone();
        case '6':
            return FTTF.clone();
        case '7':
            return FTTT.clone();
        case '8':
            return TFFF.clone();
        case '9':
            return TFFT.clone();
        case 'a':// fall through
        case 'A':
            return TFTF.clone();
        case 'b':// fall through
        case 'B':
            return TFTT.clone();
        case 'c':// fall through
        case 'C':
            return TTFF.clone();
        case 'd':// fall through
        case 'D':
            return TTFT.clone();
        case 'e':// fall through
        case 'E':
            return TTTF.clone();
        case 'f':// fall through
        case 'F':
            return TTTT.clone();
        default:
            throw new IllegalArgumentException("Cannot convert '" + hexChar + "' to a hexadecimal digit");
        }
    }

    /**
     * Converts a hexadecimal digit into an int using the MSB0 bit ordering.
     *
     * <p>
     * '1' is converted to 8.
     * </p>
     *
     * @param hexChar The hexadecimal digit to convert.
     * @return An int equals to {@code hexDigit}.
     * @throws IllegalArgumentException Thrown if {@code hexDigit} is not a hexadecimal digit.
     */
    public static int hexDigitMsb0ToInt(final char hexChar) {
        switch (hexChar) {
        case '0':
            return 0x0;
        case '1':
            return 0x8;
        case '2':
            return 0x4;
        case '3':
            return 0xC;
        case '4':
            return 0x2;
        case '5':
            return 0xA;
        case '6':
            return 0x6;
        case '7':
            return 0xE;
        case '8':
            return 0x1;
        case '9':
            return 0x9;
        case 'a':// fall through
        case 'A':
            return 0x5;
        case 'b':// fall through
        case 'B':
            return 0xD;
        case 'c':// fall through
        case 'C':
            return 0x3;
        case 'd':// fall through
        case 'D':
            return 0xB;
        case 'e':// fall through
        case 'E':
            return 0x7;
        case 'f':// fall through
        case 'F':
            return 0xF;
        default:
            throw new IllegalArgumentException("Cannot convert '" + hexChar + "' to a hexadecimal digit");
        }
    }

    /**
     * Converts a hexadecimal digit into binary (represented as boolean array) using the default (LSB0) bit ordering.
     *
     * <p>
     * '1' is converted as follow: (1, 0, 0, 0).
     * </p>
     *
     * @param hexChar The hexadecimal digit to convert.
     * @return A boolean array with the binary representation of {@code hexDigit}.
     * @throws IllegalArgumentException Thrown if {@code hexDigit} is not a hexadecimal digit.
     */
    public static boolean[] hexDigitToBinary(final char hexChar) {
        switch (hexChar) {
        case '0':
            return FFFF.clone();
        case '1':
            return TFFF.clone();
        case '2':
            return FTFF.clone();
        case '3':
            return TTFF.clone();
        case '4':
            return FFTF.clone();
        case '5':
            return TFTF.clone();
        case '6':
            return FTTF.clone();
        case '7':
            return TTTF.clone();
        case '8':
            return FFFT.clone();
        case '9':
            return TFFT.clone();
        case 'a':// fall through
        case 'A':
            return FTFT.clone();
        case 'b':// fall through
        case 'B':
            return TTFT.clone();
        case 'c':// fall through
        case 'C':
            return FFTT.clone();
        case 'd':// fall through
        case 'D':
            return TFTT.clone();
        case 'e':// fall through
        case 'E':
            return FTTT.clone();
        case 'f':// fall through
        case 'F':
            return TTTT.clone();
        default:
            throw new IllegalArgumentException("Cannot convert '" + hexChar + "' to a hexadecimal digit");
        }
    }

    /**
     * Converts a hexadecimal digit into an int using the default (LSB0) bit ordering.
     *
     * <p>
     * '1' is converted to 1.
     * </p>
     *
     * @param hexChar The hexadecimal digit to convert.
     * @return An int equals to {@code hexDigit}.
     * @throws IllegalArgumentException Thrown if {@code hexDigit} is not a hexadecimal digit.
     */
    public static int hexDigitToInt(final char hexChar) {
        if (!CharUtils.isHex(hexChar)) {
            throw new IllegalArgumentException("Cannot convert '" + hexChar + "' to a hexadecimal digit");
        }
        return Character.digit(hexChar, 16);
    }

    /**
     * Converts a hexadecimal string into a byte using the default (little-endian, LSB0) byte and bit ordering.
     *
     * @param src     The hexadecimal string to convert.
     * @param srcPos  The position in {@code src}, in char unit, from where to start the conversion.
     * @param dstInit initial value of the destination byte.
     * @param dstPos  The position of the LSB, in bits, in the result byte.
     * @param nHex    The non-negative number of chars to convert.
     * @return A byte containing the selected bits, or {@code dstInit} if {@code nHex} is zero.
     * @throws IllegalArgumentException        Thrown if {@code nHex < 0}, if {@code nHex > 0} and {@code (dstPos < 0 || (nHex - 1L) * 4 + dstPos >= 8)},
     *                                         or if a selected character is not an ASCII hexadecimal digit.
     * @throws NullPointerException            Thrown if {@code nHex > 0}, the destination bit positions are valid, and {@code src} is {@code null}.
     * @throws StringIndexOutOfBoundsException Thrown if the conversion attempts to read outside {@code src}.
     */
    public static byte hexToByte(final String src, final int srcPos, final byte dstInit, final int dstPos, final int nHex) {
        if (0 == nHex) {
            return dstInit;
        }
        checkBitPosition("dstPos", dstPos, nHex, 4, Byte.SIZE, "(nHex - 1) * 4 + dstPos >= 8");
        byte out = dstInit;
        for (int i = 0; i < nHex; i++) {
            final int shift = i * 4 + dstPos;
            final int bits = (0xf & hexDigitToInt(src.charAt(i + srcPos))) << shift;
            final int mask = 0xf << shift;
            out = (byte) (out & ~mask | bits);
        }
        return out;
    }

    /**
     * Converts a hexadecimal string into an int using the default (little-endian, LSB0) byte and bit ordering.
     *
     * @param src     The hexadecimal string to convert.
     * @param srcPos  The position in {@code src}, in char unit, from where to start the conversion.
     * @param dstInit initial value of the destination int.
     * @param dstPos  The position of the LSB, in bits, in the result int.
     * @param nHex    The non-negative number of chars to convert.
     * @return An int containing the selected bits, or {@code dstInit} if {@code nHex} is zero.
     * @throws IllegalArgumentException        Thrown if {@code nHex < 0}, if {@code nHex > 0} and {@code (dstPos < 0 || (nHex - 1L) * 4 + dstPos >= 32)},
     *                                         or if a selected character is not an ASCII hexadecimal digit.
     * @throws NullPointerException            Thrown if {@code nHex > 0}, the destination bit positions are valid, and {@code src} is {@code null}.
     * @throws StringIndexOutOfBoundsException Thrown if the conversion attempts to read outside {@code src}.
     */
    public static int hexToInt(final String src, final int srcPos, final int dstInit, final int dstPos, final int nHex) {
        if (0 == nHex) {
            return dstInit;
        }
        checkBitPosition("dstPos", dstPos, nHex, 4, Integer.SIZE, "(nHexs - 1) * 4 + dstPos >= 32");
        int out = dstInit;
        for (int i = 0; i < nHex; i++) {
            final int shift = i * 4 + dstPos;
            final int bits = (0xf & hexDigitToInt(src.charAt(i + srcPos))) << shift;
            final int mask = 0xf << shift;
            out = out & ~mask | bits;
        }
        return out;
    }

    /**
     * Converts a hexadecimal string into a long using the default (little-endian, LSB0) byte and bit ordering.
     *
     * @param src     The hexadecimal string to convert.
     * @param srcPos  The position in {@code src}, in char unit, from where to start the conversion.
     * @param dstInit initial value of the destination long.
     * @param dstPos  The position of the LSB, in bits, in the result long.
     * @param nHex    The non-negative number of chars to convert.
     * @return A long containing the selected bits, or {@code dstInit} if {@code nHex} is zero.
     * @throws IllegalArgumentException        Thrown if {@code nHex < 0}, if {@code nHex > 0} and {@code (dstPos < 0 || (nHex - 1L) * 4 + dstPos >= 64)},
     *                                         or if a selected character is not an ASCII hexadecimal digit.
     * @throws NullPointerException            Thrown if {@code nHex > 0}, the destination bit positions are valid, and {@code src} is {@code null}.
     * @throws StringIndexOutOfBoundsException Thrown if the conversion attempts to read outside {@code src}.
     */
    public static long hexToLong(final String src, final int srcPos, final long dstInit, final int dstPos, final int nHex) {
        if (0 == nHex) {
            return dstInit;
        }
        checkBitPosition("dstPos", dstPos, nHex, 4, Long.SIZE, "(nHexs - 1) * 4 + dstPos >= 64");
        long out = dstInit;
        for (int i = 0; i < nHex; i++) {
            final int shift = i * 4 + dstPos;
            final long bits = (0xfL & hexDigitToInt(src.charAt(i + srcPos))) << shift;
            final long mask = 0xfL << shift;
            out = out & ~mask | bits;
        }
        return out;
    }

    /**
     * Converts a hexadecimal string into a short using the default (little-endian, LSB0) byte and bit ordering.
     *
     * @param src     The hexadecimal string to convert.
     * @param srcPos  The position in {@code src}, in char unit, from where to start the conversion.
     * @param dstInit initial value of the destination short.
     * @param dstPos  The position of the LSB, in bits, in the result short.
     * @param nHex    The non-negative number of chars to convert.
     * @return A short containing the selected bits, or {@code dstInit} if {@code nHex} is zero.
     * @throws IllegalArgumentException        Thrown if {@code nHex < 0}, if {@code nHex > 0} and {@code (dstPos < 0 || (nHex - 1L) * 4 + dstPos >= 16)},
     *                                         or if a selected character is not an ASCII hexadecimal digit.
     * @throws NullPointerException            Thrown if {@code nHex > 0}, the destination bit positions are valid, and {@code src} is {@code null}.
     * @throws StringIndexOutOfBoundsException Thrown if the conversion attempts to read outside {@code src}.
     */
    public static short hexToShort(final String src, final int srcPos, final short dstInit, final int dstPos, final int nHex) {
        if (0 == nHex) {
            return dstInit;
        }
        checkBitPosition("dstPos", dstPos, nHex, 4, Short.SIZE, "(nHexs - 1) * 4 + dstPos >= 16");
        short out = dstInit;
        for (int i = 0; i < nHex; i++) {
            final int shift = i * 4 + dstPos;
            final int bits = (0xf & hexDigitToInt(src.charAt(i + srcPos))) << shift;
            final int mask = 0xf << shift;
            out = (short) (out & ~mask | bits);
        }
        return out;
    }

    /**
     * Converts an array of int into a long using the default (little-endian, LSB0) byte and bit ordering.
     *
     * <p>
     * For a non-null {@code src}, this method returns {@code dstInit} without checking {@code dstPos} if {@code nInts} is zero or if
     * {@code nInts} is positive, {@code src} is empty, and {@code srcPos} is zero.
     * </p>
     *
     * @param src     The int array to convert.
     * @param srcPos  The position in {@code src}, in int unit, from where to start the conversion.
     * @param dstInit initial value of the destination long.
     * @param dstPos  The position of the LSB, in bits, in the result long.
     * @param nInts   The non-negative number of ints to convert.
     * @return A long containing the selected bits.
     * @throws IllegalArgumentException       Thrown if {@code nInts < 0}, or if the method does not return early and
     *                                        {@code (dstPos < 0 || (nInts - 1L) * 32 + dstPos >= 64)}.
     * @throws NullPointerException           Thrown if {@code src} is {@code null}.
     * @throws ArrayIndexOutOfBoundsException Thrown if the conversion attempts to read outside {@code src}.
     */
    public static long intArrayToLong(final int[] src, final int srcPos, final long dstInit, final int dstPos, final int nInts) {
        if (isEmptyConversion(src.length, srcPos, nInts)) {
            return dstInit;
        }
        checkBitPosition("dstPos", dstPos, nInts, Integer.SIZE, Long.SIZE, "(nInts - 1) * 32 + dstPos >= 64");
        long out = dstInit;
        for (int i = 0; i < nInts; i++) {
            final int shift = i * Integer.SIZE + dstPos;
            final long bits = (0xffffffffL & src[i + srcPos]) << shift;
            final long mask = 0xffffffffL << shift;
            out = out & ~mask | bits;
        }
        return out;
    }

    /**
     * Converts an int into an array of boolean using the default (little-endian, LSB0) byte and bit ordering.
     *
     * @param src    The int to convert.
     * @param srcPos The position in {@code src}, in bits, from where to start the conversion.
     * @param dst    The destination array.
     * @param dstPos The position in {@code dst} where to copy the result.
     * @param nBools The non-negative number of booleans to copy to {@code dst}.
     * @return {@code dst}, unchanged if {@code nBools} is zero.
     * @throws NullPointerException           Thrown if {@code nBools > 0}, the source bit positions are valid, and {@code dst} is {@code null}.
     * @throws IllegalArgumentException       Thrown if {@code nBools < 0}, or if {@code nBools > 0} and {@code (srcPos < 0 || nBools - 1L + srcPos >= 32)}.
     * @throws ArrayIndexOutOfBoundsException Thrown if the conversion attempts to write outside {@code dst}.
     */
    public static boolean[] intToBinary(final int src, final int srcPos, final boolean[] dst, final int dstPos, final int nBools) {
        if (0 == nBools) {
            return dst;
        }
        checkBitPosition("srcPos", srcPos, nBools, 1, Integer.SIZE, "nBools -  1 + srcPos >= 32");
        for (int i = 0; i < nBools; i++) {
            final int shift = i + srcPos;
            dst[dstPos + i] = (0x1 & src >> shift) != 0;
        }
        return dst;
    }

    /**
     * Converts an int into an array of byte using the default (little-endian, LSB0) byte and bit ordering.
     *
     * @param src    The int to convert.
     * @param srcPos The position in {@code src}, in bits, from where to start the conversion.
     * @param dst    The destination array.
     * @param dstPos The position in {@code dst} where to copy the result.
     * @param nBytes The non-negative number of bytes to copy to {@code dst}.
     * @return {@code dst}, unchanged if {@code nBytes} is zero.
     * @throws NullPointerException           Thrown if {@code nBytes > 0}, the source bit positions are valid, and {@code dst} is {@code null}.
     * @throws IllegalArgumentException       Thrown if {@code nBytes < 0}, or if {@code nBytes > 0} and
     *                                        {@code (srcPos < 0 || (nBytes - 1L) * 8 + srcPos >= 32)}.
     * @throws ArrayIndexOutOfBoundsException Thrown if the conversion attempts to write outside {@code dst}.
     */
    public static byte[] intToByteArray(final int src, final int srcPos, final byte[] dst, final int dstPos, final int nBytes) {
        if (0 == nBytes) {
            return dst;
        }
        checkBitPosition("srcPos", srcPos, nBytes, Byte.SIZE, Integer.SIZE, "(nBytes - 1) * 8 + srcPos >= 32");
        for (int i = 0; i < nBytes; i++) {
            final int shift = i * Byte.SIZE + srcPos;
            dst[dstPos + i] = (byte) (0xff & src >> shift);
        }
        return dst;
    }

    /**
     * Converts an int into a hexadecimal string using the default (little-endian, LSB0) byte and bit ordering.
     *
     * <p>
     * The result is initialized from {@code dstInit}. Converted digits replace characters starting at {@code dstPos} and are appended as needed.
     * If {@code nHexs} is zero, {@code dstInit} is returned without validating the other arguments.
     * </p>
     *
     * @param src     The int to convert.
     * @param srcPos  The position in {@code src}, in bits, from where to start the conversion.
     * @param dstInit The initial value for the result String.
     * @param dstPos  The position in the result string where to start writing hexadecimal digits.
     * @param nHexs   The non-negative number of hexadecimal digits to write.
     * @return A {@link String} with the converted hex digits based on {@code dstInit}, or {@code dstInit} if {@code nHexs} is zero.
     * @throws IllegalArgumentException        Thrown if {@code nHexs < 0}, or if {@code nHexs > 0} and {@code (srcPos < 0 || (nHexs - 1L) * 4 + srcPos >= 32)}.
     * @throws NullPointerException            Thrown if {@code nHexs > 0}, the source bit positions are valid, and {@code dstInit} is {@code null}.
     * @throws StringIndexOutOfBoundsException Thrown if {@code nHexs > 0} and {@code (dstPos < 0 || dstInit.length() < dstPos)}.
     */
    public static String intToHex(final int src, final int srcPos, final String dstInit, final int dstPos, final int nHexs) {
        if (0 == nHexs) {
            return dstInit;
        }
        checkBitPosition("srcPos", srcPos, nHexs, 4, Integer.SIZE, "(nHexs - 1) * 4 + srcPos >= 32");
        final StringBuilder sb = new StringBuilder(dstInit);
        int append = sb.length();
        for (int i = 0; i < nHexs; i++) {
            final int shift = i * 4 + srcPos;
            final int bits = 0xF & src >> shift;
            if (dstPos + i == append) {
                ++append;
                sb.append(intToHexDigit(bits));
            } else {
                sb.setCharAt(dstPos + i, intToHexDigit(bits));
            }
        }
        return sb.toString();
    }

    /**
     * Converts the 4 LSB of an int to a hexadecimal digit.
     *
     * <p>
     * 0 returns '0'
     * </p>
     * <p>
     * 1 returns '1'
     * </p>
     * <p>
     * 10 returns 'a' and so on...
     * </p>
     *
     * @param nibble The 4 bits to convert.
     * @return A hexadecimal digit representing the 4 LSB of {@code nibble}.
     * @throws IllegalArgumentException Thrown if {@code nibble < 0} or {@code nibble > 15}.
     */
    public static char intToHexDigit(final int nibble) {
        final char c = Character.forDigit(nibble, 16);
        if (c == Character.MIN_VALUE) {
            throw new IllegalArgumentException("nibble value not between 0 and 15: " + nibble);
        }
        return c;
    }

    /**
     * Converts the 4 LSB of an int to a hexadecimal digit encoded using the MSB0 bit ordering.
     *
     * <p>
     * 0 returns '0'
     * </p>
     * <p>
     * 1 returns '8'
     * </p>
     * <p>
     * 10 returns '5' and so on...
     * </p>
     *
     * @param nibble The 4 bits to convert.
     * @return A hexadecimal digit representing the 4 LSB of {@code nibble}.
     * @throws IllegalArgumentException Thrown if {@code nibble < 0} or {@code nibble > 15}.
     */
    public static char intToHexDigitMsb0(final int nibble) {
        switch (nibble) {
        case 0x0:
            return '0';
        case 0x1:
            return '8';
        case 0x2:
            return '4';
        case 0x3:
            return 'c';
        case 0x4:
            return '2';
        case 0x5:
            return 'a';
        case 0x6:
            return '6';
        case 0x7:
            return 'e';
        case 0x8:
            return '1';
        case 0x9:
            return '9';
        case 0xA:
            return '5';
        case 0xB:
            return 'd';
        case 0xC:
            return '3';
        case 0xD:
            return 'b';
        case 0xE:
            return '7';
        case 0xF:
            return 'f';
        default:
            throw new IllegalArgumentException("nibble value not between 0 and 15: " + nibble);
        }
    }

    /**
     * Converts an int into an array of short using the default (little-endian, LSB0) byte and bit ordering.
     *
     * @param src     The int to convert.
     * @param srcPos  The position in {@code src}, in bits, from where to start the conversion.
     * @param dst     The destination array.
     * @param dstPos  The position in {@code dst} where to copy the result.
     * @param nShorts The non-negative number of shorts to copy to {@code dst}.
     * @return {@code dst}, unchanged if {@code nShorts} is zero.
     * @throws NullPointerException           Thrown if {@code nShorts > 0}, the source bit positions are valid, and {@code dst} is {@code null}.
     * @throws IllegalArgumentException       Thrown if {@code nShorts < 0}, or if {@code nShorts > 0} and
     *                                        {@code (srcPos < 0 || (nShorts - 1L) * 16 + srcPos >= 32)}.
     * @throws ArrayIndexOutOfBoundsException Thrown if the conversion attempts to write outside {@code dst}.
     */
    public static short[] intToShortArray(final int src, final int srcPos, final short[] dst, final int dstPos, final int nShorts) {
        if (0 == nShorts) {
            return dst;
        }
        checkBitPosition("srcPos", srcPos, nShorts, Short.SIZE, Integer.SIZE, "(nShorts - 1) * 16 + srcPos >= 32");
        for (int i = 0; i < nShorts; i++) {
            final int shift = i * Short.SIZE + srcPos;
            dst[dstPos + i] = (short) (0xffff & src >> shift);
        }
        return dst;
    }

    /**
     * Tests whether an array conversion can return the initial value without validating the destination bit position.
     *
     * @param srcLength The length of the source array.
     * @param srcPos    The starting index in the source array.
     * @param count     The number of elements to convert.
     * @return {@code true} if {@code count == 0} or if {@code count > 0}, {@code srcLength == 0}, and {@code srcPos == 0}.
     */
    private static boolean isEmptyConversion(final int srcLength, final int srcPos, final int count) {
        return count == 0 || count > 0 && srcLength == 0 && srcPos == 0;
    }

    /**
     * Converts a long into an array of boolean using the default (little-endian, LSB0) byte and bit ordering.
     *
     * @param src    The long to convert.
     * @param srcPos The position in {@code src}, in bits, from where to start the conversion.
     * @param dst    The destination array.
     * @param dstPos The position in {@code dst} where to copy the result.
     * @param nBools The non-negative number of booleans to copy to {@code dst}.
     * @return {@code dst}, unchanged if {@code nBools} is zero.
     * @throws NullPointerException           Thrown if {@code nBools > 0}, the source bit positions are valid, and {@code dst} is {@code null}.
     * @throws IllegalArgumentException       Thrown if {@code nBools < 0}, or if {@code nBools > 0} and {@code (srcPos < 0 || nBools - 1L + srcPos >= 64)}.
     * @throws ArrayIndexOutOfBoundsException Thrown if the conversion attempts to write outside {@code dst}.
     */
    public static boolean[] longToBinary(final long src, final int srcPos, final boolean[] dst, final int dstPos, final int nBools) {
        if (0 == nBools) {
            return dst;
        }
        checkBitPosition("srcPos", srcPos, nBools, 1, Long.SIZE, "nBools -  1 + srcPos >= 64");
        for (int i = 0; i < nBools; i++) {
            final int shift = i + srcPos;
            dst[dstPos + i] = (0x1 & src >> shift) != 0;
        }
        return dst;
    }

    /**
     * Converts a long into an array of byte using the default (little-endian, LSB0) byte and bit ordering.
     *
     * @param src    The long to convert.
     * @param srcPos The position in {@code src}, in bits, from where to start the conversion.
     * @param dst    The destination array.
     * @param dstPos The position in {@code dst} where to copy the result.
     * @param nBytes The non-negative number of bytes to copy to {@code dst}.
     * @return {@code dst}, unchanged if {@code nBytes} is zero.
     * @throws NullPointerException           Thrown if {@code nBytes > 0}, the source bit positions are valid, and {@code dst} is {@code null}.
     * @throws IllegalArgumentException       Thrown if {@code nBytes < 0}, or if {@code nBytes > 0} and
     *                                        {@code (srcPos < 0 || (nBytes - 1L) * 8 + srcPos >= 64)}.
     * @throws ArrayIndexOutOfBoundsException Thrown if the conversion attempts to write outside {@code dst}.
     */
    public static byte[] longToByteArray(final long src, final int srcPos, final byte[] dst, final int dstPos, final int nBytes) {
        if (0 == nBytes) {
            return dst;
        }
        checkBitPosition("srcPos", srcPos, nBytes, Byte.SIZE, Long.SIZE, "(nBytes - 1) * 8 + srcPos >= 64");
        for (int i = 0; i < nBytes; i++) {
            final int shift = i * Byte.SIZE + srcPos;
            dst[dstPos + i] = (byte) (0xff & src >> shift);
        }
        return dst;
    }

    /**
     * Converts a long into a hexadecimal string using the default (little-endian, LSB0) byte and bit ordering.
     *
     * <p>
     * The result is initialized from {@code dstInit}. Converted digits replace characters starting at {@code dstPos} and are appended as needed.
     * If {@code nHexs} is zero, {@code dstInit} is returned without validating the other arguments.
     * </p>
     *
     * @param src     The long to convert.
     * @param srcPos  The position in {@code src}, in bits, from where to start the conversion.
     * @param dstInit The initial value for the result String.
     * @param dstPos  The position in the result string where to start writing hexadecimal digits.
     * @param nHexs   The non-negative number of hexadecimal digits to write.
     * @return A {@link String} with the converted hex digits based on {@code dstInit}, or {@code dstInit} if {@code nHexs} is zero.
     * @throws IllegalArgumentException        Thrown if {@code nHexs < 0}, or if {@code nHexs > 0} and {@code (srcPos < 0 || (nHexs - 1L) * 4 + srcPos >= 64)}.
     * @throws NullPointerException            Thrown if {@code nHexs > 0}, the source bit positions are valid, and {@code dstInit} is {@code null}.
     * @throws StringIndexOutOfBoundsException Thrown if {@code nHexs > 0} and {@code (dstPos < 0 || dstInit.length() < dstPos)}.
     */
    public static String longToHex(final long src, final int srcPos, final String dstInit, final int dstPos, final int nHexs) {
        if (0 == nHexs) {
            return dstInit;
        }
        checkBitPosition("srcPos", srcPos, nHexs, 4, Long.SIZE, "(nHexs - 1) * 4 + srcPos >= 64");
        final StringBuilder sb = new StringBuilder(dstInit);
        int append = sb.length();
        for (int i = 0; i < nHexs; i++) {
            final int shift = i * 4 + srcPos;
            final int bits = (int) (0xF & src >> shift);
            if (dstPos + i == append) {
                ++append;
                sb.append(intToHexDigit(bits));
            } else {
                sb.setCharAt(dstPos + i, intToHexDigit(bits));
            }
        }
        return sb.toString();
    }

    /**
     * Converts a long into an array of int using the default (little-endian, LSB0) byte and bit ordering.
     *
     * @param src    The long to convert.
     * @param srcPos The position in {@code src}, in bits, from where to start the conversion.
     * @param dst    The destination array.
     * @param dstPos The position in {@code dst} where to copy the result.
     * @param nInts  The non-negative number of ints to copy to {@code dst}.
     * @return {@code dst}, unchanged if {@code nInts} is zero.
     * @throws NullPointerException           Thrown if {@code nInts > 0}, the source bit positions are valid, and {@code dst} is {@code null}.
     * @throws IllegalArgumentException       Thrown if {@code nInts < 0}, or if {@code nInts > 0} and {@code (srcPos < 0 || (nInts - 1L) * 32 + srcPos >= 64)}.
     * @throws ArrayIndexOutOfBoundsException Thrown if the conversion attempts to write outside {@code dst}.
     */
    public static int[] longToIntArray(final long src, final int srcPos, final int[] dst, final int dstPos, final int nInts) {
        if (0 == nInts) {
            return dst;
        }
        checkBitPosition("srcPos", srcPos, nInts, Integer.SIZE, Long.SIZE, "(nInts - 1) * 32 + srcPos >= 64");
        for (int i = 0; i < nInts; i++) {
            final int shift = i * Integer.SIZE + srcPos;
            dst[dstPos + i] = (int) (0xffffffff & src >> shift);
        }
        return dst;
    }

    /**
     * Converts a long into an array of short using the default (little-endian, LSB0) byte and bit ordering.
     *
     * @param src     The long to convert.
     * @param srcPos  The position in {@code src}, in bits, from where to start the conversion.
     * @param dst     The destination array.
     * @param dstPos  The position in {@code dst} where to copy the result.
     * @param nShorts The non-negative number of shorts to copy to {@code dst}.
     * @return {@code dst}, unchanged if {@code nShorts} is zero.
     * @throws NullPointerException           Thrown if {@code nShorts > 0}, the source bit positions are valid, and {@code dst} is {@code null}.
     * @throws IllegalArgumentException       Thrown if {@code nShorts < 0}, or if {@code nShorts > 0} and
     *                                        {@code (srcPos < 0 || (nShorts - 1L) * 16 + srcPos >= 64)}.
     * @throws ArrayIndexOutOfBoundsException Thrown if the conversion attempts to write outside {@code dst}.
     */
    public static short[] longToShortArray(final long src, final int srcPos, final short[] dst, final int dstPos, final int nShorts) {
        if (0 == nShorts) {
            return dst;
        }
        checkBitPosition("srcPos", srcPos, nShorts, Short.SIZE, Long.SIZE, "(nShorts - 1) * 16 + srcPos >= 64");
        for (int i = 0; i < nShorts; i++) {
            final int shift = i * Short.SIZE + srcPos;
            dst[dstPos + i] = (short) (0xffff & src >> shift);
        }
        return dst;
    }

    /**
     * Converts an array of short into an int using the default (little-endian, LSB0) byte and bit ordering.
     *
     * <p>
     * For a non-null {@code src}, this method returns {@code dstInit} without checking {@code dstPos} if {@code nShorts} is zero or if
     * {@code nShorts} is positive, {@code src} is empty, and {@code srcPos} is zero.
     * </p>
     *
     * @param src     The short array to convert.
     * @param srcPos  The position in {@code src}, in short unit, from where to start the conversion.
     * @param dstInit initial value of the destination int.
     * @param dstPos  The position of the LSB, in bits, in the result int.
     * @param nShorts The non-negative number of shorts to convert.
     * @return An int containing the selected bits.
     * @throws NullPointerException           Thrown if {@code src} is {@code null}.
     * @throws IllegalArgumentException       Thrown if {@code nShorts < 0}, or if the method does not return early and
     *                                        {@code (dstPos < 0 || (nShorts - 1L) * 16 + dstPos >= 32)}.
     * @throws ArrayIndexOutOfBoundsException Thrown if the conversion attempts to read outside {@code src}.
     */
    public static int shortArrayToInt(final short[] src, final int srcPos, final int dstInit, final int dstPos, final int nShorts) {
        if (isEmptyConversion(src.length, srcPos, nShorts)) {
            return dstInit;
        }
        checkBitPosition("dstPos", dstPos, nShorts, Short.SIZE, Integer.SIZE, "(nShorts - 1) * 16 + dstPos >= 32");
        int out = dstInit;
        for (int i = 0; i < nShorts; i++) {
            final int shift = i * Short.SIZE + dstPos;
            final int bits = (0xffff & src[i + srcPos]) << shift;
            final int mask = 0xffff << shift;
            out = out & ~mask | bits;
        }
        return out;
    }

    /**
     * Converts an array of short into a long using the default (little-endian, LSB0) byte and bit ordering.
     *
     * <p>
     * For a non-null {@code src}, this method returns {@code dstInit} without checking {@code dstPos} if {@code nShorts} is zero or if
     * {@code nShorts} is positive, {@code src} is empty, and {@code srcPos} is zero.
     * </p>
     *
     * @param src     The short array to convert.
     * @param srcPos  The position in {@code src}, in short unit, from where to start the conversion.
     * @param dstInit initial value of the destination long.
     * @param dstPos  The position of the LSB, in bits, in the result long.
     * @param nShorts The non-negative number of shorts to convert.
     * @return A long containing the selected bits.
     * @throws NullPointerException           Thrown if {@code src} is {@code null}.
     * @throws IllegalArgumentException       Thrown if {@code nShorts < 0}, or if the method does not return early and
     *                                        {@code (dstPos < 0 || (nShorts - 1L) * 16 + dstPos >= 64)}.
     * @throws ArrayIndexOutOfBoundsException Thrown if the conversion attempts to read outside {@code src}.
     */
    public static long shortArrayToLong(final short[] src, final int srcPos, final long dstInit, final int dstPos, final int nShorts) {
        if (isEmptyConversion(src.length, srcPos, nShorts)) {
            return dstInit;
        }
        checkBitPosition("dstPos", dstPos, nShorts, Short.SIZE, Long.SIZE, "(nShorts - 1) * 16 + dstPos >= 64");
        long out = dstInit;
        for (int i = 0; i < nShorts; i++) {
            final int shift = i * Short.SIZE + dstPos;
            final long bits = (0xffffL & src[i + srcPos]) << shift;
            final long mask = 0xffffL << shift;
            out = out & ~mask | bits;
        }
        return out;
    }

    /**
     * Converts a short into an array of boolean using the default (little-endian, LSB0) byte and bit ordering.
     *
     * @param src    The short to convert.
     * @param srcPos The position in {@code src}, in bits, from where to start the conversion.
     * @param dst    The destination array.
     * @param dstPos The position in {@code dst} where to copy the result.
     * @param nBools The non-negative number of booleans to copy to {@code dst}.
     * @return {@code dst}, unchanged if {@code nBools} is zero.
     * @throws NullPointerException           Thrown if {@code nBools > 0}, the source bit positions are valid, and {@code dst} is {@code null}.
     * @throws IllegalArgumentException       Thrown if {@code nBools < 0}, or if {@code nBools > 0} and {@code (srcPos < 0 || nBools - 1L + srcPos >= 16)}.
     * @throws ArrayIndexOutOfBoundsException Thrown if the conversion attempts to write outside {@code dst}.
     */
    public static boolean[] shortToBinary(final short src, final int srcPos, final boolean[] dst, final int dstPos, final int nBools) {
        if (0 == nBools) {
            return dst;
        }
        checkBitPosition("srcPos", srcPos, nBools, 1, Short.SIZE, "nBools -  1 + srcPos >= 16");
        for (int i = 0; i < nBools; i++) {
            final int shift = i + srcPos;
            dst[dstPos + i] = (0x1 & src >> shift) != 0;
        }
        return dst;
    }

    /**
     * Converts a short into an array of byte using the default (little-endian, LSB0) byte and bit ordering.
     *
     * @param src    The short to convert.
     * @param srcPos The position in {@code src}, in bits, from where to start the conversion.
     * @param dst    The destination array.
     * @param dstPos The position in {@code dst} where to copy the result.
     * @param nBytes The non-negative number of bytes to copy to {@code dst}.
     * @return {@code dst}, unchanged if {@code nBytes} is zero.
     * @throws NullPointerException           Thrown if {@code nBytes > 0}, the source bit positions are valid, and {@code dst} is {@code null}.
     * @throws IllegalArgumentException       Thrown if {@code nBytes < 0}, or if {@code nBytes > 0} and
     *                                        {@code (srcPos < 0 || (nBytes - 1L) * 8 + srcPos >= 16)}.
     * @throws ArrayIndexOutOfBoundsException Thrown if the conversion attempts to write outside {@code dst}.
     */
    public static byte[] shortToByteArray(final short src, final int srcPos, final byte[] dst, final int dstPos, final int nBytes) {
        if (0 == nBytes) {
            return dst;
        }
        checkBitPosition("srcPos", srcPos, nBytes, Byte.SIZE, Short.SIZE, "(nBytes - 1) * 8 + srcPos >= 16");
        for (int i = 0; i < nBytes; i++) {
            final int shift = i * Byte.SIZE + srcPos;
            dst[dstPos + i] = (byte) (0xff & src >> shift);
        }
        return dst;
    }

    /**
     * Converts a short into a hexadecimal string using the default (little-endian, LSB0) byte and bit ordering.
     *
     * <p>
     * The result is initialized from {@code dstInit}. Converted digits replace characters starting at {@code dstPos} and are appended as needed.
     * If {@code nHexs} is zero, {@code dstInit} is returned without validating the other arguments.
     * </p>
     *
     * @param src     The short to convert.
     * @param srcPos  The position in {@code src}, in bits, from where to start the conversion.
     * @param dstInit The initial value for the result String.
     * @param dstPos  The position in the result string where to start writing hexadecimal digits.
     * @param nHexs   The non-negative number of hexadecimal digits to write.
     * @return A {@link String} with the converted hex digits based on {@code dstInit}, or {@code dstInit} if {@code nHexs} is zero.
     * @throws IllegalArgumentException        Thrown if {@code nHexs < 0}, or if {@code nHexs > 0} and {@code (srcPos < 0 || (nHexs - 1L) * 4 + srcPos >= 16)}.
     * @throws NullPointerException            Thrown if {@code nHexs > 0}, the source bit positions are valid, and {@code dstInit} is {@code null}.
     * @throws StringIndexOutOfBoundsException Thrown if {@code nHexs > 0} and {@code (dstPos < 0 || dstInit.length() < dstPos)}.
     */
    public static String shortToHex(final short src, final int srcPos, final String dstInit, final int dstPos, final int nHexs) {
        if (0 == nHexs) {
            return dstInit;
        }
        checkBitPosition("srcPos", srcPos, nHexs, 4, Short.SIZE, "(nHexs - 1) * 4 + srcPos >= 16");
        final StringBuilder sb = new StringBuilder(dstInit);
        int append = sb.length();
        for (int i = 0; i < nHexs; i++) {
            final int shift = i * 4 + srcPos;
            final int bits = 0xF & src >> shift;
            if (dstPos + i == append) {
                ++append;
                sb.append(intToHexDigit(bits));
            } else {
                sb.setCharAt(dstPos + i, intToHexDigit(bits));
            }
        }
        return sb.toString();
    }

    /**
     * Converts a UUID into a byte array using the default (little-endian, LSB0) byte and bit ordering.
     *
     * <p>
     * The 16-byte representation starts with the most significant 64 bits of the UUID, followed by the least significant 64 bits.
     * Each half is encoded in little-endian byte order. This method copies the first {@code nBytes} bytes of that representation.
     * </p>
     *
     * @param src    The UUID to convert.
     * @param dst    The destination array.
     * @param dstPos The position in {@code dst} where to copy the result.
     * @param nBytes The number of bytes to copy to {@code dst}, from 0 to 16 inclusive.
     * @return {@code dst}, unchanged if {@code nBytes} is zero.
     * @throws NullPointerException           Thrown if {@code 1 <= nBytes && nBytes <= 16} and either {@code src} or {@code dst} is {@code null}.
     * @throws IllegalArgumentException       Thrown if {@code nBytes < 0 || nBytes > 16}.
     * @throws ArrayIndexOutOfBoundsException Thrown if the conversion attempts to write outside {@code dst}.
     */
    public static byte[] uuidToByteArray(final UUID src, final byte[] dst, final int dstPos, final int nBytes) {
        if (0 == nBytes) {
            return dst;
        }
        checkCount(nBytes);
        if (nBytes > 16) {
            throw new IllegalArgumentException("nBytes > 16");
        }
        longToByteArray(src.getMostSignificantBits(), 0, dst, dstPos, Math.min(nBytes, 8));
        if (nBytes >= 8) {
            longToByteArray(src.getLeastSignificantBits(), 0, dst, dstPos + 8, nBytes - 8);
        }
        return dst;
    }

    /**
     * Constructs a new instance.
     *
     * @deprecated Will be removed in 4.0.0.
     */
    @Deprecated
    public Conversion() {
        // empty
    }
}
