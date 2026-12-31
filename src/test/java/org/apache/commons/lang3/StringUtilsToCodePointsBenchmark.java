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

import java.nio.CharBuffer;
import java.util.concurrent.TimeUnit;

import org.openjdk.jmh.annotations.Benchmark;
import org.openjdk.jmh.annotations.BenchmarkMode;
import org.openjdk.jmh.annotations.Fork;
import org.openjdk.jmh.annotations.Measurement;
import org.openjdk.jmh.annotations.Mode;
import org.openjdk.jmh.annotations.OutputTimeUnit;
import org.openjdk.jmh.annotations.Param;
import org.openjdk.jmh.annotations.Scope;
import org.openjdk.jmh.annotations.Setup;
import org.openjdk.jmh.annotations.State;
import org.openjdk.jmh.annotations.Warmup;

/**
 * Benchmarks {@link StringUtils#toCodePoints(CharSequence)} with alternating sequence types and with supplementary characters only.
 *
 * <p>
 * Each rotation starts with a String, a StringBuilder, a StringBuffer, and an array-backed CharBuffer.
 * The fifth input is a String-backed CharBuffer and the sixth is a read-only view of the array-backed buffer.
 * Run with {@code -prof gc} to compare bytes allocated per conversion.
 * </p>
 */
@BenchmarkMode(Mode.AverageTime)
@OutputTimeUnit(TimeUnit.NANOSECONDS)
@State(Scope.Thread)
@Fork(2)
@Warmup(iterations = 3, time = 1)
@Measurement(iterations = 5, time = 1)
public class StringUtilsToCodePointsBenchmark {

    /**
     * Selects the input types used by the alternating benchmarks.
     */
    @State(Scope.Thread)
    public static class Rotation {

        /**
         * The number of sequence types to cycle through.
         */
        @Param({ "4", "5", "6" })
        public int sequenceCount;

        private int index;

        /**
         * Gets the next sequence in the rotation.
         *
         * @param inputs the available sequences.
         * @return the next sequence.
         */
        private CharSequence next(final CharSequence[] inputs) {
            final CharSequence input = inputs[index];
            if (++index == sequenceCount) {
                index = 0;
            }
            return input;
        }
    }

    /**
     * Creates the same input in each sequence type.
     *
     * @param text the input text.
     * @return the sequences to alternate between.
     */
    private static CharSequence[] sequences(final String text) {
        final CharBuffer array = CharBuffer.wrap(text.toCharArray());
        return new CharSequence[] { text, new StringBuilder(text), new StringBuffer(text), array, CharBuffer.wrap(text), array.asReadOnlyBuffer() };
    }

    /**
     * The number of blocks of four UTF-16 code units in each input.
     */
    @Param({ "4", "1024" })
    public int blocks;

    private CharSequence[] ascii;
    private CharSequence[] mixed;
    private String supplementary;

    /**
     * Converts ASCII text, alternating sequence types between calls.
     *
     * @param rotation the input rotation.
     * @return the code points.
     */
    @Benchmark
    public int[] alternatingTypesAscii(final Rotation rotation) {
        return StringUtils.toCodePoints(rotation.next(ascii));
    }

    /**
     * Converts a mix of BMP and supplementary characters, alternating sequence types between calls.
     *
     * @param rotation the input rotation.
     * @return the code points.
     */
    @Benchmark
    public int[] alternatingTypesMixed(final Rotation rotation) {
        return StringUtils.toCodePoints(rotation.next(mixed));
    }

    /**
     * Prepares the inputs outside the measured operation.
     */
    @Setup
    public void setup() {
        ascii = sequences(StringUtils.repeat("abcd", blocks));
        mixed = sequences(StringUtils.repeat("ab\uD83D\uDE00", blocks));
        supplementary = StringUtils.repeat("\uD83D\uDE00\uD800\uDC00", blocks);
    }

    /**
     * Converts a String containing only supplementary characters.
     *
     * @return the code points.
     */
    @Benchmark
    public int[] supplementaryString() {
        return StringUtils.toCodePoints(supplementary);
    }
}
