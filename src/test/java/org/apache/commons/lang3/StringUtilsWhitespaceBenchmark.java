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

import java.util.Arrays;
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
 * Benchmarks {@link StringUtils#deleteWhitespace(String)} and {@link StringUtils#replaceChars(String, String, String)} on the same inputs.
 *
 * <p>
 * Run with {@code -prof gc} to compare allocations and execution time for different positions and frequencies of matches.
 * </p>
 */
@BenchmarkMode(Mode.AverageTime)
@OutputTimeUnit(TimeUnit.NANOSECONDS)
@State(Scope.Thread)
@Fork(2)
@Warmup(iterations = 3, time = 1)
@Measurement(iterations = 5, time = 1)
public class StringUtilsWhitespaceBenchmark {

    /**
     * The input length in characters.
     */
    @Param({ "16", "4096" })
    public int length;

    /**
     * The positions of the spaces in the input.
     */
    @Param({ "NONE", "FIRST", "LAST", "ALTERNATING", "ALL" })
    public String matches;

    private String input;

    /**
     * Deletes whitespace from the input.
     *
     * @return the resulting String.
     */
    @Benchmark
    public String deleteWhitespace() {
        return StringUtils.deleteWhitespace(input);
    }

    /**
     * Replaces spaces with underscores.
     *
     * @return the resulting String.
     */
    @Benchmark
    public String replaceChars() {
        return StringUtils.replaceChars(input, " ", "_");
    }

    /**
     * Deletes matches using a search String with multiple characters.
     *
     * @return the resulting String.
     */
    @Benchmark
    public String replaceCharsDelete() {
        return StringUtils.replaceChars(input, "\t ", null);
    }

    /**
     * Prepares the input outside the measured operations.
     */
    @Setup
    public void setup() {
        final char[] chars = new char[length];
        Arrays.fill(chars, 'a');
        switch (matches) {
        case "NONE":
            break;
        case "FIRST":
            chars[0] = ' ';
            break;
        case "LAST":
            chars[length - 1] = ' ';
            break;
        case "ALTERNATING":
            for (int i = 0; i < length; i += 2) {
                chars[i] = ' ';
            }
            break;
        case "ALL":
            Arrays.fill(chars, ' ');
            break;
        default:
            throw new IllegalArgumentException(matches);
        }
        input = new String(chars);
    }
}
