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
 * Benchmarks {@link StringUtils#replaceChars(String, String, String)} with a single input character and varying search Strings.
 *
 * <p>
 * Deletion isolates the cost of finding the match. Replacement also traverses the mapping to find the corresponding replacement character.
 * </p>
 */
@BenchmarkMode(Mode.AverageTime)
@OutputTimeUnit(TimeUnit.NANOSECONDS)
@State(Scope.Thread)
@Fork(2)
@Warmup(iterations = 3, time = 1)
@Measurement(iterations = 5, time = 1)
public class StringUtilsReplaceCharsBenchmark {

    /**
     * The number of characters in the search String.
     */
    @Param({ "16", "4096" })
    public int searchLength;

    /**
     * The position of the input character in the search String.
     */
    @Param({ "NONE", "FIRST", "LAST" })
    public String matchPosition;

    private String input;
    private String replaceChars;
    private String searchChars;

    /**
     * Deletes the input character if it is present in the search String.
     *
     * @return the resulting String.
     */
    @Benchmark
    public String delete() {
        return StringUtils.replaceChars(input, searchChars, null);
    }

    /**
     * Replaces the input character if it is present in the search String.
     *
     * @return the resulting String.
     */
    @Benchmark
    public String replace() {
        return StringUtils.replaceChars(input, searchChars, replaceChars);
    }

    /**
     * Prepares a search String of distinct BMP characters and a replacement for every position.
     */
    @Setup
    public void setup() {
        input = "z";
        final char[] search = new char[searchLength];
        for (int i = 0; i < searchLength; i++) {
            search[i] = (char) ('\u0100' + i);
        }
        switch (matchPosition) {
        case "NONE":
            break;
        case "FIRST":
            search[0] = input.charAt(0);
            break;
        case "LAST":
            search[searchLength - 1] = input.charAt(0);
            break;
        default:
            throw new IllegalArgumentException(matchPosition);
        }
        searchChars = new String(search);
        replaceChars = StringUtils.repeat('_', searchLength);
    }
}
