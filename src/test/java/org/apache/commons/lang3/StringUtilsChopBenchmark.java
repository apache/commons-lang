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
 * Benchmarks {@link StringUtils#chop(String)} with different endings and prefix lengths.
 *
 * <p>
 * Run with {@code -prof gc} to compare the allocation cost of removing a trailing CRLF with that of removing a single code point.
 * </p>
 */
@BenchmarkMode(Mode.AverageTime)
@OutputTimeUnit(TimeUnit.NANOSECONDS)
@State(Scope.Thread)
@Fork(2)
@Warmup(iterations = 3, time = 1)
@Measurement(iterations = 5, time = 1)
public class StringUtilsChopBenchmark {

    /**
     * The ending to remove from each input.
     */
    @Param({ "CHAR", "CR", "LF", "CRLF", "SUPPLEMENTARY" })
    public String ending;

    /**
     * The number of characters retained by chop.
     */
    @Param({ "16", "4096" })
    public int prefixLength;

    private String asciiInput;
    private String nonLatin1Input;

    /**
     * Removes the ending from a String with an ASCII prefix.
     *
     * @return the retained prefix.
     */
    @Benchmark
    public String asciiPrefix() {
        return StringUtils.chop(asciiInput);
    }

    /**
     * Removes the ending from a String with a prefix outside Latin-1.
     *
     * @return the retained prefix.
     */
    @Benchmark
    public String nonLatin1Prefix() {
        return StringUtils.chop(nonLatin1Input);
    }

    /**
     * Prepares the inputs outside the measured operations.
     */
    @Setup
    public void setup() {
        final String suffix;
        switch (ending) {
        case "CHAR":
            suffix = "x";
            break;
        case "CR":
            suffix = "\r";
            break;
        case "LF":
            suffix = "\n";
            break;
        case "CRLF":
            suffix = "\r\n";
            break;
        case "SUPPLEMENTARY":
            suffix = "\uD83D\uDE00";
            break;
        default:
            throw new IllegalArgumentException(ending);
        }
        asciiInput = StringUtils.repeat('a', prefixLength) + suffix;
        nonLatin1Input = StringUtils.repeat('\u0100', prefixLength) + suffix;
    }
}
