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
 * Benchmarks {@link StringUtils#capitalize(String)} and {@link StringUtils#uncapitalize(String)} for changed and unchanged inputs.
 *
 * <p>
 * Run with {@code -prof gc} to compare allocation per operation as well as execution time across revisions.
 * </p>
 */
@BenchmarkMode(Mode.AverageTime)
@OutputTimeUnit(TimeUnit.NANOSECONDS)
@State(Scope.Thread)
@Fork(2)
@Warmup(iterations = 3, time = 1)
@Measurement(iterations = 5, time = 1)
public class StringUtilsCapitalizeBenchmark {

    /**
     * The type of letter used to build the input.
     */
    @Param({ "ASCII", "BMP", "SUPPLEMENTARY" })
    public String alphabet;

    /**
     * The input length in Unicode code points.
     */
    @Param({ "1", "16", "4096" })
    public int length;

    private String lowerCase;
    private String titleCase;

    /**
     * Capitalizes a lowercase input.
     *
     * @return the capitalized String.
     */
    @Benchmark
    public String capitalize() {
        return StringUtils.capitalize(lowerCase);
    }

    /**
     * Capitalizes an already capitalized input.
     *
     * @return the original String.
     */
    @Benchmark
    public String capitalizeUnchanged() {
        return StringUtils.capitalize(titleCase);
    }

    /**
     * Prepares inputs that differ only in the case of the first code point.
     */
    @Setup
    public void setup() {
        final String lower;
        final String title;
        switch (alphabet) {
        case "ASCII":
            lower = "a";
            title = "A";
            break;
        case "BMP":
            lower = "\u01C9";
            title = "\u01C8";
            break;
        case "SUPPLEMENTARY":
            lower = "\uD801\uDC28";
            title = "\uD801\uDC00";
            break;
        default:
            throw new IllegalArgumentException(alphabet);
        }
        final String suffix = StringUtils.repeat(lower, length - 1);
        lowerCase = lower + suffix;
        titleCase = title + suffix;
    }

    /**
     * Uncapitalizes a title case input.
     *
     * @return the uncapitalized String.
     */
    @Benchmark
    public String uncapitalize() {
        return StringUtils.uncapitalize(titleCase);
    }

    /**
     * Uncapitalizes an already lowercase input.
     *
     * @return the original String.
     */
    @Benchmark
    public String uncapitalizeUnchanged() {
        return StringUtils.uncapitalize(lowerCase);
    }
}
