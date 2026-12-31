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
 * Benchmarks {@link StringUtils#swapCase(String)} for different alphabets and positions of the first case change.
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
public class StringUtilsSwapCaseBenchmark {

    /**
     * The input length in Unicode code points.
     */
    @Param({ "1", "16", "4096" })
    public int length;

    /**
     * The input content. FIRST and LAST place a single letter at the start or end of a sequence of digits.
     */
    @Param({ "DIGITS", "EMOJI", "CJK", "CJK_MIXED", "FIRST", "LAST", "ASCII", "ASCII_UPPER", "MIXED", "LATIN1_LOWER", "LATIN1_UPPER", "LATIN1_MIXED",
            "LATIN_EXTENDED_UPPER", "FRENCH", "FRENCH_UPPER", "GERMAN", "GREEK", "GREEK_UPPER", "GREEK_LOWER", "RUSSIAN", "RUSSIAN_UPPER", "RUSSIAN_LOWER",
            "BMP", "MIXED_SCRIPTS", "MIXED_SCRIPTS_LOWER", "MIXED_SCRIPTS_ALTERNATING", "CASED_SYMBOLS", "SUPPLEMENTARY", "SUPPLEMENTARY_UPPER",
            "SUPPLEMENTARY_MIXED" })
    public String content;

    private String input;

    /**
     * Constructs a benchmark state.
     */
    public StringUtilsSwapCaseBenchmark() {
        // Empty.
    }

    /**
     * Prepares the input outside the measured operation.
     */
    @Setup
    public void setup() {
        switch (content) {
        case "DIGITS":
            input = StringUtils.repeat('1', length);
            break;
        case "EMOJI":
            input = StringUtils.repeat("\uD83D\uDE00", length);
            break;
        case "CJK":
            input = StringUtils.rightPad("", length, "春夏秋冬");
            break;
        case "CJK_MIXED":
            input = StringUtils.rightPad("", length, "春Spring夏Summer秋Autumn冬Winter");
            break;
        case "FIRST":
            input = StringUtils.rightPad("a", length, '1');
            break;
        case "LAST":
            input = StringUtils.leftPad("a", length, '1');
            break;
        case "ASCII":
            input = StringUtils.repeat('a', length);
            break;
        case "ASCII_UPPER":
            input = StringUtils.repeat('A', length);
            break;
        case "MIXED":
            input = StringUtils.rightPad("", length, "The dog has a BONE. ");
            break;
        case "LATIN1_LOWER":
            input = StringUtils.repeat('é', length);
            break;
        case "LATIN1_UPPER":
            input = StringUtils.repeat('É', length);
            break;
        case "LATIN1_MIXED":
            input = StringUtils.rightPad("", length, "àÁéÖèÑ");
            break;
        case "LATIN_EXTENDED_UPPER":
            input = StringUtils.rightPad("", length, "ĄČĘĖĮŠŲŪŽ");
            break;
        case "FRENCH":
            input = StringUtils.rightPad("", length, "Élèves déjà âgés ");
            break;
        case "FRENCH_UPPER":
            input = StringUtils.rightPad("", length, "ÉLÈVES DÉJÀ ÂGÉS ");
            break;
        case "GERMAN":
            input = StringUtils.rightPad("", length, "Straße für Grüße ");
            break;
        case "GREEK":
            input = StringUtils.rightPad("", length, "Καλημέρα κόσμε! ");
            break;
        case "GREEK_UPPER":
            input = StringUtils.rightPad("", length, "ΚΑΛΗΜΈΡΑ ΚΌΣΜΕ! ");
            break;
        case "GREEK_LOWER":
            input = StringUtils.rightPad("", length, "καλημέρα κόσμε! ");
            break;
        case "RUSSIAN":
            input = StringUtils.rightPad("", length, "Привет, друзья! ");
            break;
        case "RUSSIAN_UPPER":
            input = StringUtils.rightPad("", length, "ПРИВЕТ, ДРУЗЬЯ! ");
            break;
        case "RUSSIAN_LOWER":
            input = StringUtils.rightPad("", length, "привет, друзья! ");
            break;
        case "BMP":
            input = StringUtils.rightPad("", length, "\u01C8\u01C9");
            break;
        case "MIXED_SCRIPTS":
            // Alternate uppercase Latin and Cyrillic letters.
            input = StringUtils.rightPad("", length, "\u0100\u0400");
            break;
        case "MIXED_SCRIPTS_LOWER":
            input = StringUtils.rightPad("", length, "\u0101\u0450");
            break;
        case "MIXED_SCRIPTS_ALTERNATING":
            input = StringUtils.rightPad("", length, "\u0100\u0450\u0102\u0451");
            break;
        case "CASED_SYMBOLS":
            input = StringUtils.rightPad("", length, "\u2160\u2170\u24B6\u24D0");
            break;
        case "SUPPLEMENTARY":
            input = StringUtils.repeat("\uD801\uDC28", length);
            break;
        case "SUPPLEMENTARY_UPPER":
            input = StringUtils.repeat("\uD801\uDC00", length);
            break;
        case "SUPPLEMENTARY_MIXED":
            // Alternate the 34 Adlam letters in lower and upper case. Use Deseret on JDKs without Adlam case mappings.
            final int firstUpper = Character.isUpperCase(0x1E900) ? 0x1E900 : 0x10400;
            final int firstLower = Character.toLowerCase(firstUpper);
            final StringBuilder builder = new StringBuilder(2 * length);
            for (int i = 0; i < length; i++) {
                builder.appendCodePoint(((i & 1) == 0 ? firstLower : firstUpper) + i % 34);
            }
            input = builder.toString();
            break;
        default:
            throw new IllegalArgumentException(content);
        }
    }

    /**
     * Swaps the case of the input.
     *
     * @return the resulting String.
     */
    @Benchmark
    public String swapCase() {
        return StringUtils.swapCase(input);
    }
}
