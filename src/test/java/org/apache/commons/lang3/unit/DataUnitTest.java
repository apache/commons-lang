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

import static org.junit.jupiter.api.Assertions.assertEquals;

import org.apache.commons.lang3.AbstractLangTest;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;

/**
 * Tests {@link DataUnit}.
 */
class DataUnitTest extends AbstractLangTest {

    @ParameterizedTest
    @CsvSource({
        "BYTES, 1, B",
        "KILOBYTES, 1000, kB",
        "MEGABYTES, 1000000, MB",
        "GIGABYTES, 1000000000, GB",
        "TERABYTES, 1000000000000, TB",
        "PETABYTES, 1000000000000000, PB",
        "EXABYTES, 1000000000000000000, EB",
        "KIBIBYTES, 1024, KiB",
        "MEBIBYTES, 1048576, MiB",
        "GIBIBYTES, 1073741824, GiB",
        "TEBIBYTES, 1099511627776, TiB",
        "PEBIBYTES, 1125899906842624, PiB",
        "EXBIBYTES, 1152921504606846976, EiB"
    })
    void testUnits(final DataUnit unit, final long bytes, final String symbol) {
        assertEquals(bytes, unit.getBytes());
        assertEquals(symbol, unit.getSymbol());
    }
}
