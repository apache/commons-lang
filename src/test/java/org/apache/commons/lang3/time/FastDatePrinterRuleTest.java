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
package org.apache.commons.lang3.time;

import static org.apache.commons.lang3.LangAssertions.assertIllegalArgumentException;
import static org.junit.jupiter.api.Assertions.assertEquals;

import java.util.Calendar;
import java.util.Locale;

import org.apache.commons.lang3.AbstractLangTest;
import org.junit.jupiter.api.Test;

/**
 * Tests how {@link FastDatePrinter} builds formatting rules.
 */
class FastDatePrinterRuleTest extends AbstractLangTest {

    /**
     * Tests that an empty token ends the pattern and preserves the preceding month-only rule.
     */
    @Test
    void testParseTokenStopsAtEmptyToken() {
        // Russian distinguishes a standalone month from a month followed by a day.
        final Locale locale = Locale.forLanguageTag("ru");
        final FastDatePrinter printer = new FastDatePrinter("MMMM!dd", TimeZones.GMT, locale) {
            private static final long serialVersionUID = 1L;

            @Override
            protected String parseToken(final String pattern, final int[] indexRef) {
                return pattern.charAt(indexRef[0]) == '!' ? "" : super.parseToken(pattern, indexRef);
            }
        };
        final FastDatePrinter monthOnly = new FastDatePrinter("MMMM", TimeZones.GMT, locale);
        assertEquals(monthOnly.format(0L), printer.format(0L));
    }

    /**
     * Tests the three numeric padding rules and rejects nonpositive widths.
     */
    @Test
    void testSelectNumberRulePadding() {
        final FastDatePrinter printer = new FastDatePrinter("d dd ddd", TimeZones.GMT, Locale.US);
        assertEquals("1 01 001", printer.format(0L));
        assertIllegalArgumentException(() -> printer.selectNumberRule(Calendar.DAY_OF_MONTH, 0));
        assertIllegalArgumentException(() -> printer.selectNumberRule(Calendar.DAY_OF_MONTH, -1));
    }
}
