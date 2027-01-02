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
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNotSame;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.junit.jupiter.api.Assertions.fail;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;

import java.text.DateFormat;
import java.text.FieldPosition;
import java.text.Format;
import java.text.ParseException;
import java.text.ParsePosition;
import java.text.SimpleDateFormat;
import java.time.Instant;
import java.time.LocalDate;
import java.time.ZoneId;
import java.time.format.DateTimeFormatter;
import java.util.Calendar;
import java.util.Date;
import java.util.Locale;
import java.util.SimpleTimeZone;
import java.util.TimeZone;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicLongArray;

import org.apache.commons.lang3.AbstractLangTest;
import org.junit.jupiter.api.Test;
import org.junitpioneer.jupiter.DefaultLocale;
import org.junitpioneer.jupiter.DefaultTimeZone;
import org.junitpioneer.jupiter.ReadsDefaultLocale;
import org.junitpioneer.jupiter.ReadsDefaultTimeZone;
import org.mockito.MockedStatic;

/**
 * Tests {@link FastDateFormat}.
 */
class FastDateFormatTest extends AbstractLangTest {

    private static final String ISO_8601_DATE_FORMAT = "yyyy-MM-dd'T'HH:mm:ssZZ";

    private static final int NTHREADS = 10;

    private static final int NROUNDS = 10000;

    final Locale FINNISH = Locale.forLanguageTag("fi");
    final Locale HUNGARIAN = Locale.forLanguageTag("hu");

    private void assertCalendar(final TimeZone expectedTimeZone, final Date expectedDate, final Calendar actual) {
        assertSame(expectedTimeZone, actual.getTimeZone());
        // Calendar.getTime() returns a new Date in Java 8.
        assertEquals(expectedDate, actual.getTime());
    }

    private AtomicLongArray measureTime(final Format printer, final Format parser) throws InterruptedException {
        final ExecutorService pool = Executors.newFixedThreadPool(NTHREADS);
        final AtomicInteger failures = new AtomicInteger();
        final AtomicLongArray totalElapsed = new AtomicLongArray(2);
        try {
            for (int i = 0; i < NTHREADS; ++i) {
                pool.submit(() -> {
                    for (int j = 0; j < NROUNDS; ++j) {
                        try {
                            final Date date = new Date();

                            final long t0Millis = System.currentTimeMillis();
                            final String formattedDate = printer.format(date);
                            totalElapsed.addAndGet(0, System.currentTimeMillis() - t0Millis);

                            final long t1Millis = System.currentTimeMillis();
                            final Object pd = parser.parseObject(formattedDate);
                            totalElapsed.addAndGet(1, System.currentTimeMillis() - t1Millis);

                            if (!date.equals(pd)) {
                                failures.incrementAndGet();
                            }
                        } catch (final Exception e) {
                            failures.incrementAndGet();
                            e.printStackTrace();
                        }
                    }
                });
            }
        } finally {
            pool.shutdown();
            // depending on the performance of the machine used to run the parsing,
            // the tests can run for a while. It should however complete within
            // 30 seconds. Might need increase on very slow machines.
            if (!pool.awaitTermination(30, TimeUnit.SECONDS)) {
                pool.shutdownNow();
                fail("did not complete tasks");
            }
        }
        assertEquals(0, failures.get());
        return totalElapsed;
    }

    @DefaultLocale(language = "en", country = "US")
    @Test
    void test_changeDefault_Locale_DateInstance() {
        final FastDateFormat format1 = FastDateFormat.getDateInstance(FastDateFormat.FULL, Locale.GERMANY);
        final FastDateFormat format2 = FastDateFormat.getDateInstance(FastDateFormat.FULL);
        Locale.setDefault(Locale.GERMANY);
        final FastDateFormat format3 = FastDateFormat.getDateInstance(FastDateFormat.FULL);

        assertSame(Locale.GERMANY, format1.getLocale());
        assertEquals(Locale.US, format2.getLocale());
        assertSame(Locale.GERMANY, format3.getLocale());
        assertNotSame(format1, format2);
        assertNotSame(format2, format3);
    }

    @DefaultLocale(language = "en", country = "US")
    @Test
    void test_changeDefault_Locale_DateTimeInstance() {
        final FastDateFormat format1 = FastDateFormat.getDateTimeInstance(FastDateFormat.FULL, FastDateFormat.FULL, Locale.GERMANY);
        final FastDateFormat format2 = FastDateFormat.getDateTimeInstance(FastDateFormat.FULL, FastDateFormat.FULL);
        Locale.setDefault(Locale.GERMANY);
        final FastDateFormat format3 = FastDateFormat.getDateTimeInstance(FastDateFormat.FULL, FastDateFormat.FULL);

        assertSame(Locale.GERMANY, format1.getLocale());
        assertEquals(Locale.US, format2.getLocale());
        assertSame(Locale.GERMANY, format3.getLocale());
        assertNotSame(format1, format2);
        assertNotSame(format2, format3);
    }

    /*
     * Only the cache methods need to be tested here.
     * The print methods are tested by {@link FastDateFormat_PrinterTest}
     * and the parse methods are tested by {@link FastDateFormat_ParserTest}
     */
    @Test
    void test_getInstance() {
        final FastDateFormat format1 = FastDateFormat.getInstance();
        final FastDateFormat format2 = FastDateFormat.getInstance();
        assertSame(format1, format2);
    }

    @Test
    void test_getInstance_String() {
        final FastDateFormat format1 = FastDateFormat.getInstance("MM/DD/yyyy");
        final FastDateFormat format2 = FastDateFormat.getInstance("MM-DD-yyyy");
        final FastDateFormat format3 = FastDateFormat.getInstance("MM-DD-yyyy");
        assertNotSame(format1, format2);
        assertSame(format2, format3);
        assertEquals("MM/DD/yyyy", format1.getPattern());
        assertEquals(TimeZone.getDefault(), format1.getTimeZone());
        assertEquals(TimeZone.getDefault(), format2.getTimeZone());
        assertNotNull(FastDateFormat.getInstance("yyyy-MM-dd'T'HH:mm:ssZ"));
    }

    @DefaultLocale(language = "en", country = "US")
    @Test
    void test_getInstance_String_Locale() {
        final FastDateFormat format1 = FastDateFormat.getInstance("MM/DD/yyyy", Locale.GERMANY);
        final FastDateFormat format2 = FastDateFormat.getInstance("MM/DD/yyyy");
        final FastDateFormat format3 = FastDateFormat.getInstance("MM/DD/yyyy", Locale.GERMANY);

        assertNotSame(format1, format2);
        assertSame(format1, format3);
        assertEquals(Locale.GERMANY, format1.getLocale());
    }

    @DefaultLocale(language = "en", country = "US")
    @DefaultTimeZone("America/New_York")
    @Test
    void test_getInstance_String_TimeZone() {

        final FastDateFormat format1 = FastDateFormat.getInstance("MM/DD/yyyy",
                TimeZones.getTimeZone("Atlantic/Reykjavik"));
        final FastDateFormat format2 = FastDateFormat.getInstance("MM/DD/yyyy");
        final FastDateFormat format3 = FastDateFormat.getInstance("MM/DD/yyyy", TimeZone.getDefault());
        final FastDateFormat format4 = FastDateFormat.getInstance("MM/DD/yyyy", TimeZone.getDefault());
        final FastDateFormat format5 = FastDateFormat.getInstance("MM-DD-yyyy", TimeZone.getDefault());
        final FastDateFormat format6 = FastDateFormat.getInstance("MM-DD-yyyy");

        assertNotSame(format1, format2);
        assertEquals(TimeZones.getTimeZone("Atlantic/Reykjavik"), format1.getTimeZone());
        assertEquals(TimeZone.getDefault(), format2.getTimeZone());
        assertSame(format3, format4);
        assertNotSame(format3, format5);
        assertNotSame(format4, format6);
    }

    @DefaultLocale(language = "en", country = "US")
    @DefaultTimeZone("America/New_York")
    @Test
    void test_getInstance_String_TimeZone_Locale() {
        final FastDateFormat format1 = FastDateFormat.getInstance("MM/DD/yyyy",
                TimeZones.getTimeZone("Atlantic/Reykjavik"), Locale.GERMANY);
        final FastDateFormat format2 = FastDateFormat.getInstance("MM/DD/yyyy", Locale.GERMANY);
        final FastDateFormat format3 = FastDateFormat.getInstance("MM/DD/yyyy",
                TimeZone.getDefault(), Locale.GERMANY);

        assertNotSame(format1, format2);
        assertEquals(TimeZones.getTimeZone("Atlantic/Reykjavik"), format1.getTimeZone());
        assertEquals(TimeZone.getDefault(), format2.getTimeZone());
        assertEquals(TimeZone.getDefault(), format3.getTimeZone());
        assertEquals(Locale.GERMANY, format1.getLocale());
        assertEquals(Locale.GERMANY, format2.getLocale());
        assertEquals(Locale.GERMANY, format3.getLocale());
    }

    /**
     * The instance cache is bounded: once it reaches its size limit, it is flushed rather than
     * growing without bound per distinct pattern.
     */
    @Test
    void test_instanceCacheIsBounded() {
        FastDateFormat.clear();
        final FastDateFormat first = FastDateFormat.getInstance("yyyy-MM-dd");
        assertSame(first, FastDateFormat.getInstance("yyyy-MM-dd"));
        // Exceed the cache bound with distinct patterns; the cache must flush, not grow forever.
        for (int i = 0; i <= AbstractFormatCache.MAX_CACHE_SIZE; i++) {
            FastDateFormat.getInstance("'p" + i + "'yyyy");
        }
        assertNotSame(first, FastDateFormat.getInstance("yyyy-MM-dd"), "Cache was not flushed at its bound");
        FastDateFormat.clear();
    }

    /**
     * Tests the public cache-flush entry point.
     */
    @Test
    void test_publicClearCache() {
        final FastDateFormat format1 = FastDateFormat.getInstance("yyyy-MM-dd'T'HH");
        assertSame(format1, FastDateFormat.getInstance("yyyy-MM-dd'T'HH"));
        FastDateFormat.clear();
        final FastDateFormat format2 = FastDateFormat.getInstance("yyyy-MM-dd'T'HH");
        assertNotSame(format1, format2);
        assertEquals(format1, format2);
    }

    @Test
    @ReadsDefaultLocale
    @ReadsDefaultTimeZone
    void testCheckDefaults() {
        final FastDateFormat format = FastDateFormat.getInstance();
        final FastDateFormat medium = FastDateFormat.getDateTimeInstance(FastDateFormat.SHORT, FastDateFormat.SHORT);
        assertEquals(medium, format);
        final SimpleDateFormat sdf = new SimpleDateFormat();
        assertEquals(sdf.toPattern(), format.getPattern());
        assertEquals(Locale.getDefault(), format.getLocale());
        assertEquals(TimeZone.getDefault(), format.getTimeZone());
    }

    @Test
    void testCheckDifferingStyles() {
        final FastDateFormat shortShort = FastDateFormat.getDateTimeInstance(FastDateFormat.SHORT, FastDateFormat.SHORT, Locale.US);
        final FastDateFormat shortLong = FastDateFormat.getDateTimeInstance(FastDateFormat.SHORT, FastDateFormat.LONG, Locale.US);
        final FastDateFormat longShort = FastDateFormat.getDateTimeInstance(FastDateFormat.LONG, FastDateFormat.SHORT, Locale.US);
        final FastDateFormat longLong = FastDateFormat.getDateTimeInstance(FastDateFormat.LONG, FastDateFormat.LONG, Locale.US);

        assertNotEquals(shortShort, shortLong);
        assertNotEquals(shortShort, longShort);
        assertNotEquals(shortShort, longLong);
        assertNotEquals(shortLong, longShort);
        assertNotEquals(shortLong, longLong);
        assertNotEquals(longShort, longLong);
    }

    @Test
    @DefaultLocale(language = "fr", country = "FR")
    void testConstructorNullLocale() throws ParseException {
        final String pattern = "dd MMMM yyyy";
        final Date date = new Date(0);
        for (final FastDateFormat format : new FastDateFormat[] {
                new FastDateFormat(pattern, TimeZones.GMT, null),
                new FastDateFormat(pattern, TimeZones.GMT, null, date) }) {
            assertEquals(Locale.FRANCE, format.getLocale());
            assertEquals("01 janvier 1970", format.format(date));
            assertEquals(date, format.parse("01 janvier 1970"));
        }
    }

    @Test
    @ReadsDefaultLocale
    @ReadsDefaultTimeZone
    void testDateDefaults() {
        assertEquals(FastDateFormat.getDateInstance(FastDateFormat.LONG, Locale.CANADA),
                FastDateFormat.getDateInstance(FastDateFormat.LONG, TimeZone.getDefault(), Locale.CANADA));
        assertEquals(FastDateFormat.getDateInstance(FastDateFormat.LONG, TimeZones.getTimeZone("America/New_York")),
                FastDateFormat.getDateInstance(FastDateFormat.LONG, TimeZones.getTimeZone("America/New_York"), Locale.getDefault()));
        assertEquals(FastDateFormat.getDateInstance(FastDateFormat.LONG),
                FastDateFormat.getDateInstance(FastDateFormat.LONG, TimeZone.getDefault(), Locale.getDefault()));
    }

    /**
     * Tests that a formatted era parses back when the locale's calendar is not Gregorian.
     */
    @Test
    void testEraRoundTripNonGregorianCalendar() throws ParseException {
        final Calendar cal = Calendar.getInstance(TimeZones.GMT, Locale.US);
        cal.clear();
        cal.set(2024, Calendar.MAY, 1);
        final Date date = cal.getTime();
        for (final Locale locale : new Locale[] { new Locale("th", "TH"), new Locale("ja", "JP", "JP") }) {
            final FastDateFormat format = FastDateFormat.getInstance("G yyyy-MM-dd", TimeZones.GMT, locale);
            assertEquals(date, format.parse(format.format(date)), locale::toString);
        }
    }

    /**
     * Pre-patch: UnsupportedOperationException when formatting a Japanese Imperial
     * <p>
     * Calendar with 'Y' (week-year) pattern. Post-patch: falls back to Calendar.YEAR and formats successfully.
     * </p>
     * <p>
     * Also test that a regular Gregorian calendar works fine with YYYY.
     * </p>
     */
    @Test
    void testGregorianCalendarWeekYearWorks() {
        final Calendar cal = Calendar.getInstance();
        final FastDateFormat fdp = FastDateFormat.getInstance("YYYY-MM-dd");
        assertNotNull(fdp.format(cal), "Formatting Gregorian Calendar with YYYY pattern should always work");
    }

    /**
     * Pre-patch: UnsupportedOperationException when formatting a Japanese Imperial Calendar with 'Y' (week-year) pattern.
     * <p>
     * Post-patch: falls back to Calendar.YEAR and formats successfully.
     * </p>
     */
    @Test
    void testJapaneseImperialCalendarWeekYearDoesNotThrow() {
        final Locale japaneseImperial = new Locale("ja", "JP", "JP");
        final Calendar japaneseCal = Calendar.getInstance(japaneseImperial);
        final FastDateFormat fdp = FastDateFormat.getInstance("YYYY-MM-dd");
        assertNotNull(fdp.format(japaneseCal), "Formatting JapaneseImperialCalendar with YYYY pattern must not throw UnsupportedOperationException");
    }

    @Test
    void testLang1152() {
        final TimeZone utc = FastTimeZone.getGmtTimeZone();
        final Date date = new Date(Long.MAX_VALUE);

        String dateAsString = FastDateFormat.getInstance("yyyy-MM-dd", utc, Locale.US).format(date);
        assertEquals("292278994-08-17", dateAsString);

        dateAsString = FastDateFormat.getInstance("dd/MM/yyyy", utc, Locale.US).format(date);
        assertEquals("17/08/292278994", dateAsString);
    }
    @Test
    void testLang1267() {
        FastDateFormat.getInstance("yyyy-MM-dd'T'HH:mm:ss.SSSXXX");
    }

    @Test
    void testLang1641() {
        assertSame(FastDateFormat.getInstance(ISO_8601_DATE_FORMAT), FastDateFormat.getInstance(ISO_8601_DATE_FORMAT));
        // commons-lang's GMT TimeZone
        assertSame(FastDateFormat.getInstance(ISO_8601_DATE_FORMAT, FastTimeZone.getGmtTimeZone()),
                FastDateFormat.getInstance(ISO_8601_DATE_FORMAT, FastTimeZone.getGmtTimeZone()));
        // default TimeZone
        assertSame(FastDateFormat.getInstance(ISO_8601_DATE_FORMAT, TimeZone.getDefault()),
                FastDateFormat.getInstance(ISO_8601_DATE_FORMAT, TimeZone.getDefault()));
        // TimeZones that are identical in every way except ID
        assertNotSame(FastDateFormat.getInstance(ISO_8601_DATE_FORMAT, TimeZones.getTimeZone("Australia/Broken_Hill")),
                FastDateFormat.getInstance(ISO_8601_DATE_FORMAT, TimeZones.getTimeZone("Australia/Yancowinna")));
    }

    /**
     * See LANG-1791 https://issues.apache.org/jira/browse/LANG-1791.
     */
    @Test
    @DefaultTimeZone("America/Toronto")
    void testLang1791() {
        final Instant now = Instant.now();
        final String pattern = "yyyyMMddHH";
        final FastDateFormat gmtFormatter = FastDateFormat.getInstance(pattern, TimeZones.GMT);
        final Calendar gmtCal = Calendar.getInstance(TimeZones.GMT);
        final TimeZone timeZone = gmtCal.getTimeZone();
        final Date date = gmtCal.getTime();
        final String gmtString = gmtFormatter.format(gmtCal);
        // Asserts formatting doesn't edit the given Calendar
        assertCalendar(timeZone, date, gmtCal);
        assertEquals(DateTimeFormatter.ofPattern(pattern).withZone(ZoneId.of("GMT")).format(now), gmtString);
        final FastDateFormat defaultFormatter = FastDateFormat.getInstance(pattern);
        final String defaultString = defaultFormatter.format(gmtCal);
        // Asserts formatting doesn't edit the given Calendar
        assertCalendar(timeZone, date, gmtCal);
        assertEquals(DateTimeFormatter.ofPattern(pattern).withZone(ZoneId.systemDefault()).format(now), defaultString);
    }

    /**
     * According to LANG-954 (https://issues.apache.org/jira/browse/LANG-954) this is broken in Android 2.1.
     */
    @Test
    void testLang954() {
        final String pattern = "yyyy-MM-dd'T'";
        FastDateFormat.getInstance(pattern);
    }

    /**
     * Tests the length estimate for numeric patterns, including a single year letter that expands to four digits.
     */
    @Test
    void testMaxLengthEstimate() {
        final String pattern = "yyyy-MM-dd";
        assertEquals(pattern.length(), FastDateFormat.getInstance(pattern, TimeZones.GMT, Locale.US).getMaxLengthEstimate());
        for (final String shortYearPattern : new String[] { "y-MM-dd", "y-MM-dd HH:mm:ss" }) {
            final FastDateFormat format = FastDateFormat.getInstance(shortYearPattern, TimeZones.GMT, Locale.US);
            assertTrue(format.getMaxLengthEstimate() >= format.format(0L).length(), shortYearPattern);
        }
    }

    /**
     * Tests [LANG-1767] FastDateFormat.parse can not recognize "CEST" Timezone.
     *
     * @throws ParseException Thrown if an operation in the test fails.
     */
    @Test
    void testParseCentralEuropeanSummerTime() throws ParseException {
        assertNotNull(FastDateFormat.getInstance("dd.MM.yyyy HH:mm:ss", Locale.GERMANY).parse("26.10.2014 02:00:00"));
        assertNotNull(FastDateFormat.getInstance("dd.MM.yyyy HH:mm:ss z", Locale.US).parse("26.10.2014 02:00:00 CEST"));
        assertNotNull(FastDateFormat.getInstance("dd.MM.yyyy HH:mm:ss z", Locale.GERMANY).parse("26.10.2014 02:00:00 MESZ"));
    }

    @Test
    void testParseSync() throws InterruptedException {
        final String pattern = "yyyy-MM-dd'T'HH:mm:ss.SSS";
        final SimpleDateFormat inner = new SimpleDateFormat(pattern);
        final Format sdf = new Format() {
            private static final long serialVersionUID = 1L;

            @Override
            public StringBuffer format(final Object obj, final StringBuffer toAppendTo, final FieldPosition fieldPosition) {
                synchronized (this) {
                    return inner.format(obj, toAppendTo, fieldPosition);
                }
            }

            @Override
            public Object parseObject(final String source, final ParsePosition pos) {
                synchronized (this) {
                    return inner.parseObject(source, pos);
                }
            }
        };
        final AtomicLongArray sdfTime = measureTime(sdf, sdf);

        final Format fdf = FastDateFormat.getInstance(pattern);
        final AtomicLongArray fdfTime = measureTime(fdf, fdf);

        // System.out.println(">>FastDateFormatTest: FastDatePrinter:"+fdfTime.get(0)+" SimpleDateFormat:"+sdfTime.get(0));
        // System.out.println(">>FastDateFormatTest: FastDateParser:"+fdfTime.get(1)+" SimpleDateFormat:"+sdfTime.get(1));
    }

    /**
     * Tests that a date format without a pattern is reported as an unsupported locale.
     */
    @Test
    void testPatternForStyleNonSimpleDateFormat() {
        final Locale locale = Locale.forLanguageTag("en-US-x-pattern");
        final DateFormat format = mock(DateFormat.class);
        try (MockedStatic<DateFormat> formats = mockStatic(DateFormat.class)) {
            formats.when(() -> DateFormat.getDateInstance(DateFormat.SHORT, locale)).thenReturn(format);
            final IllegalArgumentException exception = assertIllegalArgumentException(
                    () -> FastDateFormat.getDateInstance(DateFormat.SHORT, TimeZones.GMT, locale));
            assertTrue(exception.getMessage().contains(locale.toString()));
        }
    }

    @Test
    @DefaultLocale(language = "fr", country = "FR")
    void testPatternForStyleNullLocale() {
        final Integer style = Integer.valueOf(DateFormat.SHORT);
        assertEquals(((SimpleDateFormat) DateFormat.getDateInstance(DateFormat.SHORT, Locale.FRANCE)).toPattern(),
                AbstractFormatCache.getPatternForStyle(style, null, null));
        assertEquals(((SimpleDateFormat) DateFormat.getTimeInstance(DateFormat.SHORT, Locale.FRANCE)).toPattern(),
                AbstractFormatCache.getPatternForStyle(null, style, null));
        assertEquals(((SimpleDateFormat) DateFormat.getDateTimeInstance(DateFormat.SHORT, DateFormat.SHORT, Locale.FRANCE)).toPattern(),
                AbstractFormatCache.getPatternForStyle(style, style, null));
    }

    /**
     * Tests that pattern keys compare the date style, time style, and locale by value.
     */
    @Test
    void testPatternKeyEquals() {
        final Object key = AbstractFormatCache.newPatternKey(DateFormat.SHORT, DateFormat.LONG, Locale.US);
        final Object equivalent = AbstractFormatCache.newPatternKey(DateFormat.SHORT, DateFormat.LONG, (Locale) Locale.US.clone());
        assertTrue(key.equals(key));
        assertEquals(key, equivalent);
        assertEquals(key.hashCode(), equivalent.hashCode());
        assertFalse(key.equals(null));
        assertNotEquals(key, Locale.US);
        assertNotEquals(key, AbstractFormatCache.newPatternKey(DateFormat.FULL, DateFormat.LONG, Locale.US));
        assertNotEquals(key, AbstractFormatCache.newPatternKey(DateFormat.SHORT, DateFormat.FULL, Locale.US));
        assertNotEquals(key, AbstractFormatCache.newPatternKey(DateFormat.SHORT, DateFormat.LONG, Locale.UK));
        assertNotEquals(key, AbstractFormatCache.newPatternKey(null, DateFormat.LONG, Locale.US));
        assertNotEquals(key, AbstractFormatCache.newPatternKey(DateFormat.SHORT, null, Locale.US));

        // An omitted style and DateFormat.FULL (zero) contribute the same hash code.
        final Object full = AbstractFormatCache.newPatternKey(DateFormat.FULL, DateFormat.FULL, Locale.US);
        assertNotEquals(full, AbstractFormatCache.newPatternKey(null, DateFormat.FULL, Locale.US));
        assertNotEquals(full, AbstractFormatCache.newPatternKey(DateFormat.FULL, null, Locale.US));
    }

    @Test
    void testStandaloneLongMonthForm() {
        final TimeZone utc = FastTimeZone.getGmtTimeZone();
        final Instant testInstant = LocalDate.of(1970, 9, 15).atStartOfDay(ZoneId.of("UTC")).toInstant();
        final Date date = Date.from(testInstant);

        String dateAsString = FastDateFormat.getInstance("yyyy-LLLL-dd", utc, Locale.GERMAN).format(date);
        assertEquals("1970-September-15", dateAsString);

        dateAsString = FastDateFormat.getInstance("yyyy-LLLL-dd", utc, FINNISH).format(date);
        assertEquals("1970-syyskuu-15", dateAsString);

        dateAsString = FastDateFormat.getInstance("yyyy-LLLL-dd", utc, HUNGARIAN).format(date);
        assertEquals("1970-szeptember-15", dateAsString);
    }

    @Test
    void testStandaloneShortMonthForm() {
        final TimeZone utc = FastTimeZone.getGmtTimeZone();
        final Instant testInstant = LocalDate.of(1970, 9, 15).atStartOfDay(ZoneId.of("UTC")).toInstant();
        final Date date = Date.from(testInstant);

        String dateAsString = FastDateFormat.getInstance("yyyy-LLL-dd", utc, Locale.GERMAN).format(date);
        assertEquals("1970-Sep-15", dateAsString);

        dateAsString = FastDateFormat.getInstance("yyyy-LLL-dd", utc, FINNISH).format(date);
        assertEquals("1970-syys-15", dateAsString);

        dateAsString = FastDateFormat.getInstance("yyyy-LLL-dd", utc, HUNGARIAN).format(date);
        assertEquals("1970-szept.-15", dateAsString);
    }

    @Test
    @ReadsDefaultLocale
    @ReadsDefaultTimeZone
    void testTimeDateDefaults() {
        assertEquals(FastDateFormat.getDateTimeInstance(FastDateFormat.LONG, FastDateFormat.MEDIUM, Locale.CANADA),
                FastDateFormat.getDateTimeInstance(FastDateFormat.LONG, FastDateFormat.MEDIUM, TimeZone.getDefault(), Locale.CANADA));
        assertEquals(FastDateFormat.getDateTimeInstance(FastDateFormat.LONG, FastDateFormat.MEDIUM, TimeZones.getTimeZone("America/New_York")),
                FastDateFormat.getDateTimeInstance(FastDateFormat.LONG, FastDateFormat.MEDIUM, TimeZones.getTimeZone("America/New_York"), Locale.getDefault()));
        assertEquals(FastDateFormat.getDateTimeInstance(FastDateFormat.LONG, FastDateFormat.MEDIUM),
                FastDateFormat.getDateTimeInstance(FastDateFormat.LONG, FastDateFormat.MEDIUM, TimeZone.getDefault(), Locale.getDefault()));
    }

    @Test
    @ReadsDefaultLocale
    @ReadsDefaultTimeZone
    void testTimeDefaults() {
        assertEquals(FastDateFormat.getTimeInstance(FastDateFormat.LONG, Locale.CANADA),
                FastDateFormat.getTimeInstance(FastDateFormat.LONG, TimeZone.getDefault(), Locale.CANADA));
        assertEquals(FastDateFormat.getTimeInstance(FastDateFormat.LONG, TimeZones.getTimeZone("America/New_York")),
                FastDateFormat.getTimeInstance(FastDateFormat.LONG, TimeZones.getTimeZone("America/New_York"), Locale.getDefault()));
        assertEquals(FastDateFormat.getTimeInstance(FastDateFormat.LONG),
                FastDateFormat.getTimeInstance(FastDateFormat.LONG, TimeZone.getDefault(), Locale.getDefault()));
    }

    /**
     * Mutating the TimeZone passed to the factory must not change the cached, shared instance.
     */
    @Test
    void testTimeZoneArgumentIsCopied() throws ParseException {
        final TimeZone timeZone = TimeZones.getTimeZone("UTC");
        final FastDateFormat printer = FastDateFormat.getInstance("yyyy-MM-dd HH:mm Z", timeZone, Locale.US);
        final FastDateFormat parser = FastDateFormat.getInstance("yyyy-MM-dd HH:mm", timeZone, Locale.US);
        timeZone.setRawOffset(5 * 3_600_000);
        assertEquals(TimeZones.getTimeZone("UTC"), printer.getTimeZone());
        assertEquals("1970-01-01 00:00 +0000", printer.format(new Date(0)));
        assertEquals(new Date(0), parser.parse("1970-01-01 00:00"));
    }

    @Test
    void testTimeZoneCacheKeyIsCopied() throws ParseException {
        final SimpleTimeZone timeZone = new SimpleTimeZone(0, "CacheKeyCopy", Calendar.MARCH, 1, 0, 0, Calendar.OCTOBER, 1, 0, 0);
        timeZone.setStartYear(2000);
        final TimeZone originalTimeZone = (TimeZone) timeZone.clone();
        final String pattern = "yyyy-MM-dd HH:mm";
        final FastDateFormat original = FastDateFormat.getInstance(pattern, timeZone, Locale.US);
        final Date date = Date.from(Instant.parse("2026-06-01T00:00:00Z"));
        assertEquals("2026-06-01 01:00", original.format(date));

        // Changing the DST start year preserves the hash code but changes the zone's rules and equality.
        timeZone.setStartYear(2100);
        final FastDateFormat changed = FastDateFormat.getInstance(pattern, (TimeZone) timeZone.clone(), Locale.US);
        assertNotSame(original, changed);
        assertSame(original, FastDateFormat.getInstance(pattern, originalTimeZone, Locale.US));
        assertEquals("2026-06-01 01:00", original.format(date));
        assertEquals("2026-06-01 00:00", changed.format(date));
        assertEquals(date, original.parse("2026-06-01 01:00"));
        assertEquals(date, changed.parse("2026-06-01 00:00"));
    }

    /**
     * Mutating the TimeZone returned by the getter must not change the cached, shared instance.
     */
    @Test
    void testTimeZoneGetterReturnsCopy() throws ParseException {
        final FastDateFormat printer = FastDateFormat.getInstance("yyyy-MM-dd HH:mm:ss Z", TimeZones.getTimeZone("UTC"), Locale.US);
        final FastDateFormat parser = FastDateFormat.getInstance("yyyy-MM-dd HH:mm:ss", TimeZones.getTimeZone("UTC"), Locale.US);
        printer.getTimeZone().setRawOffset(5 * 3_600_000);
        parser.getTimeZone().setRawOffset(5 * 3_600_000);
        assertEquals(TimeZones.getTimeZone("UTC"), printer.getTimeZone());
        assertEquals("1970-01-01 00:00:00 +0000", printer.format(new Date(0)));
        assertEquals(new Date(0), parser.parse("1970-01-01 00:00:00"));
    }
}
