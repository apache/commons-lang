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
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.junit.jupiter.api.Assertions.fail;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.when;

import java.io.Serializable;
import java.lang.reflect.Constructor;
import java.text.ParseException;
import java.text.ParsePosition;
import java.text.SimpleDateFormat;
import java.time.Instant;
import java.util.Calendar;
import java.util.Date;
import java.util.GregorianCalendar;
import java.util.HashMap;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.TimeZone;
import java.util.stream.Stream;

import org.apache.commons.lang3.AbstractLangTest;
import org.apache.commons.lang3.LocaleProblems;
import org.apache.commons.lang3.LocaleUtils;
import org.apache.commons.lang3.SerializationUtils;
import org.apache.commons.lang3.SystemUtils;
import org.apache.commons.lang3.function.TriFunction;
import org.apache.commons.lang3.reflect.FieldUtils;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.MethodSource;
import org.junitpioneer.jupiter.DefaultLocale;
import org.junitpioneer.jupiter.DefaultTimeZone;
import org.junitpioneer.jupiter.ReadsDefaultLocale;
import org.junitpioneer.jupiter.ReadsDefaultTimeZone;
import org.junitpioneer.jupiter.cartesian.ArgumentSets;
import org.junitpioneer.jupiter.cartesian.CartesianTest;
import org.mockito.MockedStatic;
import org.opentest4j.AssertionFailedError;

/**
 * Tests {@link FastDateParser}.
 */
/* Make test reproducible */ @DefaultLocale(language = "en")
/* Make test reproducible */ @DefaultTimeZone(TimeZones.GMT_ID)
/* Make test reproducible */ @ReadsDefaultLocale
/* Make test reproducible */ @ReadsDefaultTimeZone
class FastDateParserTest extends AbstractLangTest {

    private enum Expected1806 {

        // @formatter:off
        India(INDIA, "+05", "+0530", "+05:30", true),
        Greenwich(TimeZones.GMT, "Z", "Z", "Z", false),
        NewYork(NEW_YORK, "-05", "-0500", "-05:00", false);
        // @formatter:on

        final TimeZone zone;
        final String one;
        final String two;
        final String three;
        final long offset;

        Expected1806(final TimeZone zone, final String one, final String two, final String three,
            final boolean hasHalfHourOffset) {
            this.zone = zone;
            this.one = one;
            this.two = two;
            this.three = three;
            this.offset = hasHalfHourOffset ? 30 * 60 * 1000 : 0;
        }
    }

    static final String DATE_PARSER_PARAMETERS = "dateParserParameters";

    static final String SHORT_FORMAT_NOERA = "y/M/d/h/a/m/s/E";

    static final String LONG_FORMAT_NOERA = "yyyy/MMMM/dddd/hhhh/mmmm/ss/aaaa/EEEE";
    static final String SHORT_FORMAT = "G/" + SHORT_FORMAT_NOERA;
    static final String LONG_FORMAT = "GGGG/" + LONG_FORMAT_NOERA;

    private static final String yMdHmsSZ = "yyyy-MM-dd'T'HH:mm:ss.SSS Z";
    private static final String DMY_DOT = "dd.MM.yyyy";
    private static final String YMD_SLASH = "yyyy/MM/dd";
    private static final String MDY_DASH = "MM-DD-yyyy";
    private static final String MDY_SLASH = "MM/DD/yyyy";

    private static final TimeZone REYKJAVIK = TimeZones.getTimeZone("Atlantic/Reykjavik");
    private static final TimeZone NEW_YORK = TimeZones.getTimeZone("America/New_York");
    private static final TimeZone INDIA = TimeZones.getTimeZone("Asia/Calcutta");

    private static final Locale SWEDEN = new Locale("sv", "SE");

    private static void assertParseFailure(final DateParser parser, final String source, final int errorIndex) {
        final ParseException exception = assertThrows(ParseException.class, () -> parser.parse(source), source);
        assertEquals(errorIndex, exception.getErrorOffset(), source);
        for (final int startIndex : new int[] { 0, 2 }) {
            final String input = startIndex == 0 ? source : "##" + source;
            final ParsePosition datePosition = new ParsePosition(startIndex);
            assertNull(parser.parse(input, datePosition), input);
            assertEquals(startIndex + errorIndex, datePosition.getIndex(), input);
            assertEquals(startIndex + errorIndex, datePosition.getErrorIndex(), input);
            final ParsePosition calendarPosition = new ParsePosition(startIndex);
            final Calendar calendar = Calendar.getInstance(TimeZones.GMT, Locale.US);
            calendar.clear();
            assertFalse(parser.parse(input, calendarPosition, calendar), input);
            assertEquals(startIndex + errorIndex, calendarPosition.getIndex(), input);
            assertEquals(startIndex + errorIndex, calendarPosition.getErrorIndex(), input);
        }
    }

    static void checkParse(final Locale locale, final Calendar cal, final SimpleDateFormat simpleDateFormat,
            final DateParser dateParser) {
        final String formattedDate = simpleDateFormat.format(cal.getTime());
        checkParse(locale, simpleDateFormat, dateParser, formattedDate, formattedDate);
        checkParse(locale, simpleDateFormat, dateParser, formattedDate.toLowerCase(locale), formattedDate);
        checkParse(locale, simpleDateFormat, dateParser, formattedDate.toUpperCase(locale), formattedDate);
    }

    static void checkParse(final Locale locale, final SimpleDateFormat simpleDateFormat, final DateParser dateParser,
        final String formattedDate, final String originalFormattedDate) {
        try {
            final Date expectedTime = simpleDateFormat.parse(formattedDate);
            final Date actualTime = dateParser.parse(formattedDate);
            assertEquals(expectedTime, actualTime,
                "locale: " + locale + ", formattedDate: '" + formattedDate + "', originalFormattedDate: '"
                    + originalFormattedDate + ", simpleDateFormat.pattern: '" + simpleDateFormat + "', Java: "
                    + SystemUtils.JAVA_RUNTIME_VERSION + "\n");
        } catch (final Exception e) {
            fail("locale: " + locale + ", formattedDate: '" + formattedDate + "', error : " + e + "\n", e);
        }
    }

    static Stream<Arguments> dateParserParameters() {
        return Stream.of(
        // @formatter:off
            Arguments.of((TriFunction<String, TimeZone, Locale, DateParser>) (format, timeZone, locale)
                -> new FastDateParser(format, timeZone, locale, null)),
            Arguments.of((TriFunction<String, TimeZone, Locale, DateParser>) FastDateFormat::getInstance)
        // @formatter:on
        );
    }

    /**
     * Gets the first strategy so tests can check cache reuse independently of the parsed value.
     *
     * @param parser The parser to inspect.
     * @return The first strategy.
     * @throws IllegalAccessException if the field cannot be read.
     */
    private static Object getFirstStrategy(final FastDateParser parser) throws IllegalAccessException {
        final List<?> patterns = parser.getPatterns();
        return FieldUtils.readField(patterns.get(0), "strategy", true);
    }

    private static Calendar initializeCalendar(final TimeZone timeZone) {
        final Calendar cal = Calendar.getInstance(timeZone);
        cal.set(Calendar.YEAR, 2001);
        cal.set(Calendar.MONTH, 1); // not daylight savings
        cal.set(Calendar.DAY_OF_MONTH, 4);
        cal.set(Calendar.HOUR_OF_DAY, 12);
        cal.set(Calendar.MINUTE, 8);
        cal.set(Calendar.SECOND, 56);
        cal.set(Calendar.MILLISECOND, 235);
        return cal;
    }

    static ArgumentSets testParsesFactory() {
        // @formatter:off
        return ArgumentSets
            .argumentsForFirstParameter(LONG_FORMAT, SHORT_FORMAT)
            .argumentsForNextParameter(LocaleUtils.availableLocaleList())
            .argumentsForNextParameter(NEW_YORK, REYKJAVIK, TimeZones.GMT)
            .argumentsForNextParameter(2003, 1940, 1868, 1867, 1, -1, -1940);
        // @formatter:on
    }

    static Stream<Arguments> weekYearParsingOutOfRangeDayOfWeekParameters() {
        final String[][] cases = {
            { "YYYY-'W'ww-u", "2025-W01-8" },
            { "YYYY-'W'ww-u", "2025-W01-0" },
            { "YYYY-'W'ww-u", "2025-W01-15" },
            { "YYYY-'W'ww-u", "2025-W01-" + Integer.MAX_VALUE },
            { "YYYY u", "2014 8" },
            { "YYYY-'W'ww-u", "2025-W01-7" }, // in range, unchanged
            { "yyyy-'W'ww-u", "2025-W01-8" }, // plain calendar year is adjusted the same way
            { "yyyy-MM-dd u", "2014-01-06 9" },
            { "u", "8" },
            { "u", "0" },
            { "u", Integer.toString(Integer.MAX_VALUE) }
        };
        return Stream.of(Locale.US, Locale.GERMANY)
            .flatMap(locale -> Stream.of(cases).map(testCase -> Arguments.of(testCase[0], testCase[1], locale)));
    }

    static Stream<Arguments> weekYearParsingStrictDayOfWeekParameters() {
        return Stream.of(Locale.US, Locale.GERMANY)
            .flatMap(locale -> Stream.of(0, 1, 2, 3, 4, 5, 6, 7, 8, 123, Integer.MAX_VALUE).map(dayOfWeek -> Arguments.of(dayOfWeek, locale)));
    }

    private final TriFunction<String, TimeZone, Locale, DateParser> dateParserProvider = (format, timeZone, locale) -> new FastDateParser(format, timeZone,
            locale, null);

    @BeforeEach
    @AfterEach
    void clear() {
        AbstractFormatCache.clear();
        FastDateFormat.clear();
        FastDateParser.clear();
        FastDatePrinter.clear();
    }

    private DateParser getDateInstance(final int dateStyle, final Locale locale) {
        return getInstance(null, AbstractFormatCache.getPatternForStyle(Integer.valueOf(dateStyle), null, locale), TimeZone.getDefault(), Locale.getDefault());
    }

    private Calendar getEraStart(int year, final TimeZone zone, final Locale locale) {
        final Calendar cal = Calendar.getInstance(zone, locale);
        cal.clear();
        // https://docs.oracle.com/javase/8/docs/technotes/guides/intl/calendar.doc.html
        if (locale.equals(FastDateParser.JAPANESE_IMPERIAL)) {
            if (year < 1868) {
                cal.set(Calendar.ERA, 0);
                cal.set(Calendar.YEAR, 1868 - year);
            }
        } else {
            if (year < 0) {
                cal.set(Calendar.ERA, GregorianCalendar.BC);
                year = -year;
            }
            cal.set(Calendar.YEAR, year / 100 * 100);
        }
        return cal;
    }

    DateParser getInstance(final String format) {
        return getInstance(null, format, TimeZone.getDefault(), Locale.getDefault());
    }

    DateParser getInstance(final String format, final Locale locale) {
        return getInstance(null, format, TimeZone.getDefault(), locale);
    }

    private DateParser getInstance(final String format, final TimeZone timeZone) {
        return getInstance(null, format, timeZone, Locale.getDefault());
    }

    /**
     * Gets the parser instance to use for testing. Override this method in derived tests to change how instances are constructed.
     *
     * @param dpProvider TODO
     * @param format The format string to use
     * @param timeZone The time zone to use
     * @param locale The locale to use
     * @return The DateParser instance to use for testing
     */
    protected DateParser getInstance(final TriFunction<String, TimeZone, Locale, DateParser> dpProvider,
        final String format, final TimeZone timeZone, final Locale locale) {
        return (dpProvider == null ? this.dateParserProvider : dpProvider).apply(format, timeZone, locale);
    }

    @ParameterizedTest
    @MethodSource(DATE_PARSER_PARAMETERS)
    void test_Equality_Hash(final TriFunction<String, TimeZone, Locale, DateParser> dpProvider) {
        // @formatter:off
        final DateParser[] parsers = {
            getInstance(dpProvider, yMdHmsSZ, NEW_YORK, Locale.US),
            getInstance(dpProvider, DMY_DOT, NEW_YORK, Locale.US),
            getInstance(dpProvider, YMD_SLASH, NEW_YORK, Locale.US),
            getInstance(dpProvider, MDY_DASH, NEW_YORK, Locale.US),
            getInstance(dpProvider, MDY_SLASH, NEW_YORK, Locale.US),
            getInstance(dpProvider, MDY_SLASH, REYKJAVIK, Locale.US),
            getInstance(dpProvider, MDY_SLASH, REYKJAVIK, SWEDEN)
        };
        // @formatter:on
        final Map<DateParser, Integer> map = new HashMap<>();
        int i = 0;
        for (final DateParser parser : parsers) {
            map.put(parser, Integer.valueOf(i++));
        }
        i = 0;
        for (final DateParser parser : parsers) {
            assertEquals(i++, map.get(parser).intValue());
        }
    }

    @Test
    @ReadsDefaultLocale
    void test1806() throws ParseException {
        final String formatStub = "yyyy-MM-dd'T'HH:mm:ss.SSS";
        final String dateStub = "2001-02-04T12:08:56.235";
        for (final Expected1806 trial : Expected1806.values()) {
            final Calendar cal = initializeCalendar(trial.zone);
            final String message = trial.zone.getDisplayName() + ";";
            DateParser parser = getInstance(formatStub + "X", trial.zone);
            assertEquals(cal.getTime().getTime(), parser.parse(dateStub + trial.one).getTime() - trial.offset, message + trial.one);
            parser = getInstance(formatStub + "XX", trial.zone);
            assertEquals(cal.getTime(), parser.parse(dateStub + trial.two), message + trial.two);
            parser = getInstance(formatStub + "XXX", trial.zone);
            assertEquals(cal.getTime(), parser.parse(dateStub + trial.three), message + trial.three);
        }
    }

    @Test
    void test1806Argument() {
        assertIllegalArgumentException(() -> getInstance("XXXX"));
    }

    @ParameterizedTest
    @MethodSource(DATE_PARSER_PARAMETERS)
    void testAmPm(final TriFunction<String, TimeZone, Locale, DateParser> dpProvider) throws ParseException {
        final Calendar cal = Calendar.getInstance(NEW_YORK, Locale.US);
        cal.clear();

        final DateParser h = getInstance(dpProvider, "yyyy-MM-dd hh a mm:ss", NEW_YORK, Locale.US);
        final DateParser K = getInstance(dpProvider, "yyyy-MM-dd KK a mm:ss", NEW_YORK, Locale.US);
        final DateParser k = getInstance(dpProvider, "yyyy-MM-dd kk:mm:ss", NEW_YORK, Locale.US);
        final DateParser H = getInstance(dpProvider, "yyyy-MM-dd HH:mm:ss", NEW_YORK, Locale.US);

        cal.set(2010, Calendar.AUGUST, 1, 0, 33, 20);
        assertEquals(cal.getTime(), h.parse("2010-08-01 12 AM 33:20"));
        assertEquals(cal.getTime(), K.parse("2010-08-01 0 AM 33:20"));
        assertEquals(cal.getTime(), k.parse("2010-08-01 00:33:20"));
        assertEquals(cal.getTime(), H.parse("2010-08-01 00:33:20"));

        cal.set(2010, Calendar.AUGUST, 1, 3, 33, 20);
        assertEquals(cal.getTime(), h.parse("2010-08-01 3 AM 33:20"));
        assertEquals(cal.getTime(), K.parse("2010-08-01 3 AM 33:20"));
        assertEquals(cal.getTime(), k.parse("2010-08-01 03:33:20"));
        assertEquals(cal.getTime(), H.parse("2010-08-01 03:33:20"));

        cal.set(2010, Calendar.AUGUST, 1, 15, 33, 20);
        assertEquals(cal.getTime(), h.parse("2010-08-01 3 PM 33:20"));
        assertEquals(cal.getTime(), K.parse("2010-08-01 3 PM 33:20"));
        assertEquals(cal.getTime(), k.parse("2010-08-01 15:33:20"));
        assertEquals(cal.getTime(), H.parse("2010-08-01 15:33:20"));

        cal.set(2010, Calendar.AUGUST, 1, 12, 33, 20);
        assertEquals(cal.getTime(), h.parse("2010-08-01 12 PM 33:20"));
        assertEquals(cal.getTime(), K.parse("2010-08-01 0 PM 33:20"));
        assertEquals(cal.getTime(), k.parse("2010-08-01 12:33:20"));
        assertEquals(cal.getTime(), H.parse("2010-08-01 12:33:20"));
    }

    /**
     * Tests that extra day periods are consumed without setting or replacing {@link Calendar#AM_PM} (LANG-1669).
     *
     * @param pattern The day period pattern.
     * @param input The text to parse.
     * @param expected The expected AM or PM value, or {@code null} if the field should remain unset.
     */
    @ParameterizedTest
    @CsvSource({
        "a, noon,",
        "a, evening,",
        "a a, AM noon, " + Calendar.AM,
        "a a, PM noon, " + Calendar.PM,
        "a a, AM evening, " + Calendar.AM,
        "a a, PM evening, " + Calendar.PM
    })
    void testAmPmIgnoresExtraDayPeriod(final String pattern, final String input, final Integer expected) {
        final Locale locale = Locale.forLanguageTag("en-US-x-period");
        final Map<String, Integer> names = new HashMap<>();
        names.put("AM", Calendar.AM);
        names.put("PM", Calendar.PM);
        names.put("noon", 2);
        names.put("evening", 3);
        final Calendar definingCalendar = mock(Calendar.class);
        when(definingCalendar.getDisplayNames(Calendar.AM_PM, Calendar.ALL_STYLES, locale)).thenReturn(names);
        final DateParser parser;
        try (MockedStatic<Calendar> calendars = mockStatic(Calendar.class)) {
            calendars.when(() -> Calendar.getInstance(TimeZones.GMT, locale)).thenReturn(definingCalendar);
            parser = getInstance(null, pattern, TimeZones.GMT, locale);
        }
        final Calendar calendar = new GregorianCalendar(TimeZones.GMT, locale);
        calendar.clear();
        calendar.setLenient(false);
        final ParsePosition position = new ParsePosition(0);
        assertTrue(parser.parse(input, position, calendar));
        assertEquals(input.length(), position.getIndex());
        assertEquals(-1, position.getErrorIndex());
        if (expected == null) {
            assertFalse(calendar.isSet(Calendar.AM_PM));
        } else {
            assertTrue(calendar.isSet(Calendar.AM_PM));
            assertEquals(expected.intValue(), calendar.get(Calendar.AM_PM));
        }
    }

    @Test
    @DefaultLocale(language = "fr", country = "FR")
    void testConstructorNullLocale() throws ParseException {
        final FastDateParser parser = new FastDateParser("dd MMMM yyyy", TimeZones.GMT, null);
        assertEquals(Locale.FRANCE, parser.getLocale());
        assertEquals(new Date(0), parser.parse("01 janvier 1970"));
    }

    @Test
    void testDayNumberOfWeek() throws ParseException {
        final DateParser parser = getInstance("u");
        final Calendar calendar = Calendar.getInstance();

        calendar.setTime(parser.parse("1"));
        assertEquals(Calendar.MONDAY, calendar.get(Calendar.DAY_OF_WEEK));

        calendar.setTime(parser.parse("6"));
        assertEquals(Calendar.SATURDAY, calendar.get(Calendar.DAY_OF_WEEK));

        calendar.setTime(parser.parse("7"));
        assertEquals(Calendar.SUNDAY, calendar.get(Calendar.DAY_OF_WEEK));
    }

    @ParameterizedTest
    @MethodSource(DATE_PARSER_PARAMETERS)
    void testDayOf(final TriFunction<String, TimeZone, Locale, DateParser> dpProvider) throws ParseException {
        final Calendar cal = Calendar.getInstance(NEW_YORK, Locale.US);
        cal.clear();
        cal.set(2003, Calendar.FEBRUARY, 10);

        final DateParser fdf = getInstance(dpProvider, "W w F D y", NEW_YORK, Locale.US);
        assertEquals(cal.getTime(), fdf.parse("3 7 2 41 03"));
    }

    @Test
    void testEquals() {
        final DateParser parser1 = getInstance(null, YMD_SLASH, TimeZones.GMT, Locale.US);
        final DateParser parser2 = getInstance(null, YMD_SLASH, TimeZones.GMT, Locale.US);

        assertEquals(parser1, parser2);
        assertEquals(parser1.hashCode(), parser2.hashCode());

        assertNotEquals(parser1, new Object());
        assertNotEquals(parser1, getInstance(null, MDY_SLASH, TimeZones.GMT, Locale.US));
        assertNotEquals(parser1, getInstance(null, YMD_SLASH, NEW_YORK, Locale.US));
        assertNotEquals(parser1, getInstance(null, YMD_SLASH, TimeZones.GMT, Locale.UK));
    }

    @Test
    void testISO8601TimeZoneVariants() throws Exception {
        final Date date = Date.from(Instant.parse("2026-01-17T04:30:00Z"));
        final TimeZone timeZone = TimeZone.getTimeZone("UTC");
        assertEquals(date, new FastDateParser("yyyy-MM-dd'T'HH:mm:ssXXX", timeZone, Locale.US).parse("2026-01-17T10:00:00+05:30"));
        assertEquals(date, new FastDateParser("yyyy-MM-dd'T'HH:mm:ssXX", timeZone, Locale.US).parse("2026-01-17T10:00:00+0530"));
    }

    @Test
    @DefaultLocale(language = "en", country = "US")
    void testIsoExtendedStrategyCacheIsBounded() throws IllegalAccessException, ParseException {
        final FastDateParser parser = new FastDateParser("yyyy-MM-ddZZZ", TimeZones.GMT, null);
        final Object first = FastDateParser.TimeZoneStrategy.getIsoExtendedStrategy(Locale.US);
        final Object standardZone = getFirstStrategy(new FastDateParser("z", TimeZones.GMT, Locale.US));
        // Use private-use subtags so the test does not depend on the number of locales installed in the JDK.
        for (int i = 1; i < AbstractFormatCache.MAX_CACHE_SIZE; i++) {
            FastDateParser.TimeZoneStrategy.getIsoExtendedStrategy(Locale.forLanguageTag("en-US-x-" + i));
        }
        assertSame(first, FastDateParser.TimeZoneStrategy.getIsoExtendedStrategy(null));
        final Object added = FastDateParser.TimeZoneStrategy.getIsoExtendedStrategy(Locale.UK);
        assertNotSame(first, FastDateParser.TimeZoneStrategy.getIsoExtendedStrategy(Locale.US));
        assertSame(added, FastDateParser.TimeZoneStrategy.getIsoExtendedStrategy(Locale.UK));
        assertSame(standardZone, getFirstStrategy(new FastDateParser("z", TimeZones.GMT, Locale.US)));
        assertEquals(new Date(0), parser.parse("1970-01-01+00:00"));
        assertEquals(new Date(0), new FastDateParser(parser.getPattern(), TimeZones.GMT, Locale.US).parse("1970-01-01+00:00"));
    }

    @Test
    void testJpLocales() {

        final Calendar cal = Calendar.getInstance(TimeZones.GMT);
        cal.clear();
        cal.set(2003, Calendar.FEBRUARY, 10);
        cal.set(Calendar.ERA, GregorianCalendar.BC);

        final Locale locale = LocaleUtils.toLocale("zh");
        // ja_JP_JP cannot handle dates before 1868 properly

        final SimpleDateFormat sdf = new SimpleDateFormat(LONG_FORMAT, locale);
        final DateParser fdf = getInstance(LONG_FORMAT, locale);

        // If parsing fails, a ParseException will be thrown and the test will fail
        checkParse(locale, cal, sdf, fdf);
    }

    @ParameterizedTest
    @MethodSource(DATE_PARSER_PARAMETERS)
    void testLANG_831(final TriFunction<String, TimeZone, Locale, DateParser> dpProvider) throws Exception {
        testSdfAndFdp(dpProvider, "M E", "3  Tue", true);
    }

    @ParameterizedTest
    @MethodSource(DATE_PARSER_PARAMETERS)
    void testLANG_832(final TriFunction<String, TimeZone, Locale, DateParser> dpProvider) throws Exception {
        testSdfAndFdp(dpProvider, "'d'd", "d3", false); // OK
        testSdfAndFdp(dpProvider, "'d'd'", "d3", true); // should fail (unterminated quote)
    }

    @ParameterizedTest
    @MethodSource(DATE_PARSER_PARAMETERS)
    void testLang1121(final TriFunction<String, TimeZone, Locale, DateParser> dpProvider) throws ParseException {
        final TimeZone kst = TimeZones.getTimeZone("KST");
        final DateParser fdp = getInstance(dpProvider, "yyyyMMdd", kst, Locale.KOREA);

        assertThrows(ParseException.class, () -> fdp.parse("2015"));

        // Wed Apr 29 00:00:00 KST 2015
        Date actual = fdp.parse("20150429");
        final Calendar cal = Calendar.getInstance(kst, Locale.KOREA);
        cal.clear();
        cal.set(2015, Calendar.APRIL, 29);
        Date expected = cal.getTime();
        assertEquals(expected, actual);

        final SimpleDateFormat sdf = new SimpleDateFormat("yyyyMMdd", Locale.KOREA);
        sdf.setTimeZone(kst);
        expected = sdf.parse("20150429113100");

        // Thu Mar 16 00:00:00 KST 81724
        actual = fdp.parse("20150429113100");
        assertEquals(expected, actual);
    }

    @ParameterizedTest
    @MethodSource(DATE_PARSER_PARAMETERS)
    void testLang1359(final TriFunction<String, TimeZone, Locale, DateParser> dpProvider) {
        // A trailing numeric field is unbounded, so a digit run that overflows int must fail the parse
        // through the ParsePosition/ParseException contract, not escape as a NumberFormatException.
        final DateParser fdp = getInstance(dpProvider, "yyyy", TimeZones.GMT, Locale.US);
        final String overflow = "99999999999";
        assertThrows(ParseException.class, () -> fdp.parse(overflow));
        final ParsePosition pos = new ParsePosition(0);
        assertNull(fdp.parseObject(overflow, pos));
        assertTrue(pos.getErrorIndex() >= 0);
        assertEquals(0, pos.getIndex());
    }

    @ParameterizedTest
    @MethodSource(DATE_PARSER_PARAMETERS)
    void testLang1380(final TriFunction<String, TimeZone, Locale, DateParser> dpProvider) throws ParseException {
        final Calendar expected = Calendar.getInstance(TimeZones.GMT, Locale.FRANCE);
        expected.clear();
        expected.set(2014, Calendar.APRIL, 14);

        final DateParser fdp = getInstance(dpProvider, "dd MMM yyyy", TimeZones.GMT, Locale.FRANCE);
        assertEquals(expected.getTime(), fdp.parse("14 avril 2014"));
        assertEquals(expected.getTime(), fdp.parse("14 avr. 2014"));
        assertEquals(expected.getTime(), fdp.parse("14 avr 2014"));
    }

    @Test
    void testLang303() throws ParseException {
        DateParser parser = getInstance(YMD_SLASH);
        final Calendar cal = Calendar.getInstance();
        cal.set(2004, Calendar.DECEMBER, 31);

        final Date date = parser.parse("2004/11/31");

        parser = SerializationUtils.deserialize(SerializationUtils.serialize((Serializable) parser));
        assertEquals(date, parser.parse("2004/11/31"));
    }

    @Test
    @ReadsDefaultLocale
    void testLang538() throws ParseException {
        final DateParser parser = getInstance("yyyy-MM-dd'T'HH:mm:ss.SSS'Z'", TimeZones.GMT);
        final Calendar cal = Calendar.getInstance(TimeZones.getTimeZone("GMT-8"));
        cal.clear();
        cal.set(2009, Calendar.OCTOBER, 16, 8, 42, 16);
        assertEquals(cal.getTime(), parser.parse("2009-10-16T16:42:16.000Z"));
    }

    @ParameterizedTest
    @MethodSource(DATE_PARSER_PARAMETERS)
    void testLang996(final TriFunction<String, TimeZone, Locale, DateParser> dpProvider) throws ParseException {
        final Calendar expected = Calendar.getInstance(NEW_YORK, Locale.US);
        expected.clear();
        expected.set(2014, Calendar.MAY, 14);

        final DateParser fdp = getInstance(dpProvider, "ddMMMyyyy", NEW_YORK, Locale.US);
        assertEquals(expected.getTime(), fdp.parse("14may2014"));
        assertEquals(expected.getTime(), fdp.parse("14MAY2014"));
        assertEquals(expected.getTime(), fdp.parse("14May2014"));
    }

    @Test
    void testLocaleMatches() {
        final DateParser parser = getInstance(yMdHmsSZ, SWEDEN);
        assertEquals(SWEDEN, parser.getLocale());
    }

    @ParameterizedTest
    @CsvSource({ "G, AD, MMM", "MMM, Jan, E", "E, Thu, MMM", "a, AM, MMM", "z, GMT, MMM" })
    void testLocaleSpecificStrategyCacheIsBounded(final String pattern, final String text, final String otherPattern)
            throws IllegalAccessException, ParseException {
        final FastDateParser parser = new FastDateParser(pattern, TimeZones.GMT, Locale.US);
        final Object first = getFirstStrategy(parser);
        final Object otherField = getFirstStrategy(new FastDateParser(otherPattern, TimeZones.GMT, Locale.US));
        final Object extendedZone = FastDateParser.TimeZoneStrategy.getIsoExtendedStrategy(Locale.US);
        for (int i = 1; i < AbstractFormatCache.MAX_CACHE_SIZE; i++) {
            DateUtils.parseDate(text, Locale.forLanguageTag("en-US-x-" + i), pattern);
        }
        assertSame(first, getFirstStrategy(new FastDateParser(pattern, TimeZones.GMT, Locale.US)));
        final FastDateParser added = new FastDateParser(pattern, TimeZones.GMT, Locale.UK);
        final FastDateParser replacement = new FastDateParser(pattern, TimeZones.GMT, Locale.US);
        assertNotSame(first, getFirstStrategy(replacement));
        assertSame(getFirstStrategy(added), getFirstStrategy(new FastDateParser(pattern, TimeZones.GMT, Locale.UK)));
        assertSame(otherField, getFirstStrategy(new FastDateParser(otherPattern, TimeZones.GMT, Locale.US)));
        assertSame(extendedZone, FastDateParser.TimeZoneStrategy.getIsoExtendedStrategy(Locale.US));
        assertEquals(new Date(0), parser.parse(text));
        assertEquals(new Date(0), replacement.parse(text));
    }

    /**
     * Tests that pre-1000AD years get padded with yyyy
     *
     * @throws ParseException Thrown if an operation in the test fails.
     */
    @Test
    void testLowYearPadding() throws ParseException {
        final DateParser parser = getInstance(YMD_SLASH);
        final Calendar cal = Calendar.getInstance();
        cal.clear();

        cal.set(1, Calendar.JANUARY, 1);
        assertEquals(cal.getTime(), parser.parse("0001/01/01"));
        cal.set(10, Calendar.JANUARY, 1);
        assertEquals(cal.getTime(), parser.parse("0010/01/01"));
        cal.set(100, Calendar.JANUARY, 1);
        assertEquals(cal.getTime(), parser.parse("0100/01/01"));
        cal.set(999, Calendar.JANUARY, 1);
        assertEquals(cal.getTime(), parser.parse("0999/01/01"));
    }

    @Test
    void testMilleniumBug() throws ParseException {
        final DateParser parser = getInstance(DMY_DOT);
        final Calendar cal = Calendar.getInstance();
        cal.clear();

        cal.set(1000, Calendar.JANUARY, 1);
        assertEquals(cal.getTime(), parser.parse("01.01.1000"));
    }

    @ParameterizedTest
    @MethodSource(DATE_PARSER_PARAMETERS)
    void testParseCalendarDefersValidation(final TriFunction<String, TimeZone, Locale, DateParser> dpProvider) {
        final String[][] cases = {
            { "yyyy-MM-dd", "2021-13-01" },
            { "yyyy-MM-dd", "2021-02-30" },
            { "YYYY yyyy-MM-dd", "2021 2021-02-30" },
            { "yyyy-MM-dd HH:mm", "2021-01-01 25:00" },
            { "yyyy-MM-dd HH:mm", "2021-01-01 12:99" }
        };
        for (final String[] testCase : cases) {
            final DateParser parser = getInstance(dpProvider, testCase[0], TimeZones.GMT, Locale.US);
            final Calendar calendar = Calendar.getInstance(TimeZones.GMT, Locale.US);
            calendar.clear();
            calendar.setLenient(false);
            final ParsePosition pos = new ParsePosition(0);
            final String input = testCase[1];
            assertTrue(parser.parse(input, pos, calendar), input);
            assertEquals(input.length(), pos.getIndex(), input);
            assertEquals(-1, pos.getErrorIndex(), input);
            assertThrows(IllegalArgumentException.class, calendar::getTime, input);
        }
    }

    @ParameterizedTest
    @MethodSource(DATE_PARSER_PARAMETERS)
    void testParseCalendarValidatesWeekDate(final TriFunction<String, TimeZone, Locale, DateParser> dpProvider) {
        final String[][] cases = {
            { "YYYY-ww", "2021-60" },
            { "yyyy YYYY-ww", "2021 2021-60" },
            { "YYYY-'W'ww-u", "2021-W01-0" },
            // Applying a valid week date also validates the time-of-day fields.
            { "YYYY-'W'ww-u HH:mm", "2021-W01-1 25:00" },
            { "YYYY-'W'ww-u HH:mm", "2021-W01-1 12:99" }
        };
        for (final String[] testCase : cases) {
            final DateParser parser = getInstance(dpProvider, testCase[0], TimeZones.GMT, Locale.US);
            final Calendar calendar = Calendar.getInstance(TimeZones.GMT, Locale.US);
            calendar.clear();
            calendar.setLenient(false);
            final ParsePosition pos = new ParsePosition(0);
            final String input = testCase[1];
            assertThrows(IllegalArgumentException.class, () -> parser.parse(input, pos, calendar), input);
        }
    }

    @ParameterizedTest
    @MethodSource(DATE_PARSER_PARAMETERS)
    void testParseErrorMessageJapaneseImperial(final TriFunction<String, TimeZone, Locale, DateParser> dpProvider) {
        // The Japanese imperial branch of parse(String) must keep the "Unparseable date" diagnostic
        // (source text and parse position), not drop it and emit a message starting with a stray ';'.
        final DateParser fdp = getInstance(dpProvider, "yyyy", TimeZones.GMT, FastDateParser.JAPANESE_IMPERIAL);
        final String source = "not-a-date";
        final ParseException e = assertThrows(ParseException.class, () -> fdp.parse(source));
        final String message = e.getMessage();
        assertTrue(message.startsWith("Unparseable date: '" + source + "'"), message);
        assertTrue(message.contains("does not support dates before 1868-01-01."), message);
    }

    @ParameterizedTest
    @MethodSource(DATE_PARSER_PARAMETERS)
    void testParseGmt(final TriFunction<String, TimeZone, Locale, DateParser> dpProvider) throws ParseException {
        final Date expected = Date.from(Instant.parse("2023-05-01T08:52:19Z"));
        for (final String zonePattern : new String[] { "z", "zzz", "Z", "ZZZ" }) {
            final DateParser parser = getInstance(dpProvider, "EEE, dd MMM yyyy HH:mm:ss " + zonePattern, NEW_YORK, Locale.US);
            for (final String zoneName : new String[] { "GMT", "gmt", "GmT" }) {
                final String source = "Mon, 01 May 2023 08:52:19 " + zoneName;
                final ParsePosition position = new ParsePosition(0);
                assertEquals(expected, parser.parse(source), source);
                assertEquals(expected, parser.parse(source, position), source);
                assertEquals(source.length(), position.getIndex(), source);
                assertEquals(-1, position.getErrorIndex(), source);
            }
        }
    }

    @ParameterizedTest
    @CsvSource({
        "Z, GMT+0:99", "Z, GMT-0:99", "Z, GMT+24:00", "Z, GMT-24:00",
        "z, GMT+0:99", "z, GMT-0:99", "z, GMT+24:00", "z, GMT-24:00"
    })
    void testParseInvalidGmtTimeZoneOffsets(final String zonePattern, final String offset) {
        final String pattern = "yyyy-MM-dd'T'HH:mm:ss" + zonePattern;
        final String prefix = "2024-01-01T00:00:00";
        assertParseFailure(new FastDateParser(pattern, TimeZones.GMT, Locale.US), prefix + offset, prefix.length());
        assertParseFailure(FastDateFormat.getInstance(pattern, TimeZones.GMT, Locale.US), prefix + offset, prefix.length());
    }

    @ParameterizedTest
    @MethodSource(DATE_PARSER_PARAMETERS)
    void testParseInvalidTimeZoneOffsets(final TriFunction<String, TimeZone, Locale, DateParser> dpProvider) {
        // Out-of-range offsets must not escape as IllegalArgumentException from GmtTimeZone.
        final String prefix = "2024-01-01T00:00:00";
        final String[][] cases = {
            { "X", "+24", "-24", "+99", "-99" },
            { "XX", "+2400", "-2400", "+0060", "-0060", "+9999" },
            { "XXX", "+24:00", "-24:00", "+00:60", "-00:60", "+99:99" },
            { "ZZ", "+24:00", "-24:00", "+00:60", "-00:60", "+99:99" },
            { "Z", "+2400", "-2400", "+0060", "-0060" },
            { "z", "+2400", "-2400", "+0060", "-0060" }
        };
        for (final String[] testCase : cases) {
            final DateParser parser = getInstance(dpProvider, "yyyy-MM-dd'T'HH:mm:ss" + testCase[0], TimeZones.GMT, Locale.US);
            for (int i = 1; i < testCase.length; i++) {
                assertParseFailure(parser, prefix + testCase[i], prefix.length());
            }
        }
    }

    @ParameterizedTest
    @MethodSource(DATE_PARSER_PARAMETERS)
    void testParseLongShort(final TriFunction<String, TimeZone, Locale, DateParser> dpProvider)
        throws ParseException {
        final Calendar cal = Calendar.getInstance(NEW_YORK, Locale.US);
        cal.clear();
        cal.set(2003, Calendar.FEBRUARY, 10, 15, 33, 20);
        cal.set(Calendar.MILLISECOND, 989);
        cal.setTimeZone(NEW_YORK);

        DateParser fdf = getInstance(dpProvider, "yyyy GGGG MMMM dddd aaaa EEEE HHHH mmmm ssss SSSS ZZZZ", NEW_YORK,
            Locale.US);

        assertEquals(cal.getTime(), fdf.parse("2003 AD February 0010 PM Monday 0015 0033 0020 0989 GMT-05:00"));
        cal.set(Calendar.ERA, GregorianCalendar.BC);

        final Date parse = fdf.parse("2003 BC February 0010 PM Saturday 0015 0033 0020 0989 GMT-05:00");
        assertEquals(cal.getTime(), parse);

        fdf = getInstance(null, "y G M d a E H m s S Z", NEW_YORK, Locale.US);
        assertEquals(cal.getTime(), fdf.parse("03 BC 2 10 PM Sat 15 33 20 989 -0500"));

        cal.set(Calendar.ERA, GregorianCalendar.AD);
        assertEquals(cal.getTime(), fdf.parse("03 AD 2 10 PM Saturday 15 33 20 989 -0500"));
    }

    @Test
    void testParseMissingTimeZoneName() throws ReflectiveOperationException {
        final FastDateParser parser = new FastDateParser("yyyy-MM-dd z", TimeZones.GMT, Locale.US);
        final List<?> patterns = parser.getPatterns();
        final Object zonePattern = patterns.get(patterns.size() - 1);
        final Object cachedStrategy = FieldUtils.readField(zonePattern, "strategy", true);
        // The report supplies no concrete regex/TreeMap mismatch. Simulate a matched name missing
        // from the lookup using a private strategy instance, leaving the shared cache untouched.
        final Constructor<?> constructor = cachedStrategy.getClass().getDeclaredConstructor(Locale.class, Boolean.TYPE);
        constructor.setAccessible(true);
        final Object strategy = constructor.newInstance(Locale.US, Boolean.FALSE);
        final Map<?, ?> names = (Map<?, ?>) FieldUtils.readField(strategy, "tzNames", true);
        assertNotNull(names.remove("PST"));
        FieldUtils.writeField(zonePattern, "strategy", strategy, true);
        assertParseFailure(parser, "2024-01-01 PST", 11);
    }

    @ParameterizedTest
    @MethodSource(DATE_PARSER_PARAMETERS)
    void testParseNumerics(final TriFunction<String, TimeZone, Locale, DateParser> dpProvider)
        throws ParseException {
        final Calendar cal = Calendar.getInstance(NEW_YORK, Locale.US);
        cal.clear();
        cal.set(2003, Calendar.FEBRUARY, 10, 15, 33, 20);
        cal.set(Calendar.MILLISECOND, 989);

        final DateParser fdf = getInstance(dpProvider, "yyyyMMddHHmmssSSS", NEW_YORK, Locale.US);
        assertEquals(cal.getTime(), fdf.parse("20030210153320989"));
    }

    /**
     * Tests the date and error offset returned by {@link FastDateParser#parseObject(String)}.
     *
     * @throws ParseException If parsing the valid date fails.
     */
    @Test
    void testParseObject() throws ParseException {
        final DateParser parser = getInstance(null, YMD_SLASH, TimeZones.GMT, Locale.US);
        assertEquals(new Date(0), parser.parseObject("1970/01/01"));
        assertEquals(5, assertThrows(ParseException.class, () -> parser.parseObject("1970/xx/01")).getErrorOffset());
    }

    @Test
    void testParseOffset() {
        final DateParser parser = getInstance(YMD_SLASH);
        final Date date = parser.parse("Today is 2015/07/04", new ParsePosition(9));

        final Calendar cal = Calendar.getInstance();
        cal.clear();
        cal.set(2015, Calendar.JULY, 4);
        assertEquals(cal.getTime(), date);
    }

    @Test
    public void testParsePositionBeyondInputLength() {
        final String source = "Jan";
        final int startingIndex = 10;
        final String[] patterns = {"yyyy", "MM", "dd", "HH", "'x'", "-", "/", ":", " 'at' ", "MMM", "EEEE", "a", "z"};
        for (final String pattern : patterns) {
            final DateParser parser = getInstance(pattern);
            final ParsePosition pos1 = new ParsePosition(startingIndex);
            final Date date = parser.parse(source, pos1);
            assertNull(date);
            assertEquals(startingIndex, pos1.getIndex());
            assertEquals(startingIndex, pos1.getErrorIndex());
            final ParsePosition pos2 = new ParsePosition(startingIndex);
            final Calendar cal = Calendar.getInstance();
            final boolean success = parser.parse(source, pos2, cal);
            assertFalse(success);
            assertEquals(startingIndex, pos2.getIndex());
            assertEquals(startingIndex, pos2.getErrorIndex());
        }
    }

    @CartesianTest
    @CartesianTest.MethodFactory("testParsesFactory")
    // Check that all Locales can parse the formats we use
    void testParses(final String format, final Locale locale, final TimeZone timeZone, final int year) throws Exception {
        final Calendar cal = getEraStart(year, timeZone, locale);
        final Date centuryStart = cal.getTime();
        cal.set(Calendar.MONTH, 1);
        cal.set(Calendar.DAY_OF_MONTH, 10);
        final Date in = cal.getTime();
        final FastDateParser fastDateParser = new FastDateParser(format, timeZone, locale, centuryStart);
        validateSdfFormatFdpParseEquality(format, locale, timeZone, fastDateParser, in, year, centuryStart);
    }

    /**
     * Fails on Java 16 Early Access build 25 and above, last tested with build 36.
     */
    @Test
    void testParsesKnownJava16Ea25Failure() throws Exception {
        final String format = LONG_FORMAT;
        final int year = 2003;
        final Locale locale = new Locale.Builder().setLanguage("sq").setRegion("MK").build();
        assertEquals("sq_MK", locale.toString());
        assertNotNull(locale);
        final TimeZone timeZone = NEW_YORK;
        final Calendar cal = getEraStart(year, timeZone, locale);
        final Date centuryStart = cal.getTime();

        cal.set(Calendar.MONTH, 1);
        cal.set(Calendar.DAY_OF_MONTH, 10);
        final Date in = cal.getTime();

        final FastDateParser fastDateParser = new FastDateParser(format, timeZone, locale, centuryStart);
        validateSdfFormatFdpParseEquality(format, locale, timeZone, fastDateParser, in, year, centuryStart);
    }

    @ParameterizedTest
    @MethodSource(DATE_PARSER_PARAMETERS)
    void testParseUnicodeTextLookupFailure(final TriFunction<String, TimeZone, Locale, DateParser> dpProvider) {
        // Unicode regex folding accepts long s and dotted I, but the lower-case map keys differ.
        assertParseFailure(getInstance(dpProvider, "dd MMMM yyyy", TimeZones.GMT, Locale.US), "01 Augu\u017ft 2024", 3);
        assertParseFailure(getInstance(dpProvider, "yyyy-MM-dd EEEE", TimeZones.GMT, Locale.US), "2024-08-01 Thur\u017fday", 11);
        assertParseFailure(getInstance(dpProvider, "yyyy-MM-dd EEEE", TimeZones.GMT, Locale.US), "2024-08-02 FR\u0130DAY", 11);
    }

    @ParameterizedTest
    @MethodSource(DATE_PARSER_PARAMETERS)
    void testParseUnicodeTextLookupSuccess(final TriFunction<String, TimeZone, Locale, DateParser> dpProvider) throws ParseException {
        final DateParser turkish = getInstance(dpProvider, "dd MMMM yyyy", TimeZones.GMT, new Locale("tr", "TR"));
        // Root-locale fallback resolves ASCII I where Turkish lower-casing produces dotless i.
        assertEquals(turkish.parse("01 Nisan 2024"), turkish.parse("01 NISAN 2024"));
        final DateParser german = getInstance(dpProvider, "dd MMMM yyyy", TimeZones.GMT, Locale.GERMANY);
        assertEquals(german.parse("01 Oktober 2024"), german.parse("01 O\u212atober 2024"));
    }

    @ParameterizedTest
    @MethodSource(DATE_PARSER_PARAMETERS)
    void testParseValidTimeZoneOffsetBoundaries(final TriFunction<String, TimeZone, Locale, DateParser> dpProvider) {
        final String prefix = "2024-01-01T00:00:00";
        final String[][] cases = {
            { "X", "Z", "+00", "-00", "+23", "-23" },
            { "XX", "Z", "+0000", "-0000", "+2359", "-2359" },
            { "XXX", "Z", "+00:00", "-00:00", "+23:59", "-23:59" },
            { "ZZ", "Z", "+00:00", "-00:00", "+23:59", "-23:59" },
            { "Z", "+0000", "-0000", "+2359", "-2359", "GMT+0:00", "GMT-23:59" },
            { "z", "+0000", "-0000", "+2359", "-2359", "GMT+0:00", "GMT-23:59" }
        };
        for (final String[] testCase : cases) {
            final DateParser parser = getInstance(dpProvider, "yyyy-MM-dd'T'HH:mm:ss" + testCase[0], TimeZones.GMT, Locale.US);
            for (int i = 1; i < testCase.length; i++) {
                final String source = prefix + testCase[i];
                final ParsePosition position = new ParsePosition(0);
                assertNotNull(parser.parse(source, position), source);
                assertEquals(source.length(), position.getIndex(), source);
                assertEquals(-1, position.getErrorIndex(), source);
            }
        }
    }

    /**
     * Tests that a numeric field containing only whitespace fails even when the parse index reaches the end of the input.
     *
     * @param dpProvider The date parser factory.
     */
    @ParameterizedTest
    @MethodSource(DATE_PARSER_PARAMETERS)
    void testParseWhitespaceOnlyNumericField(final TriFunction<String, TimeZone, Locale, DateParser> dpProvider) {
        final DateParser parser = getInstance(dpProvider, "yyyy-MM-dd", TimeZones.GMT, Locale.US);
        for (final String source : new String[] { "   ", "1970-01-   " }) {
            assertParseFailure(parser, source, source.length());
        }
    }

    @ParameterizedTest
    @MethodSource(DATE_PARSER_PARAMETERS)
    void testParseZone(final TriFunction<String, TimeZone, Locale, DateParser> dpProvider)
        throws ParseException {
        final Calendar cal = Calendar.getInstance(NEW_YORK, Locale.US);
        cal.clear();
        cal.set(2003, Calendar.JULY, 10, 16, 33, 20);

        final DateParser fdf = getInstance(dpProvider, yMdHmsSZ, NEW_YORK, Locale.US);

        assertEquals(cal.getTime(), fdf.parse("2003-07-10T15:33:20.000 -0500"));
        assertEquals(cal.getTime(), fdf.parse("2003-07-10T15:33:20.000 GMT-05:00"));
        assertEquals(cal.getTime(), fdf.parse("2003-07-10T16:33:20.000 Eastern Daylight Time"));
        assertEquals(cal.getTime(), fdf.parse("2003-07-10T16:33:20.000 EDT"));

        cal.setTimeZone(TimeZones.getTimeZone("GMT-3"));
        cal.set(2003, Calendar.FEBRUARY, 10, 9, 0, 0);

        assertEquals(cal.getTime(), fdf.parse("2003-02-10T09:00:00.000 -0300"));

        cal.setTimeZone(TimeZones.getTimeZone("GMT+5"));
        cal.set(2003, Calendar.FEBRUARY, 10, 15, 5, 6);

        assertEquals(cal.getTime(), fdf.parse("2003-02-10T15:05:06.000 +0500"));
    }

    @Test
    void testPatternMatches() {
        final DateParser parser = getInstance(yMdHmsSZ);
        assertEquals(yMdHmsSZ, parser.getPattern());
    }

    @ParameterizedTest
    @MethodSource(DATE_PARSER_PARAMETERS)
    void testQuotes(final TriFunction<String, TimeZone, Locale, DateParser> dpProvider) throws ParseException {
        final Calendar cal = Calendar.getInstance(NEW_YORK, Locale.US);
        cal.clear();
        cal.set(2003, Calendar.FEBRUARY, 10, 15, 33, 20);
        cal.set(Calendar.MILLISECOND, 989);

        final DateParser fdf = getInstance(dpProvider, "''yyyyMMdd'A''B'HHmmssSSS''", NEW_YORK, Locale.US);
        assertEquals(cal.getTime(), fdf.parse("'20030210A'B153320989'"));
    }

    private void testSdfAndFdp(final TriFunction<String, TimeZone, Locale, DateParser> dbProvider, final String format,
        final String date, final boolean shouldFail) throws Exception {
        Date dfdp = null;
        Date dsdf = null;
        Throwable f = null;
        Throwable s = null;

        try {
            final SimpleDateFormat sdf = new SimpleDateFormat(format, Locale.US);
            sdf.setTimeZone(NEW_YORK);
            dsdf = sdf.parse(date);
            assertFalse(shouldFail, "Expected SDF failure, but got " + dsdf + " for [" + format + ", " + date + "]");
        } catch (final Exception e) {
            s = e;
            if (!shouldFail) {
                throw e;
            }
        }

        try {
            final DateParser fdp = getInstance(dbProvider, format, NEW_YORK, Locale.US);
            dfdp = fdp.parse(date);
            assertFalse(shouldFail, "Expected FDF failure, but got " + dfdp + " for [" + format + ", " + date + "]");
        } catch (final Exception e) {
            f = e;
            if (!shouldFail) {
                throw e;
            }
        }
        // SDF and FDF should produce equivalent results
        assertEquals(f == null, s == null, "Should both or neither throw Exceptions");
        assertEquals(dsdf, dfdp, "Parsed dates should be equal");
    }

    /**
     * Test case for {@link FastDateParser#FastDateParser(String, TimeZone, Locale)}.
     *
     * @throws ParseException Thrown if an operation in the test fails.
     */
    @Test
    @ReadsDefaultLocale
    @ReadsDefaultTimeZone
    void testShortDateStyleWithLocales() throws ParseException {
        DateParser fdf = getDateInstance(FastDateFormat.SHORT, Locale.US);
        final Calendar cal = Calendar.getInstance();
        cal.clear();

        cal.set(2004, Calendar.FEBRUARY, 3);
        assertEquals(cal.getTime(), fdf.parse("2/3/04"));

        fdf = getDateInstance(FastDateFormat.SHORT, SWEDEN);
        assertEquals(cal.getTime(), fdf.parse("2004-02-03"));
    }

    @ParameterizedTest
    @MethodSource(DATE_PARSER_PARAMETERS)
    void testSpecialCharacters(final TriFunction<String, TimeZone, Locale, DateParser> dpProvider)
        throws Exception {
        testSdfAndFdp(dpProvider, "q", "", true); // bad pattern character (at present)
        testSdfAndFdp(dpProvider, "Q", "", true); // bad pattern character
        testSdfAndFdp(dpProvider, "$", "$", false); // OK
        testSdfAndFdp(dpProvider, "?.d", "?.12", false); // OK
        testSdfAndFdp(dpProvider, "''yyyyMMdd'A''B'HHmmssSSS''", "'20030210A'B153320989'", false); // OK
        testSdfAndFdp(dpProvider, "''''yyyyMMdd'A''B'HHmmssSSS''", "''20030210A'B153320989'", false); // OK
        testSdfAndFdp(dpProvider, "'$\\Ed'", "$\\Ed", false); // OK

        // quoted characters are case-sensitive
        testSdfAndFdp(dpProvider, "'QED'", "QED", false);
        testSdfAndFdp(dpProvider, "'QED'", "qed", true);
        // case-sensitive after insensitive Month field
        testSdfAndFdp(dpProvider, "yyyy-MM-dd 'QED'", "2003-02-10 QED", false);
        testSdfAndFdp(dpProvider, "yyyy-MM-dd 'QED'", "2003-02-10 qed", true);
    }

    /**
     * Mutating the TimeZone passed to the constructor or returned by the getter must not change the parser.
     */
    @Test
    void testTimeZoneIsCopied() throws ParseException {
        final TimeZone timeZone = TimeZones.getTimeZone("UTC");
        final FastDateParser parser = new FastDateParser("yyyy-MM-dd HH:mm", timeZone, Locale.US);
        timeZone.setRawOffset(5 * 3_600_000);
        assertEquals(new Date(0), parser.parse("1970-01-01 00:00"));
        parser.getTimeZone().setRawOffset(5 * 3_600_000);
        assertEquals(TimeZones.getTimeZone("UTC"), parser.getTimeZone());
        assertEquals(new Date(0), parser.parse("1970-01-01 00:00"));
    }

    @Test
    @ReadsDefaultLocale
    void testTimeZoneMatches() {
        assertEquals(REYKJAVIK, getInstance(yMdHmsSZ, REYKJAVIK).getTimeZone());
    }

    /**
     * Tests that the diagnostic string includes the parser configuration and the parsed pattern fields.
     */
    @Test
    void testToStringAll() {
        final String pattern = "yyyy MMM 'at' XXX z";
        final String description = new FastDateParser(pattern, TimeZones.GMT, Locale.US).toStringAll();
        assertTrue(description.contains("pattern=" + pattern));
        assertTrue(description.contains("locale=" + Locale.US));
        assertTrue(description.contains("formatField= at "));
    }

    @Test
    void testToStringContainsName() {
        assertTrue(getInstance(YMD_SLASH).toString().startsWith("FastDate"));
    }

    // we cannot use historic dates to test time zone parsing, some time zones have second offsets
    // as well as hours and minutes which makes the z formats a low fidelity round trip
    @ParameterizedTest
    @MethodSource("org.apache.commons.lang3.LocaleUtils#availableLocaleList()")
    void testTzParses(final Locale locale) throws Exception {
        // Check that all Locales can parse the time formats we use
        final FastDateParser fdp = new FastDateParser("yyyy/MM/dd z", TimeZone.getDefault(), locale);
        for (final TimeZone timeZone : new TimeZone[] { NEW_YORK, REYKJAVIK, TimeZones.GMT }) {
            final Calendar cal = Calendar.getInstance(timeZone, locale);
            cal.clear();
            cal.set(Calendar.YEAR, 2000);
            cal.set(Calendar.MONTH, 1);
            cal.set(Calendar.DAY_OF_MONTH, 10);
            final Date expected = cal.getTime();
            final Date actual = fdp.parse("2000/02/10 " + timeZone.getDisplayName(locale));
            assertEquals(expected, actual, "timeZone:" + timeZone.getID() + " locale:" + locale.getDisplayName());
        }
    }

    @Test
    void testWeekYearParsing() throws ParseException {
        // 'Y' must parse as a week year (resolved through Calendar.setWeekDate), matching both SimpleDateFormat
        // and FastDatePrinter's WeekYear rule, instead of silently mapping to the plain calendar year.
        final String[][] cases = {
            { "YYYY-MM-dd", "2025-12-29" }, // the ubiquitous YYYY-for-yyyy slip, at a year boundary
            { "YYYY-'W'ww-u", "2025-W01-1" },
            { "YYYY-'W'ww-u", "2020-W53-5" },
            { "YYYY-'W'ww", "2024-W15" },
            { "YY-MM-dd", "25-12-29" },
            { "YYYY", "2025" },
            { "yyyy-MM-dd", "2024-12-29" } // plain calendar year is unaffected
        };
        for (final Locale locale : new Locale[] { Locale.US, Locale.GERMANY }) {
            for (final String[] testCase : cases) {
                final SimpleDateFormat sdf = new SimpleDateFormat(testCase[0], locale);
                final DateParser fdp = getInstance(testCase[0], locale);
                assertEquals(sdf.parse(testCase[1]), fdp.parse(testCase[1]),
                        "Pattern " + testCase[0] + " input " + testCase[1] + " locale " + locale);
            }
        }
    }

    /**
     * Tests that week year zero round-trips with an explicit BC era before or after the week date.
     *
     * @param pattern The week-date pattern.
     * @param year The year BC.
     * @param text The expected text for July 15 of that year.
     */
    @ParameterizedTest
    @CsvSource({
        "G YYYY-'W'ww-u,  1, BC 0000-W29-4",
        "YYYY-'W'ww-u G,  1, 0000-W29-4 BC"
    })
    void testWeekYearParsingBcRoundTrip(final String pattern, final int year, final String text) {
        final FastDateFormat format = FastDateFormat.getInstance(pattern, TimeZones.GMT, Locale.US);
        final Calendar calendar = new GregorianCalendar(TimeZones.GMT, Locale.US);
        calendar.clear();
        calendar.set(Calendar.ERA, GregorianCalendar.BC);
        calendar.set(year, Calendar.JULY, 15);
        final Date expected = calendar.getTime();
        assertEquals(text, format.format(expected));
        calendar.clear();
        final ParsePosition position = new ParsePosition(2);
        final String input = "##" + text;
        assertTrue(format.parse(input, position, calendar));
        assertEquals(input.length(), position.getIndex());
        assertEquals(-1, position.getErrorIndex());
        assertEquals(expected, calendar.getTime());
    }

    /**
     * Tests that reusing a calendar for week dates with and without an explicit era matches {@link SimpleDateFormat}.
     *
     * @param pattern The week-date pattern.
     * @param first The date that initializes the calendar.
     * @param second The next date to parse into the same calendar.
     * @throws ParseException If the reference parser rejects either date.
     */
    @ParameterizedTest
    @CsvSource({
        "G YYYY-'W'ww-u,    BC 0042-W29-1,   BC 0041-W20-4",
        "YYYY-'W'ww-u,      0001-W29-1,      2024-W01-7"
    })
    void testWeekYearParsingEra(final String pattern, final String first, final String second) throws ParseException {
        final SimpleDateFormat reference = new SimpleDateFormat(pattern, Locale.US);
        reference.setTimeZone(TimeZones.GMT);
        final FastDateParser parser = new FastDateParser(pattern, TimeZones.GMT, Locale.US);
        final Calendar calendar = new GregorianCalendar(TimeZones.GMT, Locale.US);
        calendar.clear();
        for (final String text : new String[] { first, second }) {
            final ParsePosition position = new ParsePosition(0);
            assertTrue(parser.parse(text, position, calendar));
            assertEquals(text.length(), position.getIndex());
            assertEquals(-1, position.getErrorIndex());
            assertEquals(reference.parse(text), calendar.getTime());
        }
    }

    /**
     * Tests that the parser rejects malformed signs, out-of-range week years, negative calendar years, and negative week numbers.
     *
     * @param pattern The date pattern.
     * @param input The invalid input.
     * @param errorIndex The expected start of the invalid field.
     */
    @ParameterizedTest
    @CsvSource({
        "YYYY, -, 0",
        "YYYY, --41, 0",
        "YYYY, +41, 0",
        "YYYY, -2147483649, 0",
        "YYYYwwu, -2147483649291, 0",
        "yyyy YYYY, -0041 2024, 0",
        "YYYY yyyy, 2024 -0041, 5",
        "YYYY-ww, 2024--1, 5"
    })
    void testWeekYearParsingInvalidSign(final String pattern, final String input, final int errorIndex) {
        assertParseFailure(new FastDateParser(pattern, TimeZones.GMT, Locale.US), input, errorIndex);
    }

    /**
     * Tests that the last unquoted year field takes precedence, as in {@link SimpleDateFormat}.
     *
     * @param pattern The pattern containing both calendar and week years.
     * @param input The text to parse.
     * @param expectedDate The expected ISO date in UTC.
     * @throws ParseException If the reference parser rejects the input.
     */
    @ParameterizedTest
    @CsvSource({
        "YYYY yyyy-MM-dd,          2024 2024-07-16,        2024-07-16",
        "YYYY yyyy-MM-dd,          2025 2024-12-30,        2024-12-30",
        "YYYY-'W'ww-u yyyy-MM-dd,  2025-W01-1 2024-12-30,  2024-12-30",
        "yyyy-MM-dd YYYY,          2024-07-16 2024,        2024-01-01",
        "yyyy-MM-dd YYYY-'W'ww-u,  2024-12-30 2025-W01-1,  2024-12-30",
        "yyyy YYYY yyyy-MM-dd 'Y', 2023 2024 2024-07-16 Y, 2024-07-16",
        "YYYY yyyy-MM-dd YYYY 'y', 2023 2024-07-16 2025 y, 2024-12-30",
        "YYYY yy-MM-dd,            2025 24-12-30,          2024-12-30",
        "YY yy-MM-dd,              24 24-07-16,            2024-07-16"
    })
    void testWeekYearParsingMixedYears(final String pattern, final String input, final String expectedDate) throws ParseException {
        final Date centuryStart = Date.from(Instant.parse("1950-01-01T00:00:00Z"));
        final SimpleDateFormat reference = new SimpleDateFormat(pattern, Locale.GERMANY);
        reference.setTimeZone(TimeZones.GMT);
        reference.set2DigitYearStart(centuryStart);
        final Date expected = Date.from(Instant.parse(expectedDate + "T00:00:00Z"));
        assertEquals(expected, reference.parse(input));
        final DateParser parser = new FastDateParser(pattern, TimeZones.GMT, Locale.GERMANY, centuryStart);
        final ParsePosition position = new ParsePosition(0);
        final Date actual = parser.parse(input, position);
        assertEquals(input.length(), position.getIndex());
        assertEquals(-1, position.getErrorIndex());
        assertEquals(expected, actual);
    }

    @ParameterizedTest
    @MethodSource("weekYearParsingOutOfRangeDayOfWeekParameters")
    void testWeekYearParsingOutOfRangeDayOfWeek(final String pattern, final String input, final Locale locale) throws ParseException {
        // An out-of-range 'u' value must be adjusted leniently like SimpleDateFormat (java.text.CalendarBuilder folds the overflow into the
        // week number), not passed to Calendar.setWeekDate, which throws IllegalArgumentException for a day of week outside 1..7.
        final SimpleDateFormat sdf = new SimpleDateFormat(pattern, locale);
        final DateParser parser = getInstance(pattern, locale);
        final Date expected = sdf.parse(input);
        assertEquals(expected, parser.parse(input));
        final ParsePosition pos = new ParsePosition(0);
        assertEquals(expected, parser.parse(input, pos));
        assertEquals(input.length(), pos.getIndex());
        final Calendar calendar = Calendar.getInstance(parser.getTimeZone(), locale);
        calendar.clear();
        calendar.setLenient(true);
        final ParsePosition calendarPos = new ParsePosition(0);
        assertTrue(parser.parse(input, calendarPos, calendar));
        assertEquals(expected, calendar.getTime());
        assertEquals(input.length(), calendarPos.getIndex());
    }

    /**
     * Tests the widths of adjacent week-year, week, and day fields.
     *
     * @param pattern The week-date pattern.
     * @param text The week date to parse.
     * @param weekYear The expected week year.
     */
    @ParameterizedTest
    @CsvSource({
        "Ywwu,    1291,   2001",
        "YYYwwu,  041291, 41"
    })
    void testWeekYearParsingShortAdjacentFields(final String pattern, final String text, final int weekYear) {
        final Date centuryStart = Date.from(Instant.parse("1950-01-01T00:00:00Z"));
        final FastDateParser parser = new FastDateParser(pattern, TimeZones.GMT, Locale.US, centuryStart);
        final Calendar calendar = new GregorianCalendar(TimeZones.GMT, Locale.US);
        calendar.clear();
        final ParsePosition position = new ParsePosition(0);
        assertTrue(parser.parse(text + "tail", position, calendar));
        assertEquals(text.length(), position.getIndex());
        assertEquals(-1, position.getErrorIndex());
        assertEquals(weekYear, calendar.getWeekYear());
        assertEquals(29, calendar.get(Calendar.WEEK_OF_YEAR));
        assertEquals(Calendar.MONDAY, calendar.get(Calendar.DAY_OF_WEEK));
    }

    @ParameterizedTest
    @MethodSource("weekYearParsingStrictDayOfWeekParameters")
    void testWeekYearParsingStrictDayOfWeek(final int dayOfWeek, final Locale locale) throws ParseException {
        final String pattern = "YYYY-'W'ww-u";
        final DateParser parser = getInstance(pattern, locale);
        final SimpleDateFormat sdf = new SimpleDateFormat(pattern, locale);
        sdf.setLenient(false);
        final String input = "2025-W01-" + dayOfWeek;
        final Calendar calendar = Calendar.getInstance(parser.getTimeZone(), locale);
        calendar.clear();
        calendar.setLenient(false);
        final ParsePosition pos = new ParsePosition(0);
        if (dayOfWeek >= 1 && dayOfWeek <= 7) {
            assertTrue(parser.parse(input, pos, calendar));
            assertEquals(sdf.parse(input), calendar.getTime());
            assertEquals(input.length(), pos.getIndex());
        } else {
            // Zero must remain invalid instead of being converted to Calendar.SUNDAY.
            assertThrows(ParseException.class, () -> sdf.parse(input));
            assertThrows(IllegalArgumentException.class, () -> parser.parse(input, pos, calendar));
        }
    }

    /**
     * Tests that a parsed offset applies to a week date that falls in the previous calendar year.
     *
     * @param field The time zone pattern.
     * @param offset The time zone offset to parse.
     * @throws ParseException If either parser rejects the week date.
     */
    @ParameterizedTest
    @CsvSource({ "XXX, +05:30", "Z, +0530", "z, GMT+05:30" })
    void testWeekYearParsingTimeZoneOffset(final String field, final String offset) throws ParseException {
        final String pattern = "YYYY-'W'ww-u HH:mm " + field;
        final String input = "2020-W01-1 00:15 " + offset;
        final Date expected = Date.from(Instant.parse("2019-12-29T18:45:00Z"));
        final SimpleDateFormat reference = new SimpleDateFormat(pattern, Locale.UK);
        reference.setTimeZone(TimeZones.GMT);
        assertEquals(expected, reference.parse(input));
        final DateParser parser = getInstance(null, pattern, TimeZones.GMT, Locale.UK);
        assertEquals(expected, parser.parse(input));
        final Calendar calendar = Calendar.getInstance(TimeZones.GMT, Locale.UK);
        calendar.clear();
        final ParsePosition position = new ParsePosition(0);
        assertTrue(parser.parse(input, position, calendar));
        assertEquals(input.length(), position.getIndex());
        assertEquals(-1, position.getErrorIndex());
        assertEquals("GMT+05:30", calendar.getTimeZone().getID());
        assertEquals(expected, calendar.getTime());
    }

    /**
     * Tests that a calendar without week dates rejects a negative year for {@code Y}.
     */
    @Test
    void testWeekYearParsingUnsupportedCalendar() {
        final Calendar calendar = Calendar.getInstance(TimeZones.GMT, FastDateParser.JAPANESE_IMPERIAL);
        calendar.clear();
        assertFalse(calendar.isWeekDateSupported());
        final FastDateParser parser = new FastDateParser("YYYY", TimeZones.GMT, Locale.US);
        final ParsePosition position = new ParsePosition(0);
        assertFalse(parser.parse("-0041", position, calendar));
        assertEquals(0, position.getIndex());
        assertEquals(0, position.getErrorIndex());
    }

    /**
     * Tests that an unsigned two-digit zero uses the century window for abbreviated week years.
     *
     * @param field The week-year pattern.
     * @param digits The week-year text.
     * @param weekYear The expected week year.
     * @throws ParseException If the reference parser rejects the date.
     */
    @ParameterizedTest
    @CsvSource({
        "Y,    00, 2000",
        "YY,   00, 2000"
    })
    void testWeekYearParsingZero(final String field, final String digits, final int weekYear) throws ParseException {
        final String pattern = field + "-'W'ww-u";
        final String text = digits + "-W29-4";
        final Date centuryStart = Date.from(Instant.parse("1950-01-01T00:00:00Z"));
        final SimpleDateFormat reference = new SimpleDateFormat(pattern, Locale.US);
        reference.setTimeZone(TimeZones.GMT);
        reference.set2DigitYearStart(centuryStart);
        final FastDateParser parser = new FastDateParser(pattern, TimeZones.GMT, Locale.US, centuryStart);
        final Calendar calendar = new GregorianCalendar(TimeZones.GMT, Locale.US);
        calendar.clear();
        final ParsePosition position = new ParsePosition(0);
        assertTrue(parser.parse(text, position, calendar));
        assertEquals(text.length(), position.getIndex());
        assertEquals(-1, position.getErrorIndex());
        assertEquals(weekYear, calendar.getWeekYear());
        assertEquals(reference.parse(text), calendar.getTime());
    }

    private void validateSdfFormatFdpParseEquality(final String formatStr, final Locale locale, final TimeZone timeZone,
        final FastDateParser fastDateParser, final Date inDate, final int year, final Date csDate) throws ParseException {
        final SimpleDateFormat sdf = new SimpleDateFormat(formatStr, locale);
        sdf.setTimeZone(timeZone);
        if (formatStr.equals(SHORT_FORMAT)) {
            sdf.set2DigitYearStart(csDate);
        }
        final String fmt = sdf.format(inDate);
//        System.out.printf("[Java %s] Date: '%s' formatted with '%s' -> '%s'%n", SystemUtils.JAVA_RUNTIME_VERSION, inDate,
//            formatStr, fmt);
        try {
            final Date out = fastDateParser.parse(fmt);
            assertEquals(inDate, out, "format: '" + formatStr + "', locale: '" + locale + "', time zone: '"
                + timeZone.getID() + "', year: " + year + ", parse: '" + fmt);
        } catch (final ParseException e) {
            LocaleProblems.assumeLocaleSupportedB(locale, e);
            if (year >= 1868 || !locale.getCountry().equals("JP")) {
                // LANG-978
                throw new AssertionFailedError("locale " + locale, e);
            }
        }
    }
}

