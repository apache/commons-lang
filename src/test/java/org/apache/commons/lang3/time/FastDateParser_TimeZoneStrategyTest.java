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

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.junit.jupiter.api.Assertions.fail;
import static org.junit.jupiter.api.Assumptions.assumeFalse;
import static org.junit.jupiter.api.Assumptions.assumeTrue;
import static org.mockito.ArgumentMatchers.anyString;
import static org.mockito.Mockito.mock;
import static org.mockito.Mockito.mockStatic;
import static org.mockito.Mockito.when;

import java.text.DateFormatSymbols;
import java.text.ParseException;
import java.text.ParsePosition;
import java.text.SimpleDateFormat;
import java.time.Instant;
import java.time.ZoneId;
import java.util.ArrayList;
import java.util.Calendar;
import java.util.Comparator;
import java.util.Date;
import java.util.List;
import java.util.Locale;
import java.util.Map;
import java.util.Map.Entry;
import java.util.Objects;
import java.util.Set;
import java.util.SimpleTimeZone;
import java.util.TimeZone;
import java.util.concurrent.atomic.AtomicInteger;

import org.apache.commons.lang3.AbstractLangTest;
import org.apache.commons.lang3.ArraySorter;
import org.apache.commons.lang3.JavaVersion;
import org.apache.commons.lang3.LocaleUtils;
import org.apache.commons.lang3.SystemUtils;
import org.junit.jupiter.api.AfterAll;
import org.junit.jupiter.api.Disabled;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.MethodSource;
import org.junit.jupiter.params.provider.ValueSource;
import org.junitpioneer.jupiter.DefaultLocale;
import org.junitpioneer.jupiter.DefaultTimeZone;
import org.junitpioneer.jupiter.ReadsDefaultLocale;
import org.junitpioneer.jupiter.ReadsDefaultTimeZone;
import org.mockito.MockedStatic;

/**
 * Tests {@link FastDateParser}.
 */
/* Make test reproducible */ @DefaultLocale(language = "en")
/* Make test reproducible */ @DefaultTimeZone(TimeZones.GMT_ID)
/* Make test reproducible */ @ReadsDefaultLocale
/* Make test reproducible */ @ReadsDefaultTimeZone
class FastDateParser_TimeZoneStrategyTest extends AbstractLangTest {

    private static final String UTC_FULL_NAME = "Coordinated Universal Time";
    private static final List<Locale> JAVA_11_FAILURES = new ArrayList<>();
    private static final List<Locale> JAVA_17_FAILURES = new ArrayList<>();
    private static final AtomicInteger FAILS = new AtomicInteger();

    @AfterAll
    public static void afterAll() {
        if (!JAVA_17_FAILURES.isEmpty()) {
            System.err.printf("Actual failures on Java 17+: %,d%n%s%n", JAVA_17_FAILURES.size(), JAVA_17_FAILURES);
        }
        if (!JAVA_11_FAILURES.isEmpty()) {
            System.err.printf("Actual failures on Java 11: %,d%n%s%n", JAVA_11_FAILURES.size(), JAVA_11_FAILURES);
        }
    }

    static Set<Entry<String, String>> getZoneIdStream() {
        return ZoneId.SHORT_IDS.entrySet();
    }

    private String[][] getZoneStringsSorted(final Locale locale) {
        return ArraySorter.sort(DateFormatSymbols.getInstance(locale).getZoneStrings(), Comparator.comparing(array -> array[0]));
    }

    @ParameterizedTest
    @ValueSource(booleans = { false, true })
    void testGmtPrefixDoesNotTruncateDisplayName(final boolean iso8601Extended) {
        final String zoneName = "GMT Example Time";
        final TimeZone timeZone = TimeZone.getTimeZone("GMT+05:30");
        final DateFormatSymbols symbols = new DateFormatSymbols(Locale.US);
        symbols.setZoneStrings(new String[][] { { timeZone.getID(), zoneName, zoneName, zoneName, zoneName } });
        final FastDateParser.TimeZoneStrategy strategy;
        try (MockedStatic<DateFormatSymbols> symbolFactory = mockStatic(DateFormatSymbols.class)) {
            symbolFactory.when(() -> DateFormatSymbols.getInstance(Locale.US)).thenReturn(symbols);
            strategy = new FastDateParser.TimeZoneStrategy(Locale.US, iso8601Extended);
        }
        final Calendar calendar = Calendar.getInstance(TimeZones.GMT, Locale.US);
        calendar.clear();
        final ParsePosition position = new ParsePosition(0);
        assertTrue(strategy.parse(new FastDateParser("z", TimeZones.GMT, Locale.US), calendar, zoneName, position, 0));
        assertEquals(zoneName.length(), position.getIndex());
        assertEquals(-1, position.getErrorIndex());
        assertEquals(timeZone.getRawOffset(), calendar.get(Calendar.ZONE_OFFSET));
        assertEquals(0, calendar.get(Calendar.DST_OFFSET));
    }

    @ParameterizedTest
    @CsvSource({ "false, GMT", "false, gmt", "false, GmT", "true, GMT", "true, gmt", "true, GmT" })
    void testGmtWithoutDisplayNameAlias(final boolean iso8601Extended, final String zoneName) {
        final DateFormatSymbols symbols = new DateFormatSymbols(Locale.US);
        symbols.setZoneStrings(new String[][] { { "GMT", "Greenwich Mean Time", "GMT", "Greenwich Mean Time", "GMT" } });
        // Do not let another time zone's display name supply a GMT alias.
        final TimeZone aliasZone = mock(TimeZone.class);
        when(aliasZone.getDisplayName(Locale.US)).thenReturn("Example Standard Time");
        final FastDateParser.TimeZoneStrategy strategy;
        try (MockedStatic<DateFormatSymbols> symbolFactory = mockStatic(DateFormatSymbols.class);
                MockedStatic<TimeZones> timeZones = mockStatic(TimeZones.class)) {
            symbolFactory.when(() -> DateFormatSymbols.getInstance(Locale.US)).thenReturn(symbols);
            timeZones.when(() -> TimeZones.getTimeZone(anyString())).thenReturn(aliasZone);
            strategy = new FastDateParser.TimeZoneStrategy(Locale.US, iso8601Extended);
        }
        final Calendar calendar = Calendar.getInstance(TimeZone.getTimeZone("GMT+05:30"), Locale.US);
        final String source = "##" + zoneName;
        final ParsePosition position = new ParsePosition(2);
        assertTrue(strategy.parse(null, calendar, source, position, 0));
        assertEquals(0, calendar.getTimeZone().getRawOffset());
        assertEquals(source.length(), position.getIndex());
        assertEquals(-1, position.getErrorIndex());
    }

    /**
     * Tests that known short {@link ZoneId}s still parse since all short IDs are deprecated starting in Java 25, but are not removed.
     *
     * TODO: Why don't all short IDs parse, even on Java 8?
     *
     * @throws ParseException Thrown on test failure.
     */
    @ParameterizedTest
    @ValueSource(strings = { "ACT", "CST" })
    @ReadsDefaultLocale
    void testJava25DeprecatedZoneId(final String shortId) throws ParseException {
        final FastDateParser parser = new FastDateParser("dd.MM.yyyy HH:mm:ss z", TimeZone.getTimeZone(shortId), Locale.getDefault());
        final Date date1 = parser.parse("26.10.2014 02:00:00 " + shortId);
        // 1) parsing returns a value and doesn't throw.
        assertNotNull(date1);
        // 2) Something reasonable, note that getYear() subtracts 1900.
        assertEquals(2014, date1.getYear() + 1900);
    }

    /**
     * Tests that {@link ZoneId#SHORT_IDS} keys and values still works as they are deprecated starting in Java 25, but not removed yet.
     *
     * TODO: Why don't all short IDs parse, even on Java 8?
     *
     * @throws ParseException Thrown on test failure.
     */
    @Disabled
    @ParameterizedTest
    @MethodSource("getZoneIdStream")
    void testJava25DeprecatedZoneIds(final Map.Entry<String, String> entry) throws ParseException {
        final FastDateParser parser = new FastDateParser("dd.MM.yyyy HH:mm:ss z", TimeZone.getDefault(), Locale.GERMAN);
        final Date date1 = parser.parse("26.10.2014 02:00:00 " + entry.getKey());
        final Date date2 = parser.parse("26.10.2014 02:00:00 " + entry.getValue());
        assertNotEquals(date1.getTime(), date2.getTime());
    }

    @Test
    void testLang1219() throws ParseException {
        final FastDateParser parser = new FastDateParser("dd.MM.yyyy HH:mm:ss z", TimeZone.getDefault(), Locale.GERMAN);
        final Date summer = parser.parse("26.10.2014 02:00:00 MESZ");
        final Date standard = parser.parse("26.10.2014 02:00:00 MEZ");
        assertNotEquals(summer.getTime(), standard.getTime());
    }

    /**
     * Tests that a time zone name shared by several time zones is read as the parser's own time zone, like {@link SimpleDateFormat} does.
     *
     * @throws ParseException Thrown on test failure.
     */
    @ParameterizedTest
    // @formatter:off
    @CsvSource({
        "Asia/Kolkata,        en-US, 2026-01-15T12:00:00Z",
        "Asia/Jerusalem,      en-IN, 2026-01-15T12:00:00Z",
        "Asia/Shanghai,       en-US, 2019-02-12T08:07:53Z",
        "Asia/Shanghai,       zh-CN, 2026-07-15T12:00:00Z",
        "America/Sao_Paulo,   en-US, 2019-01-15T12:00:00Z",
        "Asia/Manila,         en-US, 2026-01-15T12:00:00Z",
        "America/Chicago,     en-US, 2026-01-15T12:00:00Z",
        "America/Chicago,     en-US, 2026-07-15T12:00:00Z",
        "America/Havana,      en-US, 2026-01-15T12:00:00Z",
        "America/Havana,      en-US, 2026-07-15T12:00:00Z",
        "America/New_York,    de-DE, 2026-01-15T12:00:00Z",
        "America/New_York,    de-DE, 2026-07-15T12:00:00Z",
        "Africa/Windhoek,     en-US, 2026-01-15T12:00:00Z",
        "Africa/Windhoek,     en-US, 2026-07-15T12:00:00Z",
        "Africa/Casablanca,   en-US, 2026-07-15T12:00:00Z",
        "America/Adak,        en-US, 1977-05-16T11:54:19Z",
        "Europe/Dublin,       en-US, 2026-07-15T12:00:00Z"
    })
    // @formatter:on
    void testLang1432(final String timeZoneId, final String languageTag, final String instant) throws ParseException {
        final TimeZone timeZone = TimeZone.getTimeZone(timeZoneId);
        final Locale locale = Locale.forLanguageTag(languageTag);
        final Date expected = Date.from(Instant.parse(instant));
        for (final String pattern : new String[] { "yyyy-MM-dd HH:mm:ss z", "z yyyy-MM-dd HH:mm:ss", "yyyy-MM-dd HH:mm:ss zzzz" }) {
            final SimpleDateFormat simpleDateFormat = new SimpleDateFormat(pattern, locale);
            simpleDateFormat.setTimeZone(timeZone);
            final FastDateFormat fastDateFormat = FastDateFormat.getInstance(pattern, timeZone, locale);
            final String source = fastDateFormat.format(expected);
            assertEquals(expected, simpleDateFormat.parse(source), source);
            assertEquals(expected, fastDateFormat.parse(source), source);
            assertEquals(expected, fastDateFormat.parse(source.toLowerCase(locale)), source);
        }
    }

    /**
     * Tests that the names of other time zones are still accepted, and that the time zone of the given Calendar does not matter.
     *
     * @throws ParseException Thrown on test failure.
     */
    @Test
    void testLang1432OtherZone() throws ParseException {
        final FastDateParser parser = new FastDateParser("yyyy-MM-dd HH:mm:ss z", TimeZone.getTimeZone("Asia/Kolkata"), Locale.US);
        assertEquals(Date.from(Instant.parse("2026-01-15T17:00:00Z")), parser.parse("2026-01-15 12:00:00 EST"));
        assertEquals(Date.from(Instant.parse("2026-07-15T16:00:00Z")), parser.parse("2026-07-15 12:00:00 EDT"));
        final Calendar calendar = Calendar.getInstance(TimeZones.GMT, Locale.US);
        calendar.clear();
        assertTrue(parser.parse("2026-01-15 12:00:00 IST", new ParsePosition(0), calendar));
        assertEquals(Date.from(Instant.parse("2026-01-15T06:30:00Z")), calendar.getTime());
    }

    /**
     * Tests that the daylight name of the parser's own time zone, which has no daylight saving today, is read as the time zone that has.
     *
     * @throws ParseException Thrown on test failure.
     */
    @ParameterizedTest
    // @formatter:off
    @CsvSource({
        "America/Phoenix, MDT,                    2026-07-15T18:00:00Z",
        "America/Phoenix, Mountain Daylight Time, 2026-07-15T18:00:00Z",
        "America/Panama,  EDT,                    2026-07-15T16:00:00Z",
        "Asia/Manila,     PDT,                    2026-07-15T19:00:00Z"
    })
    // @formatter:on
    void testLang1432DaylightNameOfOtherZone(final String timeZoneId, final String name, final String expected) throws ParseException {
        final FastDateParser parser = new FastDateParser("yyyy-MM-dd HH:mm:ss z", TimeZone.getTimeZone(timeZoneId), Locale.US);
        assertEquals(Date.from(Instant.parse(expected)), parser.parse("2026-07-15 12:00:00 " + name));
    }

    /**
     * Tests that a time zone replaces the offsets of an earlier one, both in the same text and in a Calendar that is used again.
     *
     * @throws ParseException Thrown on test failure.
     */
    @Test
    void testLang1432ReplacesOffsets() throws ParseException {
        final Date expected = Date.from(Instant.parse("2026-07-15T12:00:00Z"));
        final TimeZone timeZone = TimeZone.getTimeZone("America/New_York");
        for (final TimeZone zone : new TimeZone[] { timeZone, TimeZone.getTimeZone("Asia/Kolkata") }) {
            for (final String pattern : new String[] { "yyyy-MM-dd HH:mm:ss z Z", "yyyy-MM-dd HH:mm:ss z XXX", "yyyy-MM-dd HH:mm:ss z ZZ",
                    "Z z yyyy-MM-dd HH:mm:ss", "z XXX YYYY-'W'ww-u HH:mm:ss" }) {
                final FastDateFormat format = FastDateFormat.getInstance(pattern, zone, Locale.US);
                final String source = format.format(expected);
                assertEquals(expected, format.parse(source), source);
            }
        }
        final FastDateParser parser = new FastDateParser("yyyy-MM-dd HH:mm:ss z", timeZone, Locale.US);
        final Calendar calendar = Calendar.getInstance(timeZone, Locale.US);
        calendar.clear();
        for (final String source : new String[] { "2026-07-15 05:00:00 PDT", "2026-07-15 08:00:00 EDT", "2026-07-15 08:00:00 GMT-04:00",
                "2026-07-15 08:00:00 EDT", "2026-07-15 07:00:00 EST" }) {
            assertTrue(parser.parse(source, new ParsePosition(0), calendar), source);
            assertEquals(expected, calendar.getTime(), source);
        }
        // Again without reading the Calendar in between.
        assertTrue(parser.parse("2026-01-15 12:00:00 PST", new ParsePosition(0), calendar));
        assertTrue(parser.parse("2026-01-15 12:00:00 EST", new ParsePosition(0), calendar));
        assertEquals(Date.from(Instant.parse("2026-01-15T17:00:00Z")), calendar.getTime());
    }

    /**
     * Tests that the date decides between standard and daylight time if the parser's own time zone uses one name for both.
     *
     * @throws ParseException Thrown on test failure.
     */
    @Test
    void testLang1432SameNameForStandardAndDaylightTime() throws ParseException {
        final TimeZone timeZone = new SimpleTimeZone(-6 * 3_600_000, "Test/Same", Calendar.MARCH, 8, -Calendar.SUNDAY, 7_200_000, Calendar.NOVEMBER, 1,
                -Calendar.SUNDAY, 7_200_000) {
            private static final long serialVersionUID = 1L;

            @Override
            public String getDisplayName(final boolean daylight, final int style, final Locale locale) {
                return "CST";
            }
        };
        final FastDateParser parser = new FastDateParser("yyyy-MM-dd HH:mm:ss z", timeZone, Locale.US);
        assertEquals(Date.from(Instant.parse("2026-01-15T18:00:00Z")), parser.parse("2026-01-15 12:00:00 CST"));
        assertEquals(Date.from(Instant.parse("2026-07-15T17:00:00Z")), parser.parse("2026-07-15 12:00:00 CST"));
    }

    @ParameterizedTest
    @MethodSource("org.apache.commons.lang3.LocaleUtils#availableLocaleList()")
    void testTimeZoneStrategy_DateFormatSymbols(final Locale locale) {
        testTimeZoneStrategyPattern_DateFormatSymbols_getZoneStrings(locale);
    }

    @ParameterizedTest
    @MethodSource("org.apache.commons.lang3.LocaleUtils#availableLocaleList()")
    void testTimeZoneStrategy_TimeZone(final Locale locale) {
        testTimeZoneStrategyPattern_TimeZone_getAvailableIDs(locale);
    }

    private void testTimeZoneStrategyPattern(final Locale locale, final String timeZoneId) {
        final TimeZone timeZone = TimeZones.getTimeZone(timeZoneId);
        final String displayName = timeZone.getDisplayName(locale);
        final FastDateParser parser = new FastDateParser("z", timeZone, locale);
        try {
            parser.parse(displayName);
        } catch (final ParseException e) {
            final StringBuilder sb = new StringBuilder("chars: [");
            displayName.chars().forEach(c -> sb.append(c).append(", "));
            sb.append("], code points: [");
            displayName.codePoints().forEach(c -> sb.append(c).append(", "));
            sb.append("]");
            if (displayName.contains("\uFFFD")) {
                System.err.printf("TimeZone ID %s displayName contains Unicode character 'REPLACEMENT CHARACTER' (U+FFFD) in '%s'%n", timeZoneId, displayName);
            } else {
                // Missing "Zulu" or something else in broken JDK's GH builds?
                fail(String.format("displayName: '%s' for id: '%s', %s, exception: %s, %s, parser = %s", displayName, timeZoneId, sb.toString(), e,
                        toFailureMessage(locale, null, timeZone), parser.toStringAll()));
            }
        }
    }

    private void testTimeZoneStrategyPattern(final String languageTag, final String source) throws ParseException {
        final Locale locale = Locale.forLanguageTag(languageTag);
        final TimeZone timeZone = TimeZones.getTimeZone("Etc/UTC");
        assumeFalse(LocaleUtils.isLanguageUndetermined(locale), () -> toFailureMessage(locale, languageTag, timeZone));
        assumeTrue(LocaleUtils.isAvailableLocale(locale), () -> toFailureMessage(locale, languageTag, timeZone));
        final FastDateParser parser = new FastDateParser("z", timeZone, locale);
        parser.parse(source);
        testTimeZoneStrategyPattern_TimeZone_getAvailableIDs(locale);
    }

    private void testTimeZoneStrategyPattern_DateFormatSymbols_getZoneStrings(final Locale locale) {
        Objects.requireNonNull(locale, "locale");
        assumeFalse(LocaleUtils.isLanguageUndetermined(locale), () -> toFailureMessage(locale, null, null));
        assumeTrue(LocaleUtils.isAvailableLocale(locale), () -> toFailureMessage(locale, null, null));
        final String[][] zones = getZoneStringsSorted(locale);
        for (final String[] zone : zones) {
            for (int zIndex = 1; zIndex < zone.length; ++zIndex) {
                final String tzDisplay = zone[zIndex];
                if (tzDisplay == null) {
                    break;
                }
                final TimeZone timeZone = TimeZone.getDefault();
                final FastDateParser parser = new FastDateParser("z", timeZone, locale);
                // An exception will be thrown and the test will fail if parsing isn't successful
                try {
                    parser.parse(tzDisplay);
                } catch (final ParseException e) {
                    // Hack Start
                    // See failures on GitHub Actions builds for Java 17.
                    final String localeStr = locale.toString();
                    if (SystemUtils.isJavaVersionAtLeast(JavaVersion.JAVA_17)
                            && (localeStr.contains("_") || UTC_FULL_NAME.equals(tzDisplay) || "sommartid – Atyrau".equals(tzDisplay))) {
                        JAVA_17_FAILURES.add(locale);
                        // Mark as an assumption failure instead of a hard fail
                        // @formatter:off
                        System.err.printf(
                                "[%,d][%s] Java %s %s - Mark as an assumption failure instead of a hard fail: locale = '%s', parse = '%s'%n",
                                FAILS.incrementAndGet(),
                                Thread.currentThread().getName(),
                                SystemUtils.JAVA_VENDOR,
                                SystemUtils.JAVA_VM_VERSION,
                                localeStr, tzDisplay);
                        // @formatter:on
                        assumeTrue(false, localeStr);
                        continue;
                    }
                    if (SystemUtils.IS_JAVA_11 && (localeStr.contains("_") || UTC_FULL_NAME.equals(tzDisplay))) {
                        JAVA_11_FAILURES.add(locale);
                        // Mark as an assumption failure instead of a hard fail
                        // @formatter:off
                        System.err.printf(
                                "[%,d][%s] Java %s %s - Mark as an assumption failure instead of a hard fail: locale = '%s', parse = '%s'%n",
                                FAILS.incrementAndGet(),
                                Thread.currentThread().getName(),
                                SystemUtils.JAVA_VENDOR,
                                SystemUtils.JAVA_VM_VERSION,
                                localeStr, tzDisplay);
                        // @formatter:on
                        assumeTrue(false, localeStr);
                        continue;
                    }
                    // Hack End
                    fail(String.format("%s: with locale = %s, zIndex = %,d, tzDisplay = '%s', parser = '%s'", e, localeStr, zIndex, tzDisplay, parser), e);
                }
            }
        }
    }

    /**
     * Breaks randomly on GitHub for Locale "pt_PT", TimeZone "Etc/UTC" if we do not check if the Locale's language is "undetermined".
     *
     * @throws ParseException Thrown if an operation in the test fails.
     */
    private void testTimeZoneStrategyPattern_TimeZone_getAvailableIDs(final Locale locale) {
        Objects.requireNonNull(locale, "locale");
        assumeFalse(LocaleUtils.isLanguageUndetermined(locale), () -> toFailureMessage(locale, null, null));
        assumeTrue(LocaleUtils.isAvailableLocale(locale), () -> toFailureMessage(locale, null, null));
        for (final String timeZoneId : TimeZones.SORTED_AVAILABLE_IDS) {
            testTimeZoneStrategyPattern(locale, timeZoneId);
        }
    }

    @Test
    void testTimeZoneStrategyPattern_zh_HK_Hans() throws ParseException {
        testTimeZoneStrategyPattern("zh_HK_#Hans", "?????????");
    }

    /**
     * Breaks randomly on GitHub CI for Locale "pt_PT", TimeZone "Etc/UTC" if we do not check if the Locale's language is "undetermined".
     *
     * <pre>{@code
     * java.text.ParseException: Unparseable date: Horário do Meridiano de Greenwich: with tzDefault =
     * sun.util.calendar.ZoneInfo[id="Etc/UTC",offset=0,dstSavings=0,useDaylight=false,transitions=0,lastRule=null], locale = pt_LU, zones[][] size = '601',
     * zone[] size = '7', zIndex = 3, tzDisplay = 'Horário do Meridiano de Greenwich'
     * }</pre>
     *
     * @throws ParseException Thrown if an operation in the test fails.
     */
    @Test
    void testTimeZoneStrategyPatternPortugal_PT() throws ParseException {
        testTimeZoneStrategyPattern("pt_PT", "Horário do Meridiano de Greenwich");
    }

    /**
     * Breaks randomly on GitHub CI for Java 25 and Locale "pt_ST", TimeZone "Hora padrão de Damasco".
     *
     * @throws ParseException Thrown if an operation in the test fails.
     */
    @Test
    void testTimeZoneStrategyPatternPortugal_ST() throws ParseException {
        testTimeZoneStrategyPattern("pt_ST", "Hora padrão de Damasco");
    }

    /**
     * Breaks randomly on GitHub CI for Java 25 and Locale "pt_TL", TimeZone "Hora padrão de Damasco".
     *
     * @throws ParseException Thrown if an operation in the test fails.
     */
    @Test
    void testTimeZoneStrategyPatternPortugal_TL() throws ParseException {
        testTimeZoneStrategyPattern("pt_TL", "Hora padrão de Damasco");
    }

    /**
     * Breaks randomly on GitHub for Locale "sr_ME_#Cyrl", TimeZone "Etc/UTC" if we do not check if the Locale's language is "undetermined".
     *
     * <pre>{@code
     * java.text.ParseException: Unparseable date: Srednje vreme po Griniču: with tzDefault = sun.util.calendar.ZoneInfo[id="Etc/UTC",
     * offset=0,dstSavings=0,useDaylight=false,transitions=0,lastRule=null], locale = sr_ME_#Cyrl, zones[][] size = '601',
     * zone[] size = '7', zIndex = 3, tzDisplay = 'Srednje vreme po Griniču'
     * }</pre>
     *
     * @throws ParseException Thrown if an operation in the test fails.
     */
    @Test
    void testTimeZoneStrategyPatternSuriname() throws ParseException {
        testTimeZoneStrategyPattern("sr_ME_#Cyrl", "Srednje vreme po Griniču");
    }

    private String toFailureMessage(final Locale locale, final String languageTag, final TimeZone timeZone) {
        return String.format("locale = %s, languageTag = '%s', isAvailableLocale = %s, isLanguageUndetermined = %s, timeZone = %s", languageTag, locale,
                LocaleUtils.isAvailableLocale(locale), LocaleUtils.isLanguageUndetermined(locale), TimeZones.toTimeZone(timeZone));
    }
}
