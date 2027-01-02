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
import static org.junit.jupiter.api.Assertions.assertThrows;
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

    /**
     * Checks that parsing consumes the entire display name and selects its standard offset.
     *
     * @param iso8601Extended Whether to accept extended ISO 8601 offsets.
     * @param zoneName The display name to parse.
     * @param timeZone The expected time zone.
     * @param zoneStrings The zone names supplied to the strategy.
     */
    private static void assertZoneName(final boolean iso8601Extended, final String zoneName, final TimeZone timeZone, final String[]... zoneStrings) {
        assertZoneName(iso8601Extended, zoneName, timeZone, TimeZones.GMT, zoneStrings);
    }

    /**
     * Checks the offset parsed into a GMT calendar using the given parser time zone.
     *
     * @param iso8601Extended Whether to accept extended ISO 8601 offsets.
     * @param zoneName The complete name to parse.
     * @param timeZone The expected time zone.
     * @param parserZone The configured time zone of the parser.
     * @param zoneStrings The zone names supplied to the strategy.
     */
    private static void assertZoneName(final boolean iso8601Extended, final String zoneName, final TimeZone timeZone, final TimeZone parserZone,
            final String[]... zoneStrings) {
        final DateFormatSymbols symbols = new DateFormatSymbols(Locale.US);
        symbols.setZoneStrings(zoneStrings);
        final FastDateParser.TimeZoneStrategy strategy;
        try (MockedStatic<DateFormatSymbols> symbolFactory = mockStatic(DateFormatSymbols.class)) {
            symbolFactory.when(() -> DateFormatSymbols.getInstance(Locale.US)).thenReturn(symbols);
            strategy = new FastDateParser.TimeZoneStrategy(Locale.US, iso8601Extended);
        }
        final Calendar calendar = Calendar.getInstance(TimeZones.GMT, Locale.US);
        calendar.clear();
        final ParsePosition position = new ParsePosition(0);
        assertTrue(strategy.parse(new FastDateParser("z", parserZone, Locale.US), calendar, zoneName, position, 0));
        assertEquals(zoneName.length(), position.getIndex());
        assertEquals(-1, position.getErrorIndex());
        assertEquals(timeZone.getRawOffset(), calendar.get(Calendar.ZONE_OFFSET));
        assertEquals(0, calendar.get(Calendar.DST_OFFSET));
    }

    static Set<Entry<String, String>> getZoneIdStream() {
        return ZoneId.SHORT_IDS.entrySet();
    }

    private String[][] getZoneStringsSorted(final Locale locale) {
        return ArraySorter.sort(DateFormatSymbols.getInstance(locale).getZoneStrings(), Comparator.comparing(array -> array[0]));
    }

    /**
     * Tests that a shared short name uses the table offset when the caller's calendar has a different zone from the parser.
     */
    @Test
    void testDifferentCalendarZone() {
        final String name = "Example";
        final TimeZone parserZone = new SimpleTimeZone(0, "Example/Parser") {
            private static final long serialVersionUID = 1L;

            @Override
            public String getDisplayName(final boolean daylight, final int style, final Locale locale) {
                return name;
            }
        };
        final TimeZone zone = TimeZone.getTimeZone("GMT+05:30");
        assertZoneName(false, name, zone, parserZone, new String[] { zone.getID(), name, name, name, name });
    }

    @ParameterizedTest
    @ValueSource(booleans = { false, true })
    void testGmtPrefixDoesNotTruncateDisplayName(final boolean iso8601Extended) {
        final String zoneName = "GMT Example Time";
        final TimeZone timeZone = TimeZone.getTimeZone("GMT+05:30");
        assertZoneName(iso8601Extended, zoneName, timeZone, new String[] { timeZone.getID(), zoneName, zoneName, zoneName, zoneName });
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
        assertTrue(strategy.parse(new FastDateParser("z", TimeZones.GMT, Locale.US), calendar, source, position, 0));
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
     * Tests that an ambiguous standard abbreviation uses the configured time zone.
     *
     * @throws ParseException Thrown on test failure.
     */
    @ParameterizedTest
    @CsvSource({
        "Asia/Shanghai,   CST, 2019-02-12T08:07:53Z",
        "America/Chicago, CST, 2019-02-12T22:07:53Z",
        "Asia/Kolkata,    ist, 2019-02-12T10:37:53Z"
    })
    void testLang1432(final String zoneId, final String abbreviation, final String expected) throws ParseException {
        final FastDateFormat format = FastDateFormat.getInstance("EEE MMM dd HH:mm:ss zzz yyyy", TimeZone.getTimeZone(zoneId), Locale.US);
        assertEquals(Instant.parse(expected), format.parse("Tue Feb 12 16:07:53 " + abbreviation + " 2019").toInstant());
    }

    /**
     * Tests that computing calendar fields between parses does not change the interpretation of CST.
     */
    @Test
    void testLang1432Calendar() {
        final TimeZone zone = TimeZone.getTimeZone("Asia/Shanghai");
        final FastDateFormat format = FastDateFormat.getInstance("yyyy-MM-dd HH:mm:ss z", zone, Locale.US);
        final Calendar calendar = Calendar.getInstance(zone, Locale.US);
        calendar.setTimeInMillis(0);
        assertTrue(format.parse("2019-02-12 16:07:53 CST", new ParsePosition(0), calendar));
        assertEquals(Instant.parse("2019-02-12T08:07:53Z"), calendar.toInstant());
        assertEquals(16, calendar.get(Calendar.HOUR_OF_DAY));
        assertTrue(format.parse("2019-02-13 09:00:00 CST", new ParsePosition(0), calendar));
        assertEquals(Instant.parse("2019-02-13T01:00:00Z"), calendar.toInstant());
    }

    /**
     * Tests that a Phoenix parser honors Mountain Daylight Time.
     *
     * @throws ParseException Thrown on test failure.
     */
    @Test
    void testLang1432DaylightTime() throws ParseException {
        final FastDateFormat format = FastDateFormat.getInstance("yyyy-MM-dd HH:mm:ss z", TimeZone.getTimeZone("America/Phoenix"), Locale.US);
        assertEquals(Instant.parse("2026-07-15T18:00:00Z"), format.parse("2026-07-15 12:00:00 MDT").toInstant());
    }

    /**
     * Tests that Manila uses its historical standard offset of UTC+09:00 instead of today's UTC+08:00.
     *
     * @throws ParseException Thrown on test failure.
     */
    @Test
    void testLang1432HistoricalOffset() throws ParseException {
        final TimeZone zone = TimeZone.getTimeZone("Asia/Manila");
        assumeTrue("PST".equals(zone.getDisplayName(false, TimeZone.SHORT, Locale.US)));
        final FastDateFormat format = FastDateFormat.getInstance("yyyy-MM-dd HH:mm:ss z", zone, Locale.US);
        assertEquals(Instant.parse("1942-07-15T12:00:00Z"), format.parse("1942-07-15 21:00:00 PST").toInstant());
    }

    /**
     * Tests that parsing a numeric offset alone preserves the instant of an initialized calendar.
     */
    @Test
    void testLang1432NumericOffset() {
        final Calendar calendar = Calendar.getInstance(TimeZones.GMT, Locale.US);
        calendar.setTimeInMillis(0);
        final FastDateFormat format = FastDateFormat.getInstance("XXX", TimeZones.GMT, Locale.US);
        assertTrue(format.parse("+02:00", new ParsePosition(0), calendar));
        assertEquals(0L, calendar.getTimeInMillis());
    }

    /**
     * Tests that a Shanghai parser honors Eastern Standard Time.
     *
     * @throws ParseException Thrown on test failure.
     */
    @Test
    void testLang1432OtherTimeZone() throws ParseException {
        final FastDateFormat format = FastDateFormat.getInstance("yyyy-MM-dd HH:mm:ss z", TimeZone.getTimeZone("Asia/Shanghai"), Locale.US);
        assertEquals(Instant.parse("2019-02-12T21:07:53Z"), format.parse("2019-02-12 16:07:53 EST").toInstant());
    }

    /**
     * Tests that a week date uses the configured time zone to interpret CST.
     *
     * @throws ParseException Thrown on test failure.
     */
    @Test
    void testLang1432WeekDate() throws ParseException {
        final FastDateFormat format = FastDateFormat.getInstance("YYYY-'W'ww-u HH:mm:ss z", TimeZone.getTimeZone("Asia/Shanghai"), Locale.US);
        assertEquals(Instant.parse("2019-02-12T08:07:53Z"), format.parse("2019-W07-2 16:07:53 CST").toInstant());
    }

    /**
     * Tests overlapping names with different capitalization or an optional final period, and distinct names of equal length.
     *
     * @param otherName The competing name for a different offset.
     * @param zoneName The complete name to parse.
     */
    @ParameterizedTest
    @CsvSource({
        "Example central, Example Central Time",
        "Example., Example Time",
        "Example., Example!",
        "Example., ExampleX",
        "Example North, Example South"
    })
    void testLongestZoneName(final String otherName, final String zoneName) {
        final TimeZone timeZone = TimeZone.getTimeZone("GMT+08:00");
        final String[][] zoneStrings = {
            { "GMT-06:00", otherName, otherName, otherName, otherName },
            { timeZone.getID(), zoneName, zoneName, zoneName, zoneName }
        };
        assertZoneName(false, zoneName, timeZone, zoneStrings);
        assertZoneName(true, zoneName, timeZone, zoneStrings);
    }

    /**
     * Tests that missing display names do not prevent parsing the remaining standard name.
     */
    @Test
    void testNullZoneNames() {
        final TimeZone zone = TimeZone.getTimeZone("GMT+05:30");
        assertZoneName(false, "Example", zone, new String[] { zone.getID(), null, "Example", null, null });
    }

    /**
     * Tests that a shorter zone name still parses with or without its final period when a longer name shares its prefix.
     *
     * @param iso8601Extended Whether to accept extended ISO 8601 offsets.
     * @param zoneName The display name to parse.
     */
    @ParameterizedTest
    @CsvSource({ "false, Example", "false, Example.", "true, Example", "true, Example." })
    void testOptionalTrailingPeriod(final boolean iso8601Extended, final String zoneName) {
        final TimeZone timeZone = TimeZone.getTimeZone("GMT-06:00");
        assertZoneName(iso8601Extended, zoneName, timeZone,
                new String[] { timeZone.getID(), "Example.", "Example.", "Example.", "Example." },
                new String[] { "GMT+08:00", "Example Time", "Example Time", "Example Time", "Example Time" });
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

    /**
     * Tests that a Vietnamese time zone name round-trips both at the end of the input and before a literal.
     *
     * @param pattern The date and time pattern.
     */
    @ParameterizedTest
    @ValueSource(strings = { "yyyy-MM-dd HH:mm zzzz", "yyyy-MM-dd HH:mm zzzz'!'" })
    void testVietnameseZoneNameRoundTrip(final String pattern) {
        final FastDateFormat format = FastDateFormat.getInstance(pattern, TimeZone.getTimeZone("Asia/Makassar"), Locale.forLanguageTag("vi-VN"));
        final Date original = Date.from(Instant.parse("2020-01-15T04:00:00Z"));
        final String text = format.format(original);
        final ParsePosition position = new ParsePosition(0);
        final Date parsed = format.parse(text, position);
        assertEquals(text.length(), position.getIndex(), text);
        assertEquals(original, parsed, text);
    }

    /**
     * Tests that the end of a time zone name cannot also satisfy a required trailing literal.
     *
     * @throws ParseException If parsing the complete input fails.
     */
    @Test
    void testVietnameseZoneNameWithTrailingLiteral() throws ParseException {
        final Locale locale = Locale.forLanguageTag("vi-VN");
        final TimeZone zone = TimeZone.getTimeZone("Asia/Makassar");
        final String pattern = "yyyy-MM-dd HH:mm zzzz' Indonesia'";
        final SimpleDateFormat reference = new SimpleDateFormat(pattern, locale);
        reference.setTimeZone(zone);
        final FastDateFormat format = FastDateFormat.getInstance(pattern, zone, locale);
        final String text = "2020-01-15 12:00 " + zone.getDisplayName(false, TimeZone.LONG, locale);
        final ParseException expected = assertThrows(ParseException.class, () -> reference.parse(text), text);
        final ParseException actual = assertThrows(ParseException.class, () -> format.parse(text), text);
        assertEquals(text.length(), expected.getErrorOffset(), text);
        assertEquals(expected.getErrorOffset(), actual.getErrorOffset(), text);

        final String complete = text + " Indonesia";
        assertEquals(reference.parse(complete), format.parse(complete), complete);
    }

    private String toFailureMessage(final Locale locale, final String languageTag, final TimeZone timeZone) {
        return String.format("locale = %s, languageTag = '%s', isAvailableLocale = %s, isLanguageUndetermined = %s, timeZone = %s", languageTag, locale,
                LocaleUtils.isAvailableLocale(locale), LocaleUtils.isLanguageUndetermined(locale), TimeZones.toTimeZone(timeZone));
    }
}
