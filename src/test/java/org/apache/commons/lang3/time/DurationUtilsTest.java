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

import static org.apache.commons.lang3.LangAssertions.assertNullPointerException;
import static org.apache.commons.lang3.time.TimeTestFixtures.BEFORE_EPOCH;
import static org.apache.commons.lang3.time.TimeTestFixtures.FIXED_END;
import static org.apache.commons.lang3.time.TimeTestFixtures.withClock;
import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.junit.jupiter.api.Assertions.fail;

import java.io.IOException;
import java.lang.reflect.Proxy;
import java.time.DateTimeException;
import java.time.Duration;
import java.time.Instant;
import java.time.LocalDate;
import java.time.LocalDateTime;
import java.time.LocalTime;
import java.time.OffsetDateTime;
import java.time.OffsetTime;
import java.time.ZoneId;
import java.time.ZoneOffset;
import java.time.ZonedDateTime;
import java.time.chrono.ChronoZonedDateTime;
import java.time.chrono.Chronology;
import java.time.chrono.HijrahChronology;
import java.time.chrono.IsoChronology;
import java.time.chrono.JapaneseChronology;
import java.time.chrono.MinguoChronology;
import java.time.chrono.ThaiBuddhistChronology;
import java.time.temporal.ChronoField;
import java.time.temporal.ChronoUnit;
import java.time.temporal.Temporal;
import java.time.temporal.TemporalField;
import java.time.temporal.TemporalUnit;
import java.time.temporal.UnsupportedTemporalTypeException;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collections;
import java.util.List;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.stream.Stream;

import org.apache.commons.lang3.AbstractLangTest;
import org.apache.commons.lang3.function.FailableRunnable;
import org.apache.commons.lang3.math.NumberUtils;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.EnumSource;
import org.junit.jupiter.params.provider.MethodSource;
import org.junit.jupiter.params.provider.ValueSource;
import org.junitpioneer.jupiter.SetSystemProperty;
import org.junitpioneer.jupiter.SetSystemProperty.SetSystemProperties;

/**
 * Tests {@link DurationUtils}.
 */
class DurationUtilsTest extends AbstractLangTest {

    /**
     * A whole-second temporal with the full range of {@link ChronoField#INSTANT_SECONDS}. It can optionally report a zero nanosecond fraction.
     */
    private static final class EpochSeconds implements Temporal {

        private final boolean reportNanos;
        private final long seconds;

        private EpochSeconds(final long seconds, final boolean reportNanos) {
            this.seconds = seconds;
            this.reportNanos = reportNanos;
        }

        @Override
        public long getLong(final TemporalField field) {
            if (isSupported(field)) {
                return field == ChronoField.INSTANT_SECONDS ? seconds : 0;
            }
            throw new UnsupportedTemporalTypeException(field.toString());
        }

        @Override
        public boolean isSupported(final TemporalField field) {
            return field == ChronoField.INSTANT_SECONDS || reportNanos && field == ChronoField.NANO_OF_SECOND;
        }

        @Override
        public boolean isSupported(final TemporalUnit unit) {
            return unit == ChronoUnit.SECONDS;
        }

        @Override
        public Temporal plus(final long amountToAdd, final TemporalUnit unit) {
            if (isSupported(unit)) {
                return new EpochSeconds(Math.addExact(seconds, amountToAdd), reportNanos);
            }
            throw new UnsupportedTemporalTypeException(unit.toString());
        }

        @Override
        public long until(final Temporal endExclusive, final TemporalUnit unit) {
            if (isSupported(unit)) {
                final long delta = Math.subtractExact(endExclusive.getLong(ChronoField.INSTANT_SECONDS), seconds);
                // Count only complete seconds when the end is before the start.
                if (delta < 0 && endExclusive.isSupported(ChronoField.NANO_OF_SECOND) && endExclusive.getLong(ChronoField.NANO_OF_SECOND) != 0) {
                    return delta + 1;
                }
                return delta;
            }
            throw new UnsupportedTemporalTypeException(unit.toString());
        }

        @Override
        public Temporal with(final TemporalField field, final long newValue) {
            if (field == ChronoField.INSTANT_SECONDS) {
                return new EpochSeconds(newValue, reportNanos);
            }
            if (reportNanos && field == ChronoField.NANO_OF_SECOND && newValue == 0) {
                return this;
            }
            throw new UnsupportedTemporalTypeException(field.toString());
        }
    }

    /**
     * A start relative to the end instant supplied to {@link #until(Temporal, TemporalUnit)}. It supports time units but has no absolute date or time fields.
     */
    private static final class RelativeStart implements Temporal {

        private final Duration offset;

        private RelativeStart(final Duration offset) {
            this.offset = offset;
        }

        @Override
        public long getLong(final TemporalField field) {
            throw new UnsupportedTemporalTypeException(field.toString());
        }

        @Override
        public boolean isSupported(final TemporalField field) {
            return false;
        }

        @Override
        public boolean isSupported(final TemporalUnit unit) {
            return unit instanceof ChronoUnit && unit.isTimeBased();
        }

        @Override
        public Temporal plus(final long amountToAdd, final TemporalUnit unit) {
            if (isSupported(unit)) {
                return new RelativeStart(offset.plus(amountToAdd, unit));
            }
            throw new UnsupportedTemporalTypeException(unit.toString());
        }

        @Override
        public long until(final Temporal endExclusive, final TemporalUnit unit) {
            if (isSupported(unit)) {
                final Instant end = Instant.from(endExclusive);
                return end.plus(offset).until(end, unit);
            }
            throw new UnsupportedTemporalTypeException(unit.toString());
        }

        @Override
        public Temporal with(final TemporalField field, final long newValue) {
            throw new UnsupportedTemporalTypeException(field.toString());
        }
    }

    private static final Instant FUTURE = Instant.parse("2100-04-01T00:00:00.987654321Z");
    private static final Instant OVERLAP_EARLIER = Instant.parse("2024-11-03T05:30:00Z");
    private static final Instant OVERLAP_LATER = Instant.parse("2024-11-03T06:30:00Z");

    /**
     * Checks that adding the elapsed duration to the original instant gives the exact end instant.
     *
     * @param startInclusive The value passed to {@link DurationUtils#between(Temporal, Instant)}.
     * @param startInstant The instant represented by the start value.
     */
    private static void assertDurationToFixedEnd(final Temporal startInclusive, final Instant startInstant) {
        final Duration elapsed = assertDoesNotThrow(() -> DurationUtils.between(startInclusive, FIXED_END), startInclusive::toString);
        assertEquals(FIXED_END, startInstant.plus(elapsed), startInclusive::toString);
    }

    /**
     * Gets clock changes for both public {@code of} overloads, including a stationary clock and an interval crossing the epoch.
     *
     * @return The expected signed durations.
     */
    static Stream<Duration> ofDurations() {
        final Duration nano = Duration.ofNanos(1);
        final Duration secondAndNano = Duration.ofSeconds(1, 1);
        return Stream.of(secondAndNano.negated(), nano.negated(), Duration.ZERO, nano, secondAndNano, Duration.between(BEFORE_EPOCH, FIXED_END));
    }

    /**
     * Gets start values paired with the instants they represent, including both occurrences of 1:30 AM during the New York autumn overlap.
     *
     * @return The start values and their corresponding instants.
     */
    static Stream<Arguments> sinceStartInstants() {
        final ZoneId newYork = ZoneId.of("America/New_York");
        final Instant newYear = Instant.parse("2100-01-01T00:00:00.987654321Z");
        return Stream.of(
                Arguments.of(BEFORE_EPOCH, BEFORE_EPOCH),
                Arguments.of(Instant.MIN, Instant.MIN),
                Arguments.of(Instant.MAX, Instant.MAX),
                Arguments.of(Instant.EPOCH.atOffset(ZoneOffset.ofHoursMinutes(5, 30)), Instant.EPOCH),
                Arguments.of(Instant.EPOCH.atZone(ZoneId.of("Asia/Kolkata")), Instant.EPOCH),
                Arguments.of(BEFORE_EPOCH.atOffset(ZoneOffset.ofHours(-7)), BEFORE_EPOCH),
                Arguments.of(BEFORE_EPOCH.atZone(newYork), BEFORE_EPOCH),
                Arguments.of(newYear.atOffset(ZoneOffset.UTC), newYear),
                Arguments.of(newYear.atZone(newYork), newYear),
                Arguments.of(OVERLAP_EARLIER.atZone(newYork), OVERLAP_EARLIER),
                Arguments.of(OVERLAP_LATER.atZone(newYork), OVERLAP_LATER),
                Arguments.of(JapaneseChronology.INSTANCE.zonedDateTime(OVERLAP_LATER, newYork), OVERLAP_LATER),
                Arguments.of(OffsetDateTime.MIN, OffsetDateTime.MIN.toInstant()),
                Arguments.of(OffsetDateTime.MAX, OffsetDateTime.MAX.toInstant()));
    }

    /**
     * Gets date and time values that lack a date, time, or offset needed to identify an instant.
     *
     * @return The unsupported start values.
     */
    static Stream<Temporal> sinceUnsupportedStarts() {
        return Stream.of(LocalDate.of(2000, 1, 1), LocalTime.NOON, LocalDateTime.of(2000, 1, 1, 12, 0), OffsetTime.of(LocalTime.NOON, ZoneOffset.UTC));
    }

    /**
     * Gets the JDK calendars and supported instants to test in every zone.
     *
     * <p>
     * {@link Chronology#getAvailableChronologies()} can also include service providers with narrower date ranges.
     * </p>
     *
     * @return The calendar and instant pairs.
     */
    static Stream<Arguments> sinceZoneInstants() {
        final Instant year1800 = Instant.parse("1800-01-01T00:00:00Z");
        final List<Chronology> calendarsFor1800 = Arrays.asList(IsoChronology.INSTANCE, MinguoChronology.INSTANCE, ThaiBuddhistChronology.INSTANCE);
        final Stream<Arguments> historical = calendarsFor1800.stream().map(chronology -> Arguments.of(chronology, year1800));
        final Stream<Chronology> calendars = Stream.concat(calendarsFor1800.stream(), Stream.of(HijrahChronology.INSTANCE, JapaneseChronology.INSTANCE));
        final List<Instant> sharedInstants = Arrays.asList(BEFORE_EPOCH, Instant.EPOCH, Instant.parse("2024-03-10T06:59:59.999999999Z"),
                Instant.parse("2024-03-10T07:00:00Z"), OVERLAP_EARLIER, OVERLAP_LATER, FUTURE);
        final Stream<Arguments> modern = calendars.flatMap(chronology -> sharedInstants.stream().map(instant -> Arguments.of(chronology, instant)));
        return Stream.concat(historical, modern);
    }

    @Test
    void testAcceptMaxMillis() {
        final AtomicInteger calls = new AtomicInteger();
        DurationUtils.accept((millis, remainder) -> {
            calls.incrementAndGet();
            assertEquals(Long.MAX_VALUE, millis.longValue());
            assertEquals(999_999, remainder.intValue());
        }, Duration.ofMillis(Long.MAX_VALUE).plusNanos(999_999));
        assertEquals(1, calls.get());
    }

    @ParameterizedTest
    @ValueSource(longs = { Long.MIN_VALUE, Long.MAX_VALUE })
    void testAcceptMillisOverflow(final long millis) {
        final Duration duration = millis == Long.MIN_VALUE ? Duration.ofMillis(millis).minusNanos(1) : Duration.ofMillis(millis).plusMillis(1);
        assertThrows(ArithmeticException.class, () -> DurationUtils.accept((value, remainder) -> fail("Consumer must not be called on overflow"), duration));
    }

    @Test
    void testAcceptNullConsumerSkipsConversion() {
        final Duration duration = Duration.ofSeconds(Long.MAX_VALUE);
        assertDoesNotThrow(() -> DurationUtils.accept(null, duration));
    }

    @Test
    void testAcceptNullDurationSkipsConsumer() {
        DurationUtils.accept((millis, remainder) -> fail("Consumer must not be called for a null duration."), null);
    }

    @ParameterizedTest
    @ValueSource(longs = { Long.MIN_VALUE, -1_000_000_001, -1_000_001, -1_000_000, -999_999, -1, 0, 1, 999_999, 1_000_000, 1_000_001, 1_000_000_001,
        Long.MAX_VALUE })
    void testAcceptPreservesDuration(final long nanos) {
        final Duration duration = Duration.ofNanos(nanos);
        final AtomicInteger calls = new AtomicInteger();
        DurationUtils.accept((millis, remainder) -> {
            calls.incrementAndGet();
            assertEquals(duration, Duration.ofMillis(millis).plusNanos(remainder));
            assertTrue(remainder >= 0 && remainder < 1_000_000);
        }, duration);
        assertEquals(1, calls.get());
    }

    @ParameterizedTest
    @ValueSource(longs = { Long.MIN_VALUE, Long.MAX_VALUE })
    void testAcceptSecondsOverflow(final long seconds) {
        assertThrows(ArithmeticException.class,
            () -> DurationUtils.accept((millis, remainder) -> fail("Consumer must not be called on overflow"), Duration.ofSeconds(seconds)));
    }

    @Test
    void testConstructor() throws ReflectiveOperationException {
        assertNotNull(DurationUtils.class.getConstructor().newInstance());
    }

    @Test
    @SetSystemProperties({
        @SetSystemProperty(key = "Seconds1", value = "1"),
        @SetSystemProperty(key = "Seconds2", value = "9223372036854775807") }) // Long.MAX_VALUE
    void testGet() {
        // ChronoUnit.SECONDS
        assertEquals(Duration.ofSeconds(0), DurationUtils.get(null, ChronoUnit.SECONDS, 0));
        assertEquals(Duration.ofSeconds(0), DurationUtils.get("", ChronoUnit.SECONDS, 0));
        assertEquals(Duration.ofSeconds(1), DurationUtils.get("Seconds1", ChronoUnit.SECONDS, 0));
        assertEquals(Duration.ofSeconds(Long.MAX_VALUE), DurationUtils.get("Seconds2", ChronoUnit.SECONDS, 0));
        // ChronoUnit.MILLIS
        assertEquals(Duration.ofMillis(0), DurationUtils.get(null, ChronoUnit.MILLIS, 0));
        assertEquals(Duration.ofMillis(0), DurationUtils.get("", ChronoUnit.MILLIS, 0));
        assertEquals(Duration.ofMillis(1), DurationUtils.get("Seconds1", ChronoUnit.MILLIS, 0));
        assertEquals(Duration.ofMillis(Long.MAX_VALUE), DurationUtils.get("Seconds2", ChronoUnit.MILLIS, 0));
    }

    @Test
    @SetSystemProperties({
        @SetSystemProperty(key = "Seconds1", value = "1"),
        @SetSystemProperty(key = "Seconds2", value = "9223372036854775807") }) // Long.MAX_VALUE
    void testGetMilliseconds() {
        assertEquals(Duration.ofMillis(0), DurationUtils.getMillis(null, 0));
        assertEquals(Duration.ofMillis(0), DurationUtils.getMillis("", 0));
        assertEquals(Duration.ofMillis(1), DurationUtils.getMillis("Seconds1", 0));
        assertEquals(Duration.ofMillis(Long.MAX_VALUE), DurationUtils.getMillis("Seconds2", 0));
    }

    @Test
    void testGetNanosOfMiili() {
        assertEquals(0, DurationUtils.getNanosOfMiili(null));
        assertEquals(0, DurationUtils.getNanosOfMiili(Duration.ZERO));
        assertEquals(1, DurationUtils.getNanosOfMiili(Duration.ofNanos(1)));
        assertEquals(10, DurationUtils.getNanosOfMiili(Duration.ofNanos(10)));
        assertEquals(100, DurationUtils.getNanosOfMiili(Duration.ofNanos(100)));
        assertEquals(1_000, DurationUtils.getNanosOfMiili(Duration.ofNanos(1_000)));
        assertEquals(10_000, DurationUtils.getNanosOfMiili(Duration.ofNanos(10_000)));
        assertEquals(100_000, DurationUtils.getNanosOfMiili(Duration.ofNanos(100_000)));
        assertEquals(0, DurationUtils.getNanosOfMiili(Duration.ofNanos(1_000_000)));
        assertEquals(1, DurationUtils.getNanosOfMiili(Duration.ofNanos(1_000_001)));
    }

    @Test
    void testGetNanosOfMilli() {
        assertEquals(0, DurationUtils.getNanosOfMilli(null));
        assertEquals(0, DurationUtils.getNanosOfMilli(Duration.ZERO));
        assertEquals(1, DurationUtils.getNanosOfMilli(Duration.ofNanos(1)));
        assertEquals(10, DurationUtils.getNanosOfMilli(Duration.ofNanos(10)));
        assertEquals(100, DurationUtils.getNanosOfMilli(Duration.ofNanos(100)));
        assertEquals(1_000, DurationUtils.getNanosOfMilli(Duration.ofNanos(1_000)));
        assertEquals(10_000, DurationUtils.getNanosOfMilli(Duration.ofNanos(10_000)));
        assertEquals(100_000, DurationUtils.getNanosOfMilli(Duration.ofNanos(100_000)));
        assertEquals(0, DurationUtils.getNanosOfMilli(Duration.ofNanos(1_000_000)));
        assertEquals(1, DurationUtils.getNanosOfMilli(Duration.ofNanos(1_000_001)));
    }

    @Test
    @SetSystemProperties({
        @SetSystemProperty(key = "Seconds1", value = "1"),
        @SetSystemProperty(key = "Seconds2", value = "9223372036854775807") }) // Long.MAX_VALUE
    void testGetSeconds() {
        assertEquals(Duration.ofSeconds(0), DurationUtils.getSeconds(null, 0));
        assertEquals(Duration.ofSeconds(0), DurationUtils.getSeconds("", 0));
        assertEquals(Duration.ofSeconds(1), DurationUtils.getSeconds("Seconds1", 0));
        assertEquals(Duration.ofSeconds(Long.MAX_VALUE), DurationUtils.getSeconds("Seconds2", 0));
    }

    @Test
    void testIsPositive() {
        assertFalse(DurationUtils.isPositive(Duration.ZERO));
        assertFalse(DurationUtils.isPositive(Duration.ofMillis(-1)));
        assertTrue(DurationUtils.isPositive(Duration.ofMillis(1)));
    }

    @Test
    void testLongToIntRangeFit() {
        assertEquals(0, DurationUtils.LONG_TO_INT_RANGE.fit(0L));
        //
        assertEquals(Integer.MIN_VALUE, DurationUtils.LONG_TO_INT_RANGE.fit(NumberUtils.LONG_INT_MIN_VALUE));
        assertEquals(Integer.MIN_VALUE, DurationUtils.LONG_TO_INT_RANGE.fit(NumberUtils.LONG_INT_MIN_VALUE - 1));
        assertEquals(Integer.MIN_VALUE, DurationUtils.LONG_TO_INT_RANGE.fit(NumberUtils.LONG_INT_MIN_VALUE - 2));
        assertEquals(Integer.MAX_VALUE, DurationUtils.LONG_TO_INT_RANGE.fit(NumberUtils.LONG_INT_MAX_VALUE));
        assertEquals(Integer.MAX_VALUE, DurationUtils.LONG_TO_INT_RANGE.fit(NumberUtils.LONG_INT_MAX_VALUE + 1));
        assertEquals(Integer.MAX_VALUE, DurationUtils.LONG_TO_INT_RANGE.fit(NumberUtils.LONG_INT_MAX_VALUE + 2));
        //
        assertEquals(Integer.MIN_VALUE, DurationUtils.LONG_TO_INT_RANGE.fit(Long.MIN_VALUE));
        assertEquals(Integer.MAX_VALUE, DurationUtils.LONG_TO_INT_RANGE.fit(Long.MAX_VALUE));
        //
        assertEquals(Short.MIN_VALUE, DurationUtils.LONG_TO_INT_RANGE.fit((long) Short.MIN_VALUE));
        assertEquals(Short.MAX_VALUE, DurationUtils.LONG_TO_INT_RANGE.fit((long) Short.MAX_VALUE));
    }

    @ParameterizedTest
    @MethodSource("ofDurations")
    void testOfConsumer(final Duration expected) {
        final Instant start = FIXED_END.minus(expected);
        withClock(start, now -> {
            final List<Instant> starts = new ArrayList<>();
            final Duration elapsed = DurationUtils.of(instant -> {
                starts.add(instant);
                now.set(FIXED_END);
            });
            assertEquals(Collections.singletonList(start), starts);
            assertEquals(expected, elapsed);
        });
    }

    @Test
    void testOfPropagatesException() {
        final IOException expected = new IOException();
        final FailableRunnable<IOException> runnable = () -> {
            throw expected;
        };
        assertSame(expected, assertThrows(IOException.class, () -> DurationUtils.of(runnable)));
        assertSame(expected, assertThrows(IOException.class, () -> DurationUtils.of(start -> runnable.run())));
    }

    @ParameterizedTest
    @MethodSource("ofDurations")
    void testOfRunnable(final Duration expected) {
        withClock(FIXED_END.minus(expected), now -> {
            final AtomicInteger calls = new AtomicInteger();
            final Duration elapsed = DurationUtils.of(() -> {
                calls.incrementAndGet();
                now.set(FIXED_END);
            });
            assertEquals(1, calls.get());
            assertEquals(expected, elapsed);
        });
    }

    @Test
    void testSince() {
        assertTrue(DurationUtils.since(Instant.EPOCH).compareTo(Duration.ZERO) >= 0);
        assertTrue(DurationUtils.since(Instant.MIN).compareTo(Duration.ZERO) >= 0);
        assertTrue(DurationUtils.since(Instant.MAX).compareTo(Duration.ZERO) <= 0);
    }

    @Test
    void testSinceAllOffsets() {
        for (int seconds = ZoneOffset.MIN.getTotalSeconds(); seconds <= ZoneOffset.MAX.getTotalSeconds(); seconds++) {
            final ZoneOffset offset = ZoneOffset.ofTotalSeconds(seconds);
            assertDurationToFixedEnd(BEFORE_EPOCH.atOffset(offset), BEFORE_EPOCH);
            assertDurationToFixedEnd(FUTURE.atOffset(offset), FUTURE);
        }
    }

    /**
     * Tests every available zone at a fixed instant, including the spring gap and autumn overlap in New York.
     *
     * @param chronology The calendar system used to construct the zoned date-times.
     * @param instant The instant represented in each zone.
     */
    @ParameterizedTest
    @MethodSource("sinceZoneInstants")
    void testSinceAllZones(final Chronology chronology, final Instant instant) {
        for (final String zoneId : ZoneId.getAvailableZoneIds()) {
            final ChronoZonedDateTime<?> start = chronology.zonedDateTime(instant, ZoneId.of(zoneId));
            assertEquals(instant, start.toInstant(), start::toString);
            assertDurationToFixedEnd(start, instant);
        }
    }

    /**
     * Tests a zoned date-time that can measure time to an instant and convert itself to one, even when a field needed by {@link Instant#from} is unavailable.
     *
     * @param unsupportedField The field the zoned date-time does not expose.
     */
    @ParameterizedTest
    @EnumSource(value = ChronoField.class, names = { "INSTANT_SECONDS", "NANO_OF_SECOND" })
    void testSinceChronoZonedDateTimeWithoutInstantField(final ChronoField unsupportedField) {
        final ZonedDateTime value = BEFORE_EPOCH.atZone(ZoneId.of("America/New_York"));
        final ChronoZonedDateTime<?> start = (ChronoZonedDateTime<?>) Proxy.newProxyInstance(getClass().getClassLoader(),
                new Class<?>[] { ChronoZonedDateTime.class }, (proxy, method, args) -> {
                    if (args != null && args[0] == unsupportedField) {
                        if ("isSupported".equals(method.getName())) {
                            return Boolean.FALSE;
                        }
                        throw new UnsupportedTemporalTypeException(unsupportedField.toString());
                    }
                    if ("until".equals(method.getName()) && args[0] instanceof Instant) {
                        return value.toInstant().until((Instant) args[0], (TemporalUnit) args[1]);
                    }
                    return method.invoke(value, args);
                });
        assertFalse(start.isSupported(unsupportedField));
        assertEquals(BEFORE_EPOCH, start.toInstant());
        // The original calculation succeeds, but its precision depends on the JDK when NANO_OF_SECOND is unavailable.
        assertDoesNotThrow(() -> Duration.between(start, FIXED_END));
        assertDurationToFixedEnd(start, BEFORE_EPOCH);
        assertDoesNotThrow(() -> DurationUtils.since(start));
    }

    @Test
    void testSinceNull() {
        assertNullPointerException(() -> DurationUtils.since(null));
    }

    @Test
    void testSinceOffsetDateTimeLimits() {
        assertTrue(DurationUtils.since(OffsetDateTime.MIN).compareTo(Duration.ZERO) > 0);
        assertTrue(DurationUtils.since(OffsetDateTime.MAX).isNegative());
    }

    @Test
    void testSinceOutsideInstantRange() {
        for (final long start : new long[] { Instant.MIN.getEpochSecond() - 1, Instant.MAX.getEpochSecond() + 1 }) {
            final EpochSeconds startInclusive = new EpochSeconds(start, true);
            final Duration elapsed = DurationUtils.between(startInclusive, FIXED_END);
            assertEquals(FIXED_END, Instant.EPOCH.plus(elapsed.plusSeconds(start)), () -> "Start epoch second " + start);
            assertDoesNotThrow(() -> DurationUtils.since(startInclusive));
        }
    }

    /**
     * Tests that {@link DurationUtils#since(Temporal)} preserves fractional seconds in both directions.
     *
     * @param nanos The expected duration in nanoseconds.
     */
    @ParameterizedTest
    @ValueSource(longs = { -1, 1 })
    void testSincePreservesNanos(final long nanos) {
        final Duration expected = Duration.ofNanos(nanos);
        assertEquals(expected, DurationUtils.since(new RelativeStart(expected.negated())));
    }

    @Test
    void testSincePropagatesArithmeticException() {
        final ArithmeticException overflow = new ArithmeticException("Duration overflow");
        final Temporal start = (Temporal) Proxy.newProxyInstance(getClass().getClassLoader(), new Class<?>[] { Temporal.class }, (proxy, method, args) -> {
            // Fail for every unit because Duration.between() may retry with a coarser unit.
            if ("until".equals(method.getName())) {
                throw overflow;
            }
            return method.invoke(Instant.EPOCH, args);
        });
        assertSame(overflow, assertThrows(ArithmeticException.class, () -> DurationUtils.since(start)));
    }

    @ParameterizedTest
    @MethodSource("sinceStartInstants")
    void testSinceStartInstants(final Temporal startInclusive, final Instant startInstant) {
        assertDurationToFixedEnd(startInclusive, startInstant);
        assertDoesNotThrow(() -> DurationUtils.since(startInclusive));
    }

    @ParameterizedTest
    @MethodSource("sinceUnsupportedStarts")
    void testSinceUnsupportedStart(final Temporal startInclusive) {
        assertThrows(DateTimeException.class, () -> DurationUtils.since(startInclusive));
    }

    @Test
    void testSinceWithWholeSeconds() {
        final long start = 1_000_000_000L;
        final EpochSeconds startInclusive = new EpochSeconds(start, false);
        assertEquals(Duration.ofSeconds(FIXED_END.getEpochSecond() - start), DurationUtils.between(startInclusive, FIXED_END));
        assertEquals(0, DurationUtils.since(startInclusive).getNano());
    }

    @Test
    void testSinceWithWholeSecondsOverflow() {
        assertThrows(ArithmeticException.class, () -> DurationUtils.between(new EpochSeconds(Long.MIN_VALUE, false), FIXED_END));
    }

    @Test
    void testSinceZonedDateTimeLimits() {
        assertTrue(DurationUtils.since(OffsetDateTime.MIN.toZonedDateTime()).compareTo(Duration.ZERO) > 0);
        assertTrue(DurationUtils.since(OffsetDateTime.MAX.toZonedDateTime()).isNegative());
    }

    @Test
    void testToDuration() {
        assertEquals(Duration.ofDays(1), DurationUtils.toDuration(1, TimeUnit.DAYS));
        assertEquals(Duration.ofHours(1), DurationUtils.toDuration(1, TimeUnit.HOURS));
        assertEquals(Duration.ofMillis(1), DurationUtils.toDuration(1_000, TimeUnit.MICROSECONDS));
        assertEquals(Duration.ofMillis(1), DurationUtils.toDuration(1, TimeUnit.MILLISECONDS));
        assertEquals(Duration.ofMinutes(1), DurationUtils.toDuration(1, TimeUnit.MINUTES));
        assertEquals(Duration.ofNanos(1), DurationUtils.toDuration(1, TimeUnit.NANOSECONDS));
        assertEquals(Duration.ofSeconds(1), DurationUtils.toDuration(1, TimeUnit.SECONDS));
        assertEquals(1, DurationUtils.toDuration(1, TimeUnit.MILLISECONDS).toMillis());
        assertEquals(-1, DurationUtils.toDuration(-1, TimeUnit.MILLISECONDS).toMillis());
        assertEquals(0, DurationUtils.toDuration(0, TimeUnit.SECONDS).toMillis());
    }

    @Test
    void testToDurationNullTimeUnit() {
        assertNullPointerException(() -> DurationUtils.toDuration(1, null));
    }

    @Test
    void testToMillisInt() {
        assertEquals(0, DurationUtils.toMillisInt(Duration.ZERO));
        assertEquals(1, DurationUtils.toMillisInt(Duration.ofMillis(1)));
        assertEquals(-1, DurationUtils.toMillisInt(Duration.ofMillis(-1)));
        //
        assertEquals(Integer.MIN_VALUE, DurationUtils.toMillisInt(Duration.ofMillis(Integer.MIN_VALUE)));
        assertEquals(Integer.MAX_VALUE, DurationUtils.toMillisInt(Duration.ofMillis(Integer.MAX_VALUE)));
        assertEquals(Integer.MAX_VALUE, DurationUtils.toMillisInt(Duration.ofMillis(NumberUtils.LONG_INT_MAX_VALUE + 1)));
        assertEquals(Integer.MAX_VALUE, DurationUtils.toMillisInt(Duration.ofMillis(NumberUtils.LONG_INT_MAX_VALUE + 2)));
        assertEquals(Integer.MIN_VALUE, DurationUtils.toMillisInt(Duration.ofMillis(NumberUtils.LONG_INT_MIN_VALUE - 1)));
        assertEquals(Integer.MIN_VALUE, DurationUtils.toMillisInt(Duration.ofMillis(NumberUtils.LONG_INT_MIN_VALUE - 2)));
        //
        assertEquals(Integer.MIN_VALUE, DurationUtils.toMillisInt(Duration.ofNanos(Long.MIN_VALUE)));
        assertEquals(Integer.MAX_VALUE, DurationUtils.toMillisInt(Duration.ofNanos(Long.MAX_VALUE)));
    }

    @Test
    void testToMillisIntNullDuration() {
        assertNullPointerException(() -> DurationUtils.toMillisInt(null));
    }

    @Test
    void testToMillisIntOverflowToMaxInteger() {
        // Duration.ofSeconds(Long.MAX_VALUE / 1000 + 1) will overflow when toMillis() is called
        assertEquals(Integer.MAX_VALUE, DurationUtils.toMillisInt(Duration.ofSeconds(Long.MAX_VALUE / 1000 + 1)));
    }

    @Test
    void testToMillisIntUnderflowToMinInteger() {
        assertEquals(Integer.MIN_VALUE, DurationUtils.toMillisInt(Duration.ofSeconds(Long.MIN_VALUE / 1000 - 1)));
    }

    @Test
    void testToMillisLong() {
        assertEquals(0, DurationUtils.toMillisLong(Duration.ZERO));
        assertEquals(1, DurationUtils.toMillisLong(Duration.ofMillis(1)));
        assertEquals(-1, DurationUtils.toMillisLong(Duration.ofMillis(-1)));
        assertEquals(Long.MIN_VALUE, DurationUtils.toMillisLong(Duration.ofMillis(Long.MIN_VALUE)));
        assertEquals(Long.MAX_VALUE, DurationUtils.toMillisLong(Duration.ofMillis(Long.MAX_VALUE)));
        assertEquals(Long.MAX_VALUE, DurationUtils.toMillisLong(Duration.ofSeconds(Long.MAX_VALUE)));
    }

    @Test
    void testToMillisLongNullDuration() {
        assertNullPointerException(() -> DurationUtils.toMillisLong(null));
    }

    @Test
    void testZeroIfNull() {
        assertEquals(Duration.ZERO, DurationUtils.zeroIfNull(null));
        assertEquals(Duration.ofDays(1), DurationUtils.zeroIfNull(Duration.ofDays(1)));
    }
}
