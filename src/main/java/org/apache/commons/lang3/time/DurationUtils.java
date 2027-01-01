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

import java.time.DateTimeException;
import java.time.Duration;
import java.time.Instant;
import java.time.OffsetDateTime;
import java.time.chrono.ChronoZonedDateTime;
import java.time.temporal.ChronoUnit;
import java.time.temporal.Temporal;
import java.time.temporal.TemporalUnit;
import java.util.Objects;
import java.util.concurrent.TimeUnit;

import org.apache.commons.lang3.LongRange;
import org.apache.commons.lang3.ObjectUtils;
import org.apache.commons.lang3.StringUtils;
import org.apache.commons.lang3.function.FailableBiConsumer;
import org.apache.commons.lang3.function.FailableConsumer;
import org.apache.commons.lang3.function.FailableRunnable;
import org.apache.commons.lang3.math.NumberUtils;

/**
 * Utilities for {@link Duration}.
 *
 * @since 3.12.0
 */
public class DurationUtils {

    /**
     * An Integer Range that accepts Longs.
     */
    static final LongRange LONG_TO_INT_RANGE = LongRange.of(NumberUtils.LONG_INT_MIN_VALUE, NumberUtils.LONG_INT_MAX_VALUE);

    /**
     * Invokes the consumer with the duration split into milliseconds and nanoseconds.
     *
     * <p>
     * If either argument is {@code null}, this method returns without converting the duration or invoking the consumer.
     * </p>
     *
     * <p>
     * The nanosecond component is between 0 and 999,999, inclusive, and the millisecond component is rounded down so that the two components represent the
     * original duration, including negative durations.
     * </p>
     *
     * @param <T> The function exception.
     * @param consumer The consumer to invoke, may be null.
     * @param duration The duration to split, may be null.
     * @throws ArithmeticException Thrown if converting the duration to milliseconds overflows.
     * @throws T Thrown as described in the function signature.
     * @see StopWatch
     */
    @SuppressWarnings("boxing") // boxing unavoidable
    public static <T extends Throwable> void accept(final FailableBiConsumer<Long, Integer, T> consumer, final Duration duration)
            throws T {
        if (consumer != null && duration != null) {
            final int nanos = getNanosOfMilli(duration);
            final long millis = duration.isNegative() ? duration.minusNanos(nanos).toMillis() : duration.toMillis();
            consumer.accept(millis, nanos);
        }
    }

    /**
     * Computes the duration from the given start to a specified end instant using the same conversions as {@link #since(Temporal)}.
     *
     * @param startInclusive The inclusive start, not null.
     * @param endExclusive The exclusive end instant, not null.
     * @return The duration between the start and end.
     * @throws DateTimeException Thrown if the duration cannot be determined.
     * @throws ArithmeticException Thrown if the duration calculation overflows.
     */
    static Duration between(final Temporal startInclusive, final Instant endExclusive) {
        Objects.requireNonNull(startInclusive, "startInclusive");
        final Temporal start;
        if (startInclusive instanceof OffsetDateTime) {
            start = ((OffsetDateTime) startInclusive).toInstant();
        } else if (startInclusive instanceof ChronoZonedDateTime<?>) {
            start = ((ChronoZonedDateTime<?>) startInclusive).toInstant();
        } else {
            start = startInclusive;
        }
        return Duration.between(start, endExclusive);
    }

    /**
     * Gets a Duration of unit stored in the system property at the given key.
     *
     * @param key  The property name.
     * @param unit The unit that the duration is measured in, not null.
     * @param def  The default value in the given unit.
     * @return A Duration of seconds.
     * @since 3.19.0
     */
    public static Duration get(final String key, final TemporalUnit unit, final long def) {
        return Duration.of(getLong(key, def), unit);
    }

    private static long getLong(final String key, final long def) {
        return StringUtils.isEmpty(key) ? def : Long.getLong(key, def);
    }

    /**
     * Gets a Duration of milliseconds stored in the system property at the given key.
     *
     * @param key The property name.
     * @param def The default value in milliseconds.
     * @return A Duration of milliseconds.
     * @since 3.19.0
     */
    public static Duration getMillis(final String key, final long def) {
        return Duration.ofMillis(getLong(key, def));
    }

    /**
     * Gets the nanosecond part of a Duration converted to milliseconds.
     * <p>
     * Handy when calling an API that takes a long of milliseconds and an int of nanoseconds. For example,
     * {@link Object#wait(long, int)} and {@link Thread#sleep(long, int)}.
     * </p>
     * <p>
     * Note that is this different from {@link Duration#getNano()} because a duration are seconds and nanoseconds.
     * </p>
     *
     * @param duration The duration to query.
     * @return nanoseconds between 0 and 999,999.
     * @deprecated Use {@link #getNanosOfMilli(Duration)}.
     */
    @Deprecated
    public static int getNanosOfMiili(final Duration duration) {
        return getNanosOfMilli(duration);
    }

    /**
     * Gets the nanosecond part of a Duration converted to milliseconds.
     * <p>
     * Handy when calling an API that takes a long of milliseconds and an int of nanoseconds. For example,
     * {@link Object#wait(long, int)} and {@link Thread#sleep(long, int)}.
     * </p>
     * <p>
     * Note that is this different from {@link Duration#getNano()} because a duration are seconds and nanoseconds.
     * </p>
     *
     * @param duration The duration to query.
     * @return nanoseconds between 0 and 999,999.
     * @since 3.13.0
     */
    public static int getNanosOfMilli(final Duration duration) {
        return zeroIfNull(duration).getNano() % 1_000_000;
    }

    /**
     * Gets a Duration of seconds stored in the system property at the given key.
     *
     * @param key The property name.
     * @param def The default value in seconds.
     * @return A Duration of seconds.
     * @since 3.19.0
     */
    public static Duration getSeconds(final String key, final long def) {
        return Duration.ofSeconds(getLong(key, def));
    }

    /**
     * Tests whether the given Duration is positive (duration &gt; 0).
     *
     * @param duration The value to test
     * @return whether the given Duration is positive (duration &gt; 0).
     */
    public static boolean isPositive(final Duration duration) {
        return !duration.isNegative() && !duration.isZero();
    }

    private static <E extends Throwable> Instant now(final FailableConsumer<Instant, E> nowConsumer) throws E {
        final Instant start = Instant.now();
        nowConsumer.accept(start);
        return start;
    }

    /**
     * Measures the duration of a consumer using the system clock.
     *
     * @param <E> The type of exception thrown by the consumer.
     * @param consumer The consumer to run with the start instant.
     * @return The elapsed duration, which may be negative if the system clock moves backward.
     * @throws E Thrown by the consumer.
     * @since 3.13.0
     * @see StopWatch
     */
    public static <E extends Throwable> Duration of(final FailableConsumer<Instant, E> consumer) throws E {
        return since(now(consumer::accept));
    }

    /**
     * Measures the duration of a runnable using the system clock.
     *
     * @param <E> The type of exception thrown by the runnable.
     * @param runnable The runnable to execute.
     * @return The elapsed duration, which may be negative if the system clock moves backward.
     * @throws E Thrown by the runnable.
     * @since 3.13.0
     * @see StopWatch
     */
    public static <E extends Throwable> Duration of(final FailableRunnable<E> runnable) throws E {
        return of(start -> runnable.run());
    }

    /**
     * Computes the duration from the given start to the current instant.
     *
     * <p>
     * This method uses {@link OffsetDateTime#toInstant()} for offset date-times and {@link ChronoZonedDateTime#toInstant()} for zoned date-times, including
     * {@link java.time.ZonedDateTime}. Other start values must support measuring the duration to an {@link Instant} using
     * {@link Duration#between(Temporal, Temporal)}.
     * </p>
     *
     * <p>
     * To use a {@link java.time.LocalDateTime}, first apply an offset or time zone, for example with {@link java.time.LocalDateTime#atZone(java.time.ZoneId)}.
     * </p>
     *
     * @param startInclusive The inclusive start, not null.
     * @return The non-null {@link Duration} since the start, which may be negative if the start is in the future.
     * @throws DateTimeException Thrown if the duration to the current instant cannot be determined.
     * @throws ArithmeticException Thrown if the duration calculation overflows.
     * @throws NullPointerException Thrown if {@code startInclusive} is null.
     * @since 3.13.0
     */
    public static Duration since(final Temporal startInclusive) {
        return between(startInclusive, Instant.now());
    }

    /**
     * Converts a {@link TimeUnit} to a {@link ChronoUnit}.
     *
     * @param timeUnit A non-null TimeUnit.
     * @return The corresponding ChronoUnit.
     */
    static ChronoUnit toChronoUnit(final TimeUnit timeUnit) {
        // TODO when using Java >= 9: Use TimeUnit.toChronoUnit().
        switch (Objects.requireNonNull(timeUnit, "timeUnit")) {
        case NANOSECONDS:
            return ChronoUnit.NANOS;
        case MICROSECONDS:
            return ChronoUnit.MICROS;
        case MILLISECONDS:
            return ChronoUnit.MILLIS;
        case SECONDS:
            return ChronoUnit.SECONDS;
        case MINUTES:
            return ChronoUnit.MINUTES;
        case HOURS:
            return ChronoUnit.HOURS;
        case DAYS:
            return ChronoUnit.DAYS;
        default:
            throw new IllegalArgumentException(timeUnit.toString());
        }
    }

    /**
     * Converts an amount and TimeUnit into a Duration.
     *
     * @param amount   The amount of the duration, measured in terms of the unit, positive or negative
     * @param timeUnit The unit that the duration is measured in, must have an exact duration, not null
     * @return A Duration.
     */
    public static Duration toDuration(final long amount, final TimeUnit timeUnit) {
        return Duration.of(amount, toChronoUnit(timeUnit));
    }

    /**
     * Converts a Duration to milliseconds bound to an {@code int} (instead of a {@code long}).
     * <p>
     * Handy for low-level APIs that take millisecond timeouts in ints rather than longs.
     * </p>
     * <ul>
     * <li>If the duration milliseconds are greater than {@link Integer#MAX_VALUE}, then return {@link Integer#MAX_VALUE}.</li>
     * <li>If the duration milliseconds are lesser than {@link Integer#MIN_VALUE}, then return {@link Integer#MIN_VALUE}.</li>
     * </ul>
     *
     * @param duration The duration to convert, not null.
     * @return int milliseconds.
     * @see Duration#toMillis()
     * @see Integer#MIN_VALUE
     * @see Integer#MAX_VALUE
     */
    public static int toMillisInt(final Duration duration) {
        Objects.requireNonNull(duration, "duration");
        // intValue() does not do a narrowing conversion here
        return LONG_TO_INT_RANGE.fit(Long.valueOf(toMillisLong(duration))).intValue();
    }

    /**
     * Converts a Duration to milliseconds bound to a {@code long} without throwing {@link ArithmeticException}.
     * <ul>
     * <li>If the duration milliseconds are greater than {@link Long#MAX_VALUE}, then return {@link Long#MAX_VALUE}.</li>
     * <li>If the duration milliseconds are lesser than {@link Long#MIN_VALUE}, then return {@link Long#MIN_VALUE}.</li>
     * </ul>
     *
     * @param duration The duration to convert, not null.
     * @return long milliseconds.
     * @see Duration#toMillis()
     * @see Long#MIN_VALUE
     * @see Long#MAX_VALUE
     * @since 3.21.0
     */
    public static long toMillisLong(final Duration duration) {
        Objects.requireNonNull(duration, "duration");
        try {
            return duration.toMillis();
        } catch (final ArithmeticException e) {
            return duration.isNegative() ? Long.MIN_VALUE : Long.MAX_VALUE;
        }
    }

    /**
     * Returns the given non-null value or {@link Duration#ZERO} if null.
     *
     * @param duration The duration to test.
     * @return The given duration or {@link Duration#ZERO}.
     */
    public static Duration zeroIfNull(final Duration duration) {
        return ObjectUtils.getIfNull(duration, Duration.ZERO);
    }

    /**
     * Make private in 4.0.
     *
     * @deprecated TODO Make private in 4.0.
     */
    @Deprecated
    public DurationUtils() {
        // empty
    }
}
