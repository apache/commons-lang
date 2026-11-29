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

import java.time.Duration;
import java.time.Instant;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Objects;
import java.util.concurrent.TimeUnit;
import java.util.function.Supplier;

import org.apache.commons.lang3.StringUtils;
import org.apache.commons.lang3.function.FailableConsumer;
import org.apache.commons.lang3.function.FailableRunnable;
import org.apache.commons.lang3.function.FailableSupplier;
import org.apache.commons.lang3.tuple.ImmutablePair;

/**
 * {@link StopWatch} provides a convenient API for timings.
 *
 * <p>
 * To start the watch, call {@link #start()} or {@link StopWatch#createStarted()}. At this point you can:
 * </p>
 * <ul>
 * <li>{@link #split()} the watch to record the elapsed time while the watch continues running. You can split again, suspend, or stop without calling
 * {@link #unsplit()}. Unsplitting removes the latest recorded split.</li>
 * <li>{@link #suspend()} the watch to pause it. {@link #resume()} allows the watch to continue. Any time between the suspend and resume will not be counted in
 * the total. At this point, these three options are available again.</li>
 * <li>{@link #stop()} the watch to complete the timing session.</li>
 * </ul>
 *
 * <p>
 * The elapsed-time methods, including {@link #getDuration()}, {@link #getTime()}, and {@link #toString()}, can be called at any time. They report the current
 * elapsed time while the watch is running, including after a split. Use {@link #getSplitDuration()} or {@link #toSplitString()} to retrieve the latest split.
 * </p>
 *
 * <p>
 * NOTE: As from v2.1, the methods protect against inappropriate calls. Thus you cannot now call stop before start, resume before suspend or unsplit before
 * split.
 * </p>
 *
 * <ol>
 * <li>{@link #suspend()} or {@link #stop()} cannot be invoked twice consecutively.</li>
 * <li>{@link #unsplit()} may only be called if the watch is currently split.</li>
 * <li>{@link #resume()} may only be called if the watch is currently suspended.</li>
 * <li>{@link #start()} cannot be called twice without calling {@link #reset()}.</li>
 * </ol>
 *
 * <p>
 * This class is not thread-safe.
 * </p>
 *
 * @see DurationUtils#of(FailableRunnable)
 * @see DurationUtils#of(FailableConsumer)
 * @since 2.0
 */
public class StopWatch {

    /**
     * Stores a split as a label and duration.
     *
     * @since 3.20.0
     */
    public static final class Split extends ImmutablePair<String, Duration> {

        /**
         * Constructs a Split object with label and duration.
         *
         * @param label Label for this split.
         * @param duration Duration for this split.
         */
        public Split(final String label, final Duration duration) {
            super(label, duration);
        }

        /**
         * Gets the duration of this split.
         *
         * @return The duration of this split.
         */
        public Duration getDuration() {
            return getRight();
        }

        /**
         * Gets the label of this split.
         *
         * @return The label of this split.
         */
        public String getLabel() {
            return getLeft();
        }

        /**
         * Converts this instance to a string.
         *
         * @return A string representation of this split.
         */
        @Override
        public String toString() {
            return String.format("Split [%s, %s])", getLabel(), getDuration());
        }
    }

    /**
     * Enumerates the split states of a StopWatch.
     */
    private enum SplitState {
        SPLIT, UNSPLIT
    }

    /**
     * Enumerates the running states of a StopWatch.
     */
    private enum State {

        RUNNING {
            @Override
            boolean isStarted() {
                return true;
            }

            @Override
            boolean isStopped() {
                return false;
            }

            @Override
            boolean isSuspended() {
                return false;
            }
        },

        STOPPED {
            @Override
            boolean isStarted() {
                return false;
            }

            @Override
            boolean isStopped() {
                return true;
            }

            @Override
            boolean isSuspended() {
                return false;
            }
        },

        SUSPENDED {
            @Override
            boolean isStarted() {
                return true;
            }

            @Override
            boolean isStopped() {
                return false;
            }

            @Override
            boolean isSuspended() {
                return true;
            }
        },

        UNSTARTED {
            @Override
            boolean isStarted() {
                return false;
            }

            @Override
            boolean isStopped() {
                return true;
            }

            @Override
            boolean isSuspended() {
                return false;
            }
        };

        /**
         * Tests whether this StopWatch is running or suspended.
         *
         * @return {@code true} if this StopWatch is running or suspended.
         */
        abstract boolean isStarted();

        /**
         * Tests whether this StopWatch is unstarted or stopped.
         *
         * @return {@code true} if this StopWatch is unstarted or stopped.
         */
        abstract boolean isStopped();

        /**
         * Tests whether this StopWatch is suspended.
         *
         * @return {@code true} if this StopWatch is suspended.
         */
        abstract boolean isSuspended();
    }

    private static final long NANO_2_MILLIS = 1_000_000L;

    /**
     * Creates a StopWatch.
     *
     * @return StopWatch a StopWatch.
     * @since 3.10
     */
    public static StopWatch create() {
        return new StopWatch();
    }

    /**
     * Creates and starts a StopWatch.
     *
     * @return StopWatch a started StopWatch.
     * @since 3.5
     */
    public static StopWatch createStarted() {
        final StopWatch sw = new StopWatch();
        sw.start();
        return sw;
    }

    /**
     * A message for string presentation.
     *
     * @since 3.10
     */
    private final String message;

    /**
     * The current running state of this StopWatch.
     */
    private State runningState = State.UNSTARTED;

    /**
     * Whether the latest split is available through the split-time getters.
     */
    private SplitState splitState = SplitState.UNSPLIT;

    /**
     * The start time from System.nanoTime(), adjusted on resume to exclude time spent suspended.
     */
    private long startTimeNanos;

    /**
     * The Instant recorded at the start of the timing session, independent of the elapsed-time measurements.
     */
    private Instant startInstant;

    /**
     * The Instant most recently recorded by a split, suspension, or stop while running.
     */
    private Instant stopInstant;

    /**
     * The time from System.nanoTime() most recently recorded by a split, suspension, or stop while running.
     */
    private long stopTimeNanos;

    /**
     * The split list.
     */
    private final List<Split> splits = new ArrayList<>();

    /**
     * Constructs a new instance.
     */
    public StopWatch() {
        this(null);
    }

    /**
     * Constructs a new instance.
     *
     * @param message A message for string presentation.
     * @since 3.10
     */
    public StopWatch(final String message) {
        this.message = message;
    }

    /**
     * Formats the split time with {@link DurationFormatUtils#formatDurationHMS}.
     *
     * @return The split time formatted by {@link DurationFormatUtils#formatDurationHMS}.
     * @throws IllegalStateException Thrown if this StopWatch is not currently split.
     * @since 3.10
     */
    public String formatSplitTime() {
        return DurationFormatUtils.formatDurationHMS(DurationUtils.toMillisLong(getSplitDuration()));
    }

    /**
     * Formats the elapsed time with {@link DurationFormatUtils#formatDurationHMS}.
     *
     * @return The time formatted by {@link DurationFormatUtils#formatDurationHMS}.
     * @since 3.10
     */
    public String formatTime() {
        return DurationFormatUtils.formatDurationHMS(getTime());
    }

    /**
     * Gets the result of {@link Supplier#get()} while recording the duration of the call.
     *
     * <p>
     * Starts or resumes this watch as needed, then calls {@link #suspend()} when the supplier returns or throws. An already running watch keeps its current
     * start time. The supplier must leave this watch running so it can be suspended.
     * Elapsed time accumulates across calls until {@link #reset()}. A stopped watch must be reset before calling this method.
     * </p>
     *
     * @param <T>      the type of results supplied by this supplier.
     * @param supplier The supplier to {@link Supplier#get()}.
     * @return A result from the given Supplier.
     * @throws IllegalStateException Thrown if this StopWatch is stopped before the call, or is not running when the supplier completes.
     * @since 3.18.0
     */
    public <T> T get(final Supplier<T> supplier) {
        startResume();
        try {
            return supplier.get();
        } finally {
            suspend();
        }
    }

    /**
     * Gets the elapsed Duration on this StopWatch.
     *
     * <p>
     * The Duration is zero before starting or after resetting, increases while running, and remains fixed while suspended or stopped. Time spent suspended is
     * excluded. Splitting does not pause the elapsed Duration.
     * </p>
     *
     * @return The elapsed Duration.
     * @since 3.16.0
     */
    public Duration getDuration() {
        return Duration.ofNanos(getNanoTime());
    }

    /**
     * Gets the message for string presentation.
     *
     * @return The message for string presentation.
     * @since 3.10
     */
    public String getMessage() {
        return message;
    }

    /**
     * Gets the <em>elapsed</em> time in nanoseconds.
     *
     * <p>
     * The time is zero before starting or after resetting, increases while running, and remains fixed while suspended or stopped. Time spent suspended is
     * excluded. Splitting does not pause the elapsed time.
     * </p>
     *
     * @return The <em>elapsed</em> time in nanoseconds.
     * @since 3.0
     * @see System#nanoTime()
     */
    public long getNanoTime() {
        switch (runningState) {
        case STOPPED:
        case SUSPENDED:
            return stopTimeNanos - startTimeNanos;
        case UNSTARTED:
            return 0;
        case RUNNING:
            return System.nanoTime() - startTimeNanos;
        default:
            break;
        }
        throw new IllegalStateException("Illegal running state has occurred.");
    }

    /**
     * Gets the split Duration on this StopWatch.
     *
     * <p>
     * This is the elapsed Duration recorded at the latest split, excluding time spent suspended.
     * </p>
     *
     * @return The split Duration.
     * @throws IllegalStateException Thrown if this StopWatch is not currently split.
     * @since 3.16.0
     */
    public Duration getSplitDuration() {
        return Duration.ofNanos(getSplitNanoTime());
    }

    /**
     * Gets the split time in nanoseconds.
     *
     * <p>
     * This is the elapsed time recorded at the latest split, excluding time spent suspended.
     * </p>
     *
     * @return The split time in nanoseconds.
     * @throws IllegalStateException Thrown if this StopWatch is not currently split.
     * @since 3.0
     */
    public long getSplitNanoTime() {
        if (splitState != SplitState.SPLIT) {
            throw new IllegalStateException("Stopwatch must be split to get the split time.");
        }
        return splits.get(splits.size() - 1).getRight().toNanos();
    }

    /**
     * Gets an unmodifiable view of the recorded splits in recording order.
     *
     * <p>
     * The view reflects subsequent splits, removal of the latest split by {@link #unsplit()}, and clearing of the list by {@link #reset()} or {@link #start()}.
     * Each split records the elapsed duration since the start of the timing session, excluding time spent suspended, rather than the duration since the
     * preceding split.
     * </p>
     *
     * @return An unmodifiable view of the recorded splits.
     * @since 3.20.0
     */
    public List<Split> getSplits() {
        return Collections.unmodifiableList(splits);
    }

    /**
     * Gets the split time on this StopWatch.
     *
     * <p>
     * This is the elapsed time recorded at the latest split, excluding time spent suspended.
     * </p>
     *
     * @return The split time in milliseconds.
     * @throws IllegalStateException Thrown if this StopWatch is not currently split.
     * @since 2.1
     * @deprecated Use {@link #getSplitDuration()}.
     */
    @Deprecated
    public long getSplitTime() {
        return nanosToMillis(getSplitNanoTime());
    }

    /**
     * Gets the Instant at which this StopWatch was started.
     *
     * @return The Instant at which the current timing session started.
     * @throws IllegalStateException Thrown if this StopWatch has not been started, or has been reset without being restarted.
     * @since 3.16.0
     */
    public Instant getStartInstant() {
        if (runningState == State.UNSTARTED) {
            throw new IllegalStateException("Stopwatch has not been started");
        }
        return startInstant;
    }

    /**
     * Gets the start time in milliseconds since midnight, January 1, 1970 UTC.
     *
     * @return The start time of the current timing session in epoch milliseconds.
     * @throws IllegalStateException Thrown if this StopWatch has not been started, or has been reset without being restarted.
     * @since 2.4
     * @deprecated Use {@link #getStartInstant()}.
     */
    @Deprecated
    public long getStartTime() {
        return getStartInstant().toEpochMilli();
    }

    /**
     * Gets the most recently recorded stop Instant.
     *
     * <p>
     * The Instant is updated by {@link #split()}, {@link #split(String)}, and {@link #suspend()}, and by {@link #stop()} if the watch is running.
     * Stopping a suspended watch retains the Instant recorded when it was suspended. Resuming or unsplitting the watch also retains the recorded Instant.
     * </p>
     *
     * <p>
     * After {@link #start()}, this method returns {@code null} until a stop Instant is recorded in the new timing session.
     * </p>
     *
     * @return The most recently recorded stop Instant, or {@code null} if none has been recorded in the current timing session.
     * @throws IllegalStateException Thrown if this StopWatch has not been started, or has been reset without being restarted.
     * @since 3.16.0
     */
    public Instant getStopInstant() {
        if (runningState == State.UNSTARTED) {
            throw new IllegalStateException("Stopwatch has not been started");
        }
        return stopInstant;
    }

    /**
     * Gets the most recently recorded stop time in milliseconds since midnight, January 1, 1970 UTC.
     *
     * <p>
     * This method returns the Instant from {@link #getStopInstant()} as epoch milliseconds, or {@code 0} if no stop Instant has been recorded in the current
     * timing session.
     * </p>
     *
     * @return The most recently recorded stop time in epoch milliseconds, or {@code 0} if none has been recorded in the current timing session.
     * @throws IllegalStateException Thrown if this StopWatch has not been started, or has been reset without being restarted.
     * @since 3.12.0
     * @deprecated Use {@link #getStopInstant()}.
     */
    @Deprecated
    public long getStopTime() {
        // stopTimeNanos stores System.nanoTime() for elapsed time
        final Instant stop = getStopInstant();
        return stop != null ? stop.toEpochMilli() : 0;
    }

    /**
     * Gets the result of {@link FailableSupplier#get()} while recording the duration of the call.
     *
     * <p>
     * Starts or resumes this watch as needed, then calls {@link #suspend()} when the supplier returns or throws. An already running watch keeps its current
     * start time. The supplier must leave this watch running so it can be suspended.
     * Elapsed time accumulates across calls until {@link #reset()}. A stopped watch must be reset before calling this method.
     * </p>
     *
     * @param <T>      the type of results supplied by this supplier.
     * @param <E>      The kind of thrown exception or error.
     * @param supplier The supplier to {@link FailableSupplier#get()}.
     * @return A result from the given Supplier.
     * @throws IllegalStateException Thrown if this StopWatch is stopped before the call, or is not running when the supplier completes.
     * @throws Throwable Thrown if the supplier fails.
     * @since 3.18.0
     */
    public <T, E extends Throwable> T getT(final FailableSupplier<T, E> supplier) throws Throwable {
        startResume();
        try {
            return supplier.get();
        } finally {
            suspend();
        }
    }

    /**
     * Gets the elapsed time on this StopWatch in milliseconds.
     *
     * <p>
     * The time is zero before starting or after resetting, increases while running, and remains fixed while suspended or stopped. Time spent suspended is
     * excluded. Splitting does not pause the elapsed time.
     * </p>
     *
     * @return The time in milliseconds.
     * @see #getDuration()
     */
    public long getTime() {
        return nanosToMillis(getNanoTime());
    }

    /**
     * Gets the elapsed time in the specified TimeUnit.
     *
     * <p>
     * The elapsed time is obtained from {@link #getNanoTime()} and expressed in the desired TimeUnit with any remainder rounded down. For example, if the
     * specified unit is {@code TimeUnit.HOURS} and this StopWatch time is 59 minutes, then the result returned will be {@code 0}.
     * </p>
     *
     * @param timeUnit The unit of time, not null.
     * @return The time in the specified TimeUnit, rounded down.
     * @throws NullPointerException Thrown if the TimeUnit is null.
     * @since 3.5
     */
    public long getTime(final TimeUnit timeUnit) {
        return timeUnit.convert(getNanoTime(), TimeUnit.NANOSECONDS);
    }

    /**
     * Tests whether this StopWatch is running or suspended.
     *
     * @return {@code true} if this StopWatch is running or suspended.
     * @since 3.2
     */
    public boolean isStarted() {
        return runningState.isStarted();
    }

    /**
     * Tests whether this StopWatch is unstarted or stopped.
     *
     * @return {@code true} if this StopWatch is unstarted or stopped.
     * @since 3.2
     */
    public boolean isStopped() {
        return runningState.isStopped();
    }

    /**
     * Tests whether this StopWatch is suspended.
     *
     * @return {@code true} if this StopWatch is suspended.
     * @since 3.2
     */
    public boolean isSuspended() {
        return runningState.isSuspended();
    }

    /**
     * Converts nanoseconds to milliseconds.
     *
     * @param nanos nanoseconds to convert.
     * @return milliseconds conversion result.
     */
    private long nanosToMillis(final long nanos) {
        return nanos / NANO_2_MILLIS;
    }

    /**
     * Resets this StopWatch to its unstarted state.
     *
     * <p>
     * This method discards the current timing session and all recorded splits. The elapsed time becomes zero, and {@link #start()} can begin a new session.
     * </p>
     */
    public void reset() {
        runningState = State.UNSTARTED;
        splitState = SplitState.UNSPLIT;
        splits.clear();
    }

    /**
     * Resumes this StopWatch after a suspend.
     *
     * <p>
     * This method resumes the watch after it was suspended. The watch will not include time between the suspend and resume calls in the total time.
     * </p>
     *
     * @throws IllegalStateException Thrown if this StopWatch is not currently suspended.
     */
    public void resume() {
        if (runningState != State.SUSPENDED) {
            throw new IllegalStateException("Stopwatch must be suspended to resume.");
        }
        startTimeNanos += System.nanoTime() - stopTimeNanos;
        runningState = State.RUNNING;
    }

    /**
     * Delegates to {@link Runnable#run()} while recording the duration of the call.
     *
     * <p>
     * Starts or resumes this watch as needed, then calls {@link #suspend()} when the runnable returns or throws. An already running watch keeps its current
     * start time. The runnable must leave this watch running so it can be suspended.
     * Elapsed time accumulates across calls until {@link #reset()}. A stopped watch must be reset before calling this method.
     * </p>
     *
     * @param runnable The runnable to {@link Runnable#run()}.
     * @throws IllegalStateException Thrown if this StopWatch is stopped before the call, or is not running when the runnable completes.
     * @since 3.18.0
     */
    public void run(final Runnable runnable) {
        startResume();
        try {
            runnable.run();
        } finally {
            suspend();
        }
    }

    /**
     * Delegates to {@link FailableRunnable#run()} while recording the duration of the call.
     *
     * <p>
     * Starts or resumes this watch as needed, then calls {@link #suspend()} when the runnable returns or throws. An already running watch keeps its current
     * start time. The runnable must leave this watch running so it can be suspended.
     * Elapsed time accumulates across calls until {@link #reset()}. A stopped watch must be reset before calling this method.
     * </p>
     *
     * @param <E>      The kind of {@link Throwable}.
     * @param runnable The runnable to {@link FailableRunnable#run()}.
     * @throws IllegalStateException Thrown if this StopWatch is stopped before the call, or is not running when the runnable completes.
     * @throws Throwable Thrown by {@link FailableRunnable#run()}.
     * @since 3.18.0
     */
    public <E extends Throwable> void runT(final FailableRunnable<E> runnable) throws Throwable {
        startResume();
        try {
            runnable.run();
        } finally {
            suspend();
        }
    }

    /**
     * Records a split of the elapsed time without stopping this StopWatch.
     *
     * <p>
     * This method appends a split to {@link #getSplits()} and makes its duration available through {@link #getSplitDuration()}. The label is the number of
     * recorded splits before this call, converted to a string. The watch continues running, and this method may be called repeatedly without calling
     * {@link #unsplit()}.
     * </p>
     *
     * @throws IllegalStateException Thrown if this StopWatch is not running.
     */
    public void split() {
        if (runningState != State.RUNNING) {
            throw new IllegalStateException("Stopwatch is not running.");
        }
        stopSet();
        splitState = SplitState.SPLIT;
        splits.add(new Split(String.valueOf(splits.size()), Duration.ofNanos(stopTimeNanos - startTimeNanos)));
    }

    /**
     * Records a labeled split of the elapsed time without stopping this StopWatch.
     *
     * <p>
     * This method appends a split to {@link #getSplits()} and makes its duration available through {@link #getSplitDuration()}. The watch continues running,
     * and this method may be called repeatedly without calling {@link #unsplit()}.
     * </p>
     *
     * @param label The label stored with this split, may be null.
     * @throws IllegalStateException Thrown if the StopWatch is not running.
     * @since 3.20.0
     */
    public void split(final String label) {
        if (runningState != State.RUNNING) {
            throw new IllegalStateException("Stopwatch is not running.");
        }
        stopSet();
        splitState = SplitState.SPLIT;
        splits.add(new Split(label, Duration.ofNanos(stopTimeNanos - startTimeNanos)));
    }

    /**
     * Starts this StopWatch.
     *
     * <p>
     * This method starts a new timing session, clearing any previous timing values and splits. Call {@link #reset()} before starting a watch that has already
     * been started, or {@link #resume()} to continue a suspended watch.
     * </p>
     *
     * @throws IllegalStateException Thrown if this StopWatch is running, suspended, or stopped without being reset.
     */
    public void start() {
        if (runningState == State.STOPPED) {
            throw new IllegalStateException("Stopwatch must be reset before being restarted.");
        }
        if (runningState != State.UNSTARTED) {
            throw new IllegalStateException("Stopwatch already started.");
        }
        startTimeNanos = System.nanoTime();
        startInstant = Instant.now();
        stopTimeNanos = 0;
        stopInstant = null;
        runningState = State.RUNNING;
        splits.clear();
    }

    /**
     * Starts or resumes this StopWatch.
     */
    private void startResume() {
        if (isStopped()) {
            start();
        } else if (isSuspended()) {
            resume();
        }
    }

    /**
     * Stops this StopWatch.
     *
     * <p>
     * This method ends the current timing session. A running watch records the stop time; a suspended watch retains the time recorded when it was suspended.
     * </p>
     *
     * @throws IllegalStateException Thrown if this StopWatch is neither running nor suspended.
     */
    public void stop() {
        if (runningState != State.RUNNING && runningState != State.SUSPENDED) {
            throw new IllegalStateException("Stopwatch is not running.");
        }
        if (runningState == State.RUNNING) {
            stopSet();
        }
        runningState = State.STOPPED;
    }

    private void stopSet() {
        stopTimeNanos = System.nanoTime();
        stopInstant = Instant.now();
    }

    /**
     * Suspends this StopWatch for later resumption.
     *
     * <p>
     * This method suspends the watch until it is resumed. The watch will not include time between the suspend and resume calls in the total time.
     * </p>
     *
     * @throws IllegalStateException Thrown if this StopWatch is not currently running.
     */
    public void suspend() {
        if (runningState != State.RUNNING) {
            throw new IllegalStateException("Stopwatch must be running to suspend.");
        }
        stopSet();
        runningState = State.SUSPENDED;
    }

    /**
     * Gets a summary of the last split time that this StopWatch recorded as a string.
     *
     * <p>
     * The format used is ISO 8601-like, [<em>message</em> ]<em>hours</em>:<em>minutes</em>:<em>seconds</em>.<em>milliseconds</em>.
     * </p>
     *
     * @return The split time as a String.
     * @throws IllegalStateException Thrown if this StopWatch is not currently split.
     * @since 2.1
     * @since 3.10 Returns the prefix {@code "message "} if the message is set.
     */
    public String toSplitString() {
        final String msgStr = Objects.toString(message, StringUtils.EMPTY);
        final String formattedTime = formatSplitTime();
        return msgStr.isEmpty() ? formattedTime : msgStr + StringUtils.SPACE + formattedTime;
    }

    /**
     * Gets a summary of the time that this StopWatch recorded as a string.
     *
     * <p>
     * The format used is ISO 8601-like, [<em>message</em> ]<em>hours</em>:<em>minutes</em>:<em>seconds</em>.<em>milliseconds</em>.
     * </p>
     *
     * @return The time as a String.
     * @since 3.10 Returns the prefix {@code "message "} if the message is set.
     */
    @Override
    public String toString() {
        final String msgStr = Objects.toString(message, StringUtils.EMPTY);
        final String formattedTime = formatTime();
        return msgStr.isEmpty() ? formattedTime : msgStr + StringUtils.SPACE + formattedTime;
    }

    /**
     * Removes the latest recorded split.
     *
     * <p>
     * This method removes the latest entry from {@link #getSplits()} and marks the watch as unsplit. Earlier entries remain in the list, but the split-time
     * getters cannot be used again until another split is recorded. The running state, elapsed time, and recorded stop Instant are unaffected.
     * </p>
     *
     * @throws IllegalStateException Thrown if this StopWatch is not currently split.
     */
    public void unsplit() {
        if (splitState != SplitState.SPLIT) {
            throw new IllegalStateException("Stopwatch has not been split.");
        }
        splitState = SplitState.UNSPLIT;
        splits.remove(splits.size() - 1);
    }
}
