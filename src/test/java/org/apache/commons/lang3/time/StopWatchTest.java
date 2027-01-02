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

import static org.apache.commons.lang3.time.TimeTestFixtures.BEFORE_EPOCH;
import static org.apache.commons.lang3.time.TimeTestFixtures.FIXED_END;
import static org.apache.commons.lang3.time.TimeTestFixtures.withClock;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.IOException;
import java.time.Duration;
import java.time.Instant;
import java.util.ArrayList;
import java.util.List;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.function.Supplier;

import org.apache.commons.lang3.AbstractLangTest;
import org.apache.commons.lang3.ThreadUtils;
import org.apache.commons.lang3.function.FailableBiConsumer;
import org.apache.commons.lang3.reflect.FieldUtils;
import org.junit.jupiter.api.RepeatedTest;
import org.junit.jupiter.api.Test;

/**
 * Tests {@link StopWatch}.
 */
class StopWatchTest extends AbstractLangTest {

    private static final int SPLIT_CLOCK_STR_LEN = 12;
    private static final Duration MIN_DURATION = Duration.ofMillis(20);
    private static final String MESSAGE = "Baking cookies";
    private static final String ZERO_HOURS_PREFIX = "00:";
    private static final String ZERO_TIME_ELAPSED = "00:00:00.000";

    /**
     * Checks that an operation preserves the accumulated time and split history and suspends the watch after the callback.
     *
     * @param operation The operation to invoke on the running watch.
     * @throws Throwable If the operation fails.
     */
    private void assertAlreadyRunning(final FailableBiConsumer<StopWatch, Supplier<Instant>, Throwable> operation) throws Throwable {
        final StopWatch watch = createMockStopWatch(TimeUnit.HOURS.toNanos(1));
        watch.resume();
        final Instant start = watch.getStartInstant();
        final StopWatch.Split first = watch.getSplits().get(0);
        operation.accept(watch, () -> {
            watch.split("during");
            return watch.getStartInstant();
        });
        assertTrue(watch.isSuspended());
        assertEquals(start, watch.getStartInstant());
        assertEquals(2, watch.getSplits().size());
        assertEquals(first, watch.getSplits().get(0));
        assertEquals("during", watch.getSplits().get(1).getLabel());
        assertTrue(watch.getSplitDuration().compareTo(first.getDuration()) >= 0);
        assertTrue(watch.getDuration().compareTo(watch.getSplitDuration()) >= 0);
    }

    /**
     * Checks that a rejected split preserves the recorded times and split history.
     *
     * @param watch A suspended or stopped watch with a recorded split.
     */
    private static void assertRejectedSplit(final StopWatch watch) {
        final Instant stop = watch.getStopInstant();
        final Duration elapsed = watch.getDuration();
        final Duration split = watch.getSplitDuration();
        final List<StopWatch.Split> splits = new ArrayList<>(watch.getSplits());
        assertThrows(IllegalStateException.class, () -> watch.split("rejected"));
        assertEquals(stop, watch.getStopInstant());
        assertEquals(elapsed, watch.getDuration());
        assertEquals(split, watch.getSplitDuration());
        assertEquals(splits, watch.getSplits());
    }

    private void assertResetAndStartClearsPreviousStopState(final StopWatch watch) {
        assertNotNull(watch.getStopInstant());
        watch.reset();
        assertThrows(IllegalStateException.class, watch::getStopInstant);
        assertThrows(IllegalStateException.class, watch::getStopTime);
        watch.start();
        assertNull(watch.getStopInstant());
        assertEquals(0, watch.getStopTime());
        assertTrue(watch.getSplits().isEmpty());
        assertThrows(IllegalStateException.class, watch::getSplitDuration);
        // Stopping again records the new session's stop time.
        watch.stop();
        assertNotNull(watch.getStopInstant());
        assertEquals(watch.getStopInstant().toEpochMilli(), watch.getStopTime());
    }

    /**
     * <p>
     * Creates a suspended StopWatch object which appears to have elapsed for the requested amount of time in nanoseconds.
     * <p>
     *
     * <pre>
     * // Create a mock StopWatch with a time of 2:59:01.999
     * final long nanos = TimeUnit.HOURS.toNanos(2) + TimeUnit.MINUTES.toNanos(59) + TimeUnit.SECONDS.toNanos(1) + TimeUnit.MILLISECONDS.toNanos(999);
     * final StopWatch watch = createMockStopWatch(nanos);
     * </pre>
     *
     * @param nanos Time in nanoseconds to have elapsed on the stop watch
     * @return StopWatch in a suspended state with the elapsed time
     */
    private StopWatch createMockStopWatch(final long nanos) {
        final StopWatch watch = StopWatch.createStarted();
        watch.suspend();
        return set(watch, nanos);
    }

    private StopWatch set(final StopWatch watch, final long elapsed) {
        try {
            final long currentNanos = System.nanoTime();
            final List<StopWatch.Split> splits = new ArrayList<>();
            splits.add(new StopWatch.Split(String.valueOf(0), Duration.ofNanos(elapsed)));
            FieldUtils.writeField(watch, "startTimeNanos", currentNanos - elapsed, true);
            FieldUtils.writeField(watch, "stopTimeNanos", currentNanos, true);
            FieldUtils.writeField(watch, "splits", splits, true);
        } catch (final IllegalAccessException e) {
            return null;
        }
        return watch;
    }

    /**
     * Sleeps the requested duration plus one millisecond. On Java 8, sleeping for 2 or 20 millis can sleep for a tiny bit less.
     *
     * @param duration How long to sleep.
     * @throws InterruptedException Thrown if any thread has interrupted the current thread.
     */
    private void sleepPlus1(final Duration duration) throws InterruptedException {
        ThreadUtils.sleep(duration.plusMillis(1));
    }

    /**
     * Tests all four timing operations on an already running watch.
     *
     * @throws Throwable If a timing operation fails.
     */
    @Test
    void testAlreadyRunning() throws Throwable {
        assertAlreadyRunning((watch, callback) -> assertEquals(watch.getStartInstant(), watch.get(callback)));
        assertAlreadyRunning((watch, callback) -> assertEquals(watch.getStartInstant(), watch.getT(callback::get)));
        assertAlreadyRunning((watch, callback) -> watch.run(callback::get));
        assertAlreadyRunning((watch, callback) -> watch.runT(callback::get));
    }

    /**
     * Tests bad states.
     */
    @Test
    void testBadStates() {
        final StopWatch watch = new StopWatch();
        assertThrows(IllegalStateException.class, watch::stop, "Calling stop on an unstarted StopWatch should throw an exception.");
        assertThrows(IllegalStateException.class, watch::suspend, "Calling suspend on an unstarted StopWatch should throw an exception.");
        assertThrows(IllegalStateException.class, watch::split, "Calling split on a non-running StopWatch should throw an exception.");
        assertThrows(IllegalStateException.class, watch::unsplit, "Calling unsplit on an unsplit StopWatch should throw an exception.");
        assertThrows(IllegalStateException.class, watch::resume, "Calling resume on an unsuspended StopWatch should throw an exception.");
        watch.start();
        assertThrows(IllegalStateException.class, watch::start, "Calling start on a started StopWatch should throw an exception.");
        assertThrows(IllegalStateException.class, watch::unsplit, "Calling unsplit on an unsplit StopWatch should throw an exception.");
        assertThrows(IllegalStateException.class, watch::getSplitTime, "Calling getSplitTime on an unsplit StopWatch should throw an exception.");
        assertThrows(IllegalStateException.class, watch::getSplitDuration, "Calling getSplitTime on an unsplit StopWatch should throw an exception.");
        assertThrows(IllegalStateException.class, watch::resume, "Calling resume on an unsuspended StopWatch should throw an exception.");
        watch.stop();
        assertThrows(IllegalStateException.class, watch::start, "Calling start on a stopped StopWatch should throw an exception as it needs to be reset.");
    }

    @Test
    void testBooleanStates() {
        final StopWatch watch = new StopWatch();
        assertFalse(watch.isStarted());
        assertFalse(watch.isSuspended());
        assertTrue(watch.isStopped());

        watch.start();
        assertTrue(watch.isStarted());
        assertFalse(watch.isSuspended());
        assertFalse(watch.isStopped());

        watch.suspend();
        assertTrue(watch.isStarted());
        assertTrue(watch.isSuspended());
        assertFalse(watch.isStopped());

        watch.stop();
        assertFalse(watch.isStarted());
        assertFalse(watch.isSuspended());
        assertTrue(watch.isStopped());
    }

    @Test
    void testFormatSplitTime() {
        final StopWatch watch = StopWatch.createStarted();
        ThreadUtils.sleepQuietly(MIN_DURATION);
        watch.split();
        final String formatSplitTime = watch.formatSplitTime();
        assertNotEquals(ZERO_TIME_ELAPSED, formatSplitTime);
        assertTrue(formatSplitTime.startsWith(ZERO_HOURS_PREFIX), "formatSplitTime");
    }

    @Test
    void testFormatSplitTimeExceedingIntMillis() throws Exception {
        final StopWatch watch = StopWatch.createStarted();
        // Backdate the start so the split spans more than Integer.MAX_VALUE milliseconds (about 24.86 days).
        FieldUtils.writeField(watch, "startTimeNanos", System.nanoTime() - TimeUnit.DAYS.toNanos(30), true);
        watch.split();
        final long splitMillis = watch.getSplitDuration().toMillis();
        assertTrue(splitMillis > Integer.MAX_VALUE, "precondition: split must exceed Integer.MAX_VALUE millis");
        assertEquals(DurationFormatUtils.formatDurationHMS(splitMillis), watch.formatSplitTime(), "formatSplitTime");
    }

    @Test
    void testFormatSplitTimeWithMessage() {
        final StopWatch watch = new StopWatch(MESSAGE);
        watch.start();
        ThreadUtils.sleepQuietly(MIN_DURATION);
        watch.split();
        final String formatSplitTime = watch.formatSplitTime();
        assertFalse(formatSplitTime.startsWith(MESSAGE), "formatSplitTime");
        assertTrue(formatSplitTime.startsWith(ZERO_HOURS_PREFIX), "formatSplitTime");
    }

    @Test
    void testFormatTime() {
        final StopWatch watch = StopWatch.create();
        final String formatTime = watch.formatTime();
        assertEquals(ZERO_TIME_ELAPSED, formatTime);
        assertTrue(formatTime.startsWith(ZERO_HOURS_PREFIX), "formatTime");
    }

    @Test
    void testFormatTimeWithMessage() {
        final StopWatch watch = new StopWatch(MESSAGE);
        final String formatTime = watch.formatTime();
        assertFalse(formatTime.startsWith(MESSAGE), "formatTime");
    }

    @Test
    void testGet() throws Throwable {
        final StopWatch watch = new StopWatch();
        final AtomicInteger i = new AtomicInteger();
        assertEquals(1, watch.get(i::incrementAndGet));
        assertEquals(2, watch.getT(i::incrementAndGet));
        final IOException e = assertThrows(IOException.class, () -> watch.getT(this::throwIOException));
        assertEquals("A", e.getMessage());
        // test state
        assertTrue(watch.isSuspended());
        assertEquals(3, watch.get(() -> {
            assertTrue(watch.isStarted());
            return i.incrementAndGet();
        }));
        assertTrue(watch.isSuspended());
        final long nanos1 = watch.getDuration().toNanos();
        assertTrue(nanos1 >= 0);
        // test state
        assertTrue(watch.isSuspended());
        assertEquals(4, watch.getT(() -> {
            assertTrue(watch.isStarted());
            return i.incrementAndGet();
        }));
        assertTrue(watch.isSuspended());
        assertTrue(watch.getDuration().toNanos() >= nanos1);
    }

    @Test
    void testGetDuration() throws InterruptedException {
        final StopWatch watch = new StopWatch();
        assertEquals(Duration.ZERO, watch.getDuration());
        assertEquals(ZERO_TIME_ELAPSED, watch.toString());
        watch.start();
        sleepPlus1(MIN_DURATION);
        final long nanos = watch.getNanoTime();
        assertTrue(nanos > 0, () -> "getNanoTime(): " + nanos);
        assertTrue(DurationUtils.isPositive(watch.getDuration()));
    }

    @Test
    void testGetSplitDuration() {
        // Create a mock StopWatch with a time of 2:59:01.999
        final StopWatch watch = StopWatch.createStarted();
        watch.split();
        set(watch, 123456);
        assertEquals(Duration.ofNanos(123456), watch.getSplitDuration());
    }

    @Test
    void testGetSplits() {
        final StopWatch stopWatch = StopWatch.create();
        assertTrue(stopWatch.getSplits().isEmpty());
        stopWatch.start();
        testGetSplits(stopWatch);
        testGetSplits(StopWatch.createStarted());
    }

    private void testGetSplits(final StopWatch watch) {
        assertTrue(watch.getSplits().isEmpty());
        watch.split();
        assertEquals(1, watch.getSplits().size());
        watch.unsplit();
        assertTrue(watch.getSplits().isEmpty());
    }

    @Test
    void testGetStartInstant() {
        final long beforeStopWatchMillis = System.currentTimeMillis();
        final StopWatch watch = new StopWatch();
        assertThrows(IllegalStateException.class, watch::getStartInstant, "Calling getStartInstant on an unstarted StopWatch should throw an exception");
        watch.start();

        watch.getStartInstant();
        assertTrue(watch.getStartInstant().compareTo(Instant.ofEpochMilli(beforeStopWatchMillis)) >= 0);

        watch.reset();
        assertThrows(IllegalStateException.class, watch::getStartInstant,
                "Calling getStartInstant on a reset, but unstarted StopWatch should throw an exception");
    }

    @Test
    void testGetStartTime() {
        final long beforeStopWatchMillis = System.currentTimeMillis();
        final StopWatch watch = new StopWatch();
        assertThrows(IllegalStateException.class, watch::getStartTime, "Calling getStartTime on an unstarted StopWatch should throw an exception");
        watch.start();

        watch.getStartTime();
        assertTrue(watch.getStartTime() >= beforeStopWatchMillis, "getStartTime");

        watch.reset();
        assertThrows(IllegalStateException.class, watch::getStartTime, "Calling getStartTime on a reset, but unstarted StopWatch should throw an exception");
    }

    @Test
    void testGetStopTime() throws InterruptedException {
        final StopWatch watch = StopWatch.createStarted();
        assertEquals(0, watch.getStopTime());
    }

    @RepeatedTest(10)
    void testGetTime() throws InterruptedException {
        final StopWatch watch = new StopWatch();
        assertEquals(0, watch.getTime());
        assertEquals(ZERO_TIME_ELAPSED, watch.toString());
        watch.start();
        sleepPlus1(MIN_DURATION);
        final long time = watch.getTime();
        assertTrue(time > 0, () -> "getTime() millis: " + time);
        assertTrue(time < 2000, () -> "getTime() millis: " + time);
    }

    @Test
    void testGetWithTimeUnit() {
        // Create a mock StopWatch with a time of 2:59:01.999
        // @formatter:off
        final StopWatch watch = createMockStopWatch(
            TimeUnit.HOURS.toNanos(2)
                    + TimeUnit.MINUTES.toNanos(59)
                    + TimeUnit.SECONDS.toNanos(1)
                    + TimeUnit.MILLISECONDS.toNanos(999));
        // @formatter:on
        assertEquals(2L, watch.getTime(TimeUnit.HOURS));
        assertEquals(179L, watch.getTime(TimeUnit.MINUTES));
        assertEquals(10741L, watch.getTime(TimeUnit.SECONDS));
        assertEquals(10741999L, watch.getTime(TimeUnit.MILLISECONDS));
    }

    @Test
    void testLang315() throws InterruptedException {
        final StopWatch watch = StopWatch.createStarted();
        sleepPlus1(MIN_DURATION);
        watch.suspend();
        final long suspendTime = watch.getTime();
        final Duration suspendDuration = watch.getDuration();
        sleepPlus1(MIN_DURATION);
        watch.stop();
        final long totalTime = watch.getTime();
        final Duration totalDuration = watch.getDuration();
        assertEquals(suspendTime, totalTime);
        assertEquals(suspendDuration, totalDuration);
    }

    @Test
    void testMessage() {
        assertNull(StopWatch.create().getMessage());
        final StopWatch stopWatch = new StopWatch(MESSAGE);
        assertEquals(MESSAGE, stopWatch.getMessage());
        assertTrue(stopWatch.toString().startsWith(MESSAGE), "stopWatch.toString");
        stopWatch.start();
        stopWatch.split();
        assertTrue(stopWatch.toSplitString().startsWith(MESSAGE), "stopWatch.toSplitString");
    }

    @Test
    void testResetAndStartClearsPreviousLabeledSplitState() {
        final StopWatch watch = StopWatch.createStarted();
        watch.split("previous session");
        assertResetAndStartClearsPreviousStopState(watch);
    }

    @Test
    void testResetAndStartClearsPreviousSplitState() {
        final StopWatch watch = StopWatch.createStarted();
        watch.split();
        assertResetAndStartClearsPreviousStopState(watch);
    }

    @Test
    void testResetAndStartClearsPreviousStopState() {
        // A running watch that was never stopped has no stop time.
        final StopWatch fresh = StopWatch.createStarted();
        assertNull(fresh.getStopInstant());
        assertEquals(0, fresh.getStopTime());
        // A restarted watch must not report the stop time of its previous session.
        final StopWatch watch = StopWatch.createStarted();
        watch.stop();
        assertResetAndStartClearsPreviousStopState(watch);
    }

    @Test
    void testResetAndStartClearsPreviousSuspendedState() {
        final StopWatch watch = StopWatch.createStarted();
        watch.suspend();
        assertResetAndStartClearsPreviousStopState(watch);
    }

    @Test
    void testResetAndStartClearsPreviousSuspendedStopState() {
        final StopWatch watch = StopWatch.createStarted();
        watch.suspend();
        assertNotNull(watch.getStopInstant());
        watch.stop();
        assertResetAndStartClearsPreviousStopState(watch);
    }

    @Test
    void testRun() throws Throwable {
        final StopWatch watch = new StopWatch();
        final AtomicInteger i = new AtomicInteger();
        watch.run(i::incrementAndGet);
        assertEquals(1, i.get());
        watch.runT(i::incrementAndGet);
        assertEquals(2, i.get());
        final IOException e = assertThrows(IOException.class, () -> watch.runT(this::throwIOException));
        assertEquals("A", e.getMessage());
        // test state
        assertTrue(watch.isSuspended());
        watch.run(() -> {
            assertTrue(watch.isStarted());
            i.incrementAndGet();
        });
        assertEquals(3, i.get());
        assertTrue(watch.isSuspended());
        final long nanos1 = watch.getDuration().toNanos();
        assertTrue(nanos1 > 0);
        // test state
        assertTrue(watch.isSuspended());
        watch.runT(() -> {
            assertTrue(watch.isStarted());
            i.incrementAndGet();
        });
        assertEquals(4, i.get());
        assertTrue(watch.isSuspended());
        assertTrue(watch.getDuration().toNanos() >= nanos1);
    }

    @Test
    void testSimple() throws InterruptedException {
        final StopWatch watch = StopWatch.createStarted();
        final Duration sleepDuration = MIN_DURATION;
        sleepPlus1(sleepDuration);
        watch.stop();
        final long time = watch.getTime();
        final Duration duration = watch.getDuration();
        assertEquals(time, watch.getTime());
        assertEquals(duration, watch.getDuration());
        assertTrue(duration.compareTo(sleepDuration) >= 0, () -> "duration: " + duration);
        watch.reset();
        assertEquals(0, watch.getTime());
        assertEquals(Duration.ZERO, watch.getDuration());
    }

    @Test
    void testSplit() throws InterruptedException {
        final StopWatch watch = StopWatch.createStarted();
        final Duration sleepDuration = MIN_DURATION;
        final long sleepMillis = sleepDuration.toMillis();
        assertTrue(sleepMillis > 0);
        sleepPlus1(sleepDuration);
        watch.split();
        final long splitTime = watch.getSplitTime();
        final Duration splitDuration = watch.getSplitDuration();
        assertEquals(splitTime, watch.getSplitDuration().toMillis());
        assertEquals(SPLIT_CLOCK_STR_LEN, watch.toSplitString().length(), "Formatted split string not the correct length");
        sleepPlus1(sleepDuration);
        watch.unsplit();
        sleepPlus1(sleepDuration);
        watch.stop();
        final long totalTime = watch.getTime();
        final Duration totalDuration = watch.getDuration();
        assertTrue(splitTime >= sleepMillis, () -> "splitTime: " + splitTime);
        assertTrue(splitDuration.toMillis() >= sleepMillis, () -> "splitDuration: " + splitDuration);
        final long sleepMillisX3 = sleepMillis * 3;
        assertTrue(totalTime >= sleepMillisX3 && splitTime < 21000);
        assertTrue(totalDuration.toMillis() >= sleepMillisX3);
    }

    @Test
    void testSplitGetStopInstant() {
      final StopWatch watch = StopWatch.createStarted();
      watch.split();
      assertNotNull(watch.getStopTime());
      assertNotNull(watch.getStopInstant());
    }

    @Test
    void testSplitsWithoutLabels() {
        final StopWatch watch = StopWatch.createStarted();
        final Instant startInstant = watch.getStartInstant();
        watch.split();
        final Duration firstDuration = watch.getSplitDuration();
        watch.split();
        final Duration secondDuration = watch.getSplitDuration();
        watch.split();
        final Duration thirdDuration = watch.getSplitDuration();

        final List<StopWatch.Split> splits = watch.getSplits();
        assertEquals(3, splits.size());
        assertEquals("0", splits.get(0).getLabel());
        assertEquals("1", splits.get(1).getLabel());
        assertEquals("2", splits.get(2).getLabel());
        assertEquals(firstDuration, splits.get(0).getDuration());
        assertEquals(secondDuration, splits.get(1).getDuration());
        assertEquals(thirdDuration, splits.get(2).getDuration());
        assertTrue(firstDuration.compareTo(Duration.ZERO) >= 0);
        assertTrue(secondDuration.compareTo(firstDuration) >= 0);
        assertTrue(thirdDuration.compareTo(secondDuration) >= 0);
        assertEquals(startInstant, watch.getStartInstant());
        assertTrue(watch.isStarted());
        assertFalse(watch.isSuspended());
        watch.stop();
        assertEquals(thirdDuration, watch.getSplitDuration());
        assertTrue(watch.getDuration().compareTo(thirdDuration) >= 0);
    }

    @Test
    void testSplitsWithStringLabels() {
        final StopWatch watch = new StopWatch();
        final String firstLabel = "one";
        final String secondLabel = "two";
        final String thirdLabel = "three";
        watch.start();
        // starting splits
        watch.split(firstLabel);
        watch.split(secondLabel);
        watch.split(thirdLabel);
        watch.stop();
        // getting splits
        final List<StopWatch.Split> splits = watch.getSplits();
        // check size
        assertEquals(3, splits.size());
        // check labels
        assertEquals(firstLabel, splits.get(0).getLabel());
        assertEquals(secondLabel, splits.get(1).getLabel());
        assertEquals(thirdLabel, splits.get(2).getLabel());
        // check time in nanos
        assertTrue(splits.get(0).getDuration().toNanos() > 0);
        assertTrue(splits.get(1).getDuration().toNanos() > 0);
        assertTrue(splits.get(2).getDuration().toNanos() > 0);
        // We can only unsplit once
        watch.unsplit();
        assertEquals(2, watch.getSplits().size());
        assertThrows(IllegalStateException.class, watch::unsplit);
    }

    /**
     * Tests that {@link StopWatch.Split#toString()} encloses the label and duration in square brackets.
     */
    @Test
    void testSplitToString() {
        final StopWatch.Split split = new StopWatch.Split("lap", Duration.ofSeconds(123));
        assertEquals("Split [lap, PT2M3S]", split.toString());
    }

    /**
     * Tests that a rejected labeled split preserves the watch state and any previous split.
     */
    @Test
    void testSplitWithLabelBadStates() {
        final StopWatch watch = new StopWatch();
        assertThrows(IllegalStateException.class, () -> watch.split("unstarted"));
        assertTrue(watch.getSplits().isEmpty());
        assertThrows(IllegalStateException.class, watch::getStartInstant);
        withClock(BEFORE_EPOCH, now -> {
            watch.start();
            watch.split("first");
            watch.suspend();
            now.set(FIXED_END);
            assertRejectedSplit(watch);
            assertTrue(watch.isSuspended());
            watch.stop();
            assertRejectedSplit(watch);
            assertTrue(watch.isStopped());
        });
    }

    @Test
    void testSplitWithLabelGetStopInstant() {
      final StopWatch watch = StopWatch.createStarted();
      watch.split("one");
      assertNotNull(watch.getStopTime());
      assertNotNull(watch.getStopInstant());
    }

    @Test
    void testStatic() {
        final StopWatch watch = StopWatch.createStarted();
        assertTrue(watch.isStarted());
    }

    @Test
    void testStopInstantSimple() throws InterruptedException {
        final StopWatch watch = StopWatch.createStarted();
        final long testStartMillis = System.currentTimeMillis();
        sleepPlus1(MIN_DURATION);
        watch.stop();
        final long testEndMillis = System.currentTimeMillis();
        final Instant stopTime = watch.getStopInstant();
        assertEquals(stopTime, watch.getStopInstant());
        // Only less than, not equal
        assertTrue(testStartMillis < testEndMillis);
        assertTrue(Instant.ofEpochMilli(testStartMillis).isBefore(Instant.ofEpochMilli(testEndMillis)));
    }

    @Test
    void testStopTimeSimple() throws InterruptedException {
        final StopWatch watch = StopWatch.createStarted();
        final long testStartMillis = System.currentTimeMillis();
        sleepPlus1(MIN_DURATION);
        watch.stop();
        final long testEndMillis = System.currentTimeMillis();
        final long stopTime = watch.getStopTime();
        assertEquals(stopTime, watch.getStopTime());
        // Only less than, not equal
        assertTrue(testStartMillis < testEndMillis);
    }

    @Test
    void testSuspend() throws InterruptedException {
        // Enclose the watch's active interval with measurements from the same monotonic clock.
        final long testStartNanos = System.nanoTime();
        final StopWatch watch = StopWatch.createStarted();
        final long testStartMillis = System.currentTimeMillis();
        final Instant testStartInstant = Instant.ofEpochMilli(testStartMillis);
        final Duration sleepDuration = MIN_DURATION;
        sleepPlus1(sleepDuration);
        final long testSuspendMillis = System.currentTimeMillis();
        watch.suspend();
        final long testSuspendNanos = System.nanoTime();
        final Duration testSuspendDuration = Duration.ofNanos(testSuspendNanos - testStartNanos);
        final long suspendTimeMillis = watch.getTime();
        final Duration suspendDuration = watch.getDuration();
        final long stopTimeMillis = watch.getStopTime();
        final Instant stopInstant = watch.getStopInstant();

        assertTrue(testStartMillis <= stopTimeMillis, () -> String.format("testStartMillis %s <= stopTimeMillis %s", testStartMillis, stopTimeMillis));
        assertTrue(testStartInstant.isBefore(stopInstant), () -> String.format("testStartInstant %s < stopInstant %s", testStartInstant, stopInstant));
        assertTrue(testSuspendMillis <= stopTimeMillis, () -> String.format("testSuspendMillis %s <= stopTimeMillis %s", testSuspendMillis, stopTimeMillis));
        assertTrue(testSuspendMillis <= stopInstant.toEpochMilli(),
                () -> String.format("testSuspendMillis %s <= stopInstant %s", testSuspendMillis, stopInstant));
        assertEquals(suspendDuration.toMillis(), suspendTimeMillis);
        assertTrue(suspendDuration.compareTo(sleepDuration) >= 0,
                () -> String.format("suspendDuration %s >= sleepDuration %s", suspendDuration, sleepDuration));
        assertTrue(suspendDuration.compareTo(testSuspendDuration) <= 0,
                () -> String.format("suspendDuration %s <= testSuspendDuration %s", suspendDuration, testSuspendDuration));

        sleepPlus1(sleepDuration);
        assertEquals(suspendDuration, watch.getDuration());
        assertEquals(suspendTimeMillis, watch.getTime());

        // Measure only the resumed interval so the upper bound excludes time spent suspended.
        final long testResumeNanos = System.nanoTime();
        watch.resume();
        sleepPlus1(sleepDuration);
        watch.stop();
        final long testStopNanos = System.nanoTime();
        final Duration testResumeDuration = Duration.ofNanos(testStopNanos - testResumeNanos);
        final Duration totalDuration = watch.getDuration();
        final Duration resumeDuration = totalDuration.minus(suspendDuration);

        assertEquals(totalDuration.toMillis(), watch.getTime());
        assertTrue(resumeDuration.compareTo(sleepDuration) >= 0,
                () -> String.format("resumeDuration %s >= sleepDuration %s", resumeDuration, sleepDuration));
        assertTrue(resumeDuration.compareTo(testResumeDuration) <= 0,
                () -> String.format("resumeDuration %s <= testResumeDuration %s", resumeDuration, testResumeDuration));
    }

    @Test
    void testToSplitString() throws InterruptedException {
        final StopWatch watch = StopWatch.createStarted();
        sleepPlus1(MIN_DURATION);
        watch.split();
        final String splitStr = watch.toSplitString();
        assertEquals(SPLIT_CLOCK_STR_LEN, splitStr.length(), "Formatted split string not the correct length");
    }

    @Test
    void testToSplitStringWithMessage() throws InterruptedException {
        final StopWatch watch = new StopWatch(MESSAGE);
        watch.start();
        sleepPlus1(MIN_DURATION);
        watch.split();
        final String splitStr = watch.toSplitString();
        assertEquals(SPLIT_CLOCK_STR_LEN + MESSAGE.length() + 1, splitStr.length(), "Formatted split string not the correct length");
    }

    @Test
    void testToString() throws InterruptedException {
        //
        final StopWatch watch = StopWatch.createStarted();
        sleepPlus1(MIN_DURATION);
        watch.split();
        final String splitStr = watch.toString();
        assertEquals(SPLIT_CLOCK_STR_LEN, splitStr.length(), "Formatted split string not the correct length");
    }

    @Test
    void testToStringWithMessage() throws InterruptedException {
        assertTrue(new StopWatch(MESSAGE).toString().startsWith(MESSAGE), "message");
        //
        final StopWatch watch = new StopWatch(MESSAGE);
        watch.start();
        sleepPlus1(MIN_DURATION);
        watch.split();
        final String splitStr = watch.toString();
        assertEquals(SPLIT_CLOCK_STR_LEN + MESSAGE.length() + 1, splitStr.length(), "Formatted split string not the correct length");
    }

    private int throwIOException() throws IOException {
        throw new IOException("A");
    }
}
