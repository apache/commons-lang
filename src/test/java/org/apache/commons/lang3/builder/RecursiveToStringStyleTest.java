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
package org.apache.commons.lang3.builder;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.math.BigDecimal;
import java.math.BigInteger;
import java.util.ArrayList;
import java.util.Collections;
import java.util.HashMap;
import java.util.List;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.concurrent.atomic.AtomicLong;
import java.util.stream.Stream;

import org.apache.commons.lang3.mutable.MutableBoolean;
import org.apache.commons.lang3.mutable.MutableByte;
import org.apache.commons.lang3.mutable.MutableDouble;
import org.apache.commons.lang3.mutable.MutableFloat;
import org.apache.commons.lang3.mutable.MutableInt;
import org.apache.commons.lang3.mutable.MutableLong;
import org.apache.commons.lang3.mutable.MutableShort;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.MethodSource;

/**
 * Tests {@link RecursiveToStringStyle}.
 */
class RecursiveToStringStyleTest extends AbstractToStringStyleTest {

    static class Job {

        /**
         * Test String field.
         */
        String title;
    }

    static class Person {

        /**
         * Test String field.
         */
        String name;

        /**
         * Test integer field.
         */
        int age;

        /**
         * Test boolean field.
         */
        boolean smoker;

        /**
         * Test Object field.
         */
        Job job;
    }

    private static final String BASE_IDENTITY = expectedIdentity(BASE);

    /**
     * Supplies wrapper arrays and the expected output when each is nested in an object array.
     *
     * @return the named arrays and their expected suffixes.
     */
    static Stream<Arguments> wrapperArrays() {
        final String integerSuffix = "[{<null>,5,{3,6}}]";
        final String decimalSuffix = "[{<null>,5,{3.0,6.0}}]";
        final String booleanSuffix = "[{<null>,5,{true,false}}]";
        return Stream.of(
                arrayWithSuffix(new AtomicLong[] { new AtomicLong(3), new AtomicLong(6) }, integerSuffix),
                arrayWithSuffix(new AtomicInteger[] { new AtomicInteger(3), new AtomicInteger(6) }, integerSuffix),
                arrayWithSuffix(new AtomicBoolean[] { new AtomicBoolean(true), new AtomicBoolean(false) }, booleanSuffix),
                arrayWithSuffix(new BigDecimal[] { BigDecimal.valueOf(3), BigDecimal.valueOf(6) }, integerSuffix),
                arrayWithSuffix(new BigDecimal[] { BigDecimal.valueOf(3.0), BigDecimal.valueOf(6.0) }, decimalSuffix),
                arrayWithSuffix(new BigInteger[] { BigInteger.valueOf(3), BigInteger.valueOf(6) }, integerSuffix),
                arrayWithSuffix(new MutableLong[] { new MutableLong(3), new MutableLong(6) }, integerSuffix),
                arrayWithSuffix(new MutableInt[] { new MutableInt(3), new MutableInt(6) }, integerSuffix),
                arrayWithSuffix(new MutableShort[] { new MutableShort(3), new MutableShort(6) }, integerSuffix),
                arrayWithSuffix(new MutableByte[] { new MutableByte((byte) 3), new MutableByte((byte) 6) }, integerSuffix),
                arrayWithSuffix(new MutableFloat[] { new MutableFloat(3f), new MutableFloat(6f) }, decimalSuffix),
                arrayWithSuffix(new MutableDouble[] { new MutableDouble(3d), new MutableDouble(6d) }, decimalSuffix),
                arrayWithSuffix(new MutableBoolean[] { new MutableBoolean(true), new MutableBoolean(false) }, booleanSuffix),
                arrayWithSuffix(new Character[] { '3', '6' }, integerSuffix),
                arrayWithSuffix(new Long[] { 3L, 6L }, integerSuffix),
                arrayWithSuffix(new Integer[] { 3, 6 }, integerSuffix),
                arrayWithSuffix(new Short[] { 3, 6 }, integerSuffix),
                arrayWithSuffix(new Byte[] { 3, 6 }, integerSuffix),
                arrayWithSuffix(new Float[] { 3f, 6f }, decimalSuffix),
                arrayWithSuffix(new Double[] { 3d, 6d }, decimalSuffix),
                arrayWithSuffix(new Boolean[] { true, false }, booleanSuffix));
    }

    RecursiveToStringStyleTest() {
        super(new RecursiveToStringStyle(), BASE_IDENTITY);
    }

    @Override
    @Test
    void testCollection() {
        final List<Integer> list = new ArrayList<>();
        final String detailPrefix = BASE_IDENTITY + "[a=" + expectedIdentity(list);
        assertSummaryAndDetail(BASE, list, BASE_IDENTITY + "[a=<size=0>]", detailPrefix + "{}]");
        list.add(3);
        assertSummaryAndDetail(BASE, list, BASE_IDENTITY + "[a=<size=1>]", detailPrefix + "{3}]");
        list.add(4);
        assertSummaryAndDetail(BASE, list, BASE_IDENTITY + "[a=<size=2>]", detailPrefix + "{3,4}]");
    }

    @Test
    void testEmptyHashMapAndStringArray() {
        final String summary = BASE_IDENTITY + "[a=<size=0>]";
        final String detail = BASE_IDENTITY + "[a={}]";
        assertSummaryAndDetail(BASE, new HashMap<>(), summary, detail);
        assertSummaryAndDetail(BASE, new String[0], summary, detail);
    }

    @Test
    void testMaxOutputLengthOnlyAbbreviatesPreviouslyRenderedObjects() {
        final Object rendered = new Object();
        final Object truncated = new Object();
        final String identity = expectedIdentity(rendered);
        final String prefix = BASE_IDENTITY + "[" + identity + "[],";
        final RecursiveToStringStyle style = RecursiveToStringStyle.builder().setMaxOutputLength(prefix.length()).get();
        assertEquals(prefix + "...<truncated>,...<truncated>," + identity + "]",
                new ToStringBuilder(BASE, style).append(rendered).append(truncated).append(truncated).append(rendered).toString());
    }

    /**
     * With an output-length limit configured, nested objects past the limit are elided with a
     * clear truncation marker.
     */
    @Test
    void testMaxOutputLengthTruncates() {
        final List<Object> list = new ArrayList<>();
        for (int i = 0; i < 100; i++) {
            list.add(new ArrayList<>(Collections.singletonList("item" + i)));
        }
        final String s = new ToStringBuilder(BASE, RecursiveToStringStyle.builder().setMaxOutputLength(200).get()).append("g", list, true).toString();
        assertTrue(s.contains("...<truncated>"), "Truncation marker expected: " + s);
        assertTrue(s.length() < 10_000, "Output must be throttled, was " + s.length());
    }

    @Test
    void testPerson() {
        final Person p = new Person();
        p.name = "John Doe";
        p.age = 33;
        p.smoker = false;
        p.job = new Job();
        p.job.title = "Manager";
        final String baseStr = expectedIdentity(p);
        final String jobStr = expectedIdentity(p.job);
        final ReflectionToStringBuilder builder = new ReflectionToStringBuilder(p, getStyle());
        final String expected = baseStr + (builder.isForceAccessible() ? "[age=33,job=" + jobStr + "[title=Manager],name=John Doe,smoker=false]"
                : "[age=<null>,job=<null>,name=<null>,smoker=<null>]");
        assertEquals(expected, builder.toString());
    }

    @Test
    void testRepeatedValuesAcceptedByCustomStyle() {
        final RecursiveToStringStyle style = new RecursiveToStringStyle() {
            private static final long serialVersionUID = 1L;

            @Override
            protected boolean accept(final Class<?> clazz) {
                return true;
            }

            @Override
            public void appendDetail(final StringBuffer buffer, final String fieldName, final Object value) {
                buffer.append(value);
            }
        };
        final Object[] values = { BigInteger.TEN, Boolean.TRUE, 'x' };
        assertEquals(BASE_IDENTITY + "[{10,true,x},{10,true,x}]", new ToStringBuilder(BASE, style).append(values).append(values).toString());
    }

    /**
     * A shared (acyclic) reference is detailed once per top-level call; the second occurrence
     * is rendered in the abbreviated {@code Object.toString()} format instead of re-traversed.
     */
    @Test
    void testSharedReferenceDetailedOnce() {
        final ArrayList<Object> shared = new ArrayList<>(Collections.singletonList("x"));
        final String sharedStr = expectedIdentity(shared);
        assertEquals(BASE_IDENTITY + "[a=" + sharedStr + "{x},b=" + sharedStr + "]",
                new ToStringBuilder(BASE).append("a", shared, true).append("b", shared, true).toString());
    }

    /**
     * A deep reference diamond (each level holding two references to the same child) must be
     * traversed in linear time and produce linear output. Without the per-call visited set,
     * this 40-level diamond would require ~2^40 traversals.
     */
    @Test
    void testSharedReferenceDiamondIsLinear() {
        List<Object> child = new ArrayList<>(Collections.singletonList("leaf"));
        for (int i = 0; i < 40; i++) {
            final List<Object> parent = new ArrayList<>();
            parent.add(child);
            parent.add(child);
            child = parent;
        }
        final String s = new ToStringBuilder(BASE).append("g", child, true).toString();
        assertTrue(s.contains("leaf"), "The graph content must still be rendered");
        assertTrue(s.length() < 100_000, "Output must be linear in graph size, was " + s.length());
    }

    @ParameterizedTest(name = "{0} with suffix {1}")
    @MethodSource("wrapperArrays")
    void testWrapperArray(final Object[] array, final String expectedSuffix) {
        assertEquals(BASE_IDENTITY + expectedSuffix, new ToStringBuilder(BASE).append(new Object[] { null, BASE, array }).toString());
    }
}
