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

import java.util.Arrays;
import java.util.Collections;

import org.apache.commons.lang3.builder.ToStringStyleTest.Person;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.parallel.Isolated;

/**
 * Sets the default {@link ToStringBuilder} style for each test and restores the previous style afterward.
 */
@Isolated("Temporarily changes the default ToStringBuilder style.")
abstract class AbstractDefaultStyleTest extends AbstractBuilderTest {

    /**
     * Checks size summaries and full details for empty, singleton, and two-element integer arrays.
     *
     * @param base the object being formatted.
     * @param prefix the expected text before the field value.
     * @param suffix the expected text after the field value.
     */
    static void assertArraySummaryAndDetail(final Object base, final String prefix, final String suffix) {
        assertSummaryAndDetail(base, new Integer[0], prefix + "<size=0>" + suffix, prefix + "{}" + suffix);
        assertSummaryAndDetail(base, new Integer[] { 3 }, prefix + "<size=1>" + suffix, prefix + "{3}" + suffix);
        assertSummaryAndDetail(base, new Integer[] { 3, 4 }, prefix + "<size=2>" + suffix, prefix + "{3,4}" + suffix);
    }

    /**
     * Checks size summaries and full details for empty, singleton, and two-element lists.
     *
     * @param base the object being formatted.
     * @param prefix the expected text before the field value.
     * @param suffix the expected text after the field value.
     */
    static void assertCollectionSummaryAndDetail(final Object base, final String prefix, final String suffix) {
        assertSummaryAndDetail(base, Collections.emptyList(), prefix + "<size=0>" + suffix, prefix + "[]" + suffix);
        assertSummaryAndDetail(base, Collections.singletonList(3), prefix + "<size=1>" + suffix, prefix + "[3]" + suffix);
        assertSummaryAndDetail(base, Arrays.asList(3, 4), prefix + "<size=2>" + suffix, prefix + "[3, 4]" + suffix);
    }

    /**
     * Checks a long array containing a negative value.
     */
    static void assertLongArray(final Object base, final String expected, final String expectedNull) {
        assertArrayFormatting(base, new long[] { 1, 2, -3, 4 }, expected, expectedNull, ToStringBuilder::append);
    }

    /**
     * Checks size summaries and full details for empty and singleton maps.
     *
     * @param base the object being formatted.
     * @param prefix the expected text before the field value.
     * @param suffix the expected text after the field value.
     */
    static void assertMapSummaryAndDetail(final Object base, final String prefix, final String suffix) {
        assertSummaryAndDetail(base, Collections.emptyMap(), prefix + "<size=0>" + suffix, prefix + "{}" + suffix);
        assertSummaryAndDetail(base, Collections.singletonMap("k", "v"), prefix + "<size=1>" + suffix, prefix + "{k=v}" + suffix);
    }

    /**
     * Checks a ragged array of longs with a null row.
     */
    static void assertNestedLongArray(final Object base, final String expected, final String expectedNull) {
        assertArrayFormatting(base, new long[][] { { 1, 2 }, null, { 5 } }, expected, expectedNull, ToStringBuilder::append);
    }

    /**
     * Checks an object array containing null, the base object, and an int array.
     */
    static void assertObjectArray(final Object base, final String expected, final String expectedNull) {
        assertArrayFormatting(base, new Object[] { null, base, new int[] { 3, 6 } }, expected, expectedNull, ToStringBuilder::append);
    }

    /**
     * Checks both detail settings through {@link ToStringBuilder#append(String, Object, boolean)}, including for arrays.
     *
     * @param base the object being formatted.
     * @param value the value of field {@code a}.
     * @param summary the expected output with full detail disabled.
     * @param detail the expected output with full detail enabled.
     */
    static void assertSummaryAndDetail(final Object base, final Object value, final String summary, final String detail) {
        assertEquals(summary, new ToStringBuilder(base).append("a", value, false).toString());
        assertEquals(detail, new ToStringBuilder(base).append("a", value, true).toString());
    }

    /**
     * Appends the person's fields in display order using the current default style.
     *
     * @param person the person to format.
     * @return the builder so tests can append additional fields.
     */
    static ToStringBuilder personBuilder(final Person person) {
        return new ToStringBuilder(person).append("name", person.name).append("age", person.age).append("smoker", person.smoker);
    }

    private ToStringStyle previousStyle;

    /**
     * Gets the style to use as the default for the current test.
     *
     * @return the style to test.
     */
    abstract ToStringStyle getStyle();

    @BeforeEach
    final void setUp() {
        previousStyle = ToStringBuilder.getDefaultStyle();
        ToStringBuilder.setDefaultStyle(getStyle());
    }

    @AfterEach
    final void tearDown() {
        ToStringBuilder.setDefaultStyle(previousStyle);
    }
}
