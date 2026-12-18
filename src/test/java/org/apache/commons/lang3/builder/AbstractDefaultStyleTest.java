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

import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.parallel.Isolated;

/**
 * Sets the default {@link ToStringBuilder} style for each test and restores the previous style afterward.
 */
@Isolated("Temporarily changes the default ToStringBuilder style.")
abstract class AbstractDefaultStyleTest extends AbstractBuilderTest {

    /**
     * Checks a long array containing a negative value.
     */
    static void assertLongArray(final Object base, final String expected, final String expectedNull) {
        assertArrayFormatting(base, new long[] { 1, 2, -3, 4 }, expected, expectedNull, ToStringBuilder::append);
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
