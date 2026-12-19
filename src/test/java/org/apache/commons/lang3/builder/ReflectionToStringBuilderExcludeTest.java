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

import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.stream.Stream;

import org.apache.commons.lang3.ArrayUtils;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.MethodSource;

/**
 * Tests field exclusion in {@link ReflectionToStringBuilder}.
 */
class ReflectionToStringBuilderExcludeTest extends AbstractBuilderTest {

    final class TestFixture {
        @SuppressWarnings("unused")
        private final String secretField = SECRET_VALUE;

        @SuppressWarnings("unused")
        private final String showField = NOT_SECRET_VALUE;
    }

    private static final String NOT_SECRET_FIELD = "showField";

    private static final String NOT_SECRET_VALUE = "Hello World!";

    private static final String SECRET_FIELD = "secretField";

    private static final String SECRET_VALUE = "secret value";

    /**
     * Supplies filters that exclude neither field, the secret field, or both fields.
     *
     * @return the input names and expected exclusions.
     */
    static Stream<Arguments> excludeFieldNames() {
        return fieldNameFilters(SECRET_FIELD, SECRET_FIELD, NOT_SECRET_FIELD);
    }

    private final TestFixture fixture = new TestFixture();

    /**
     * Checks both fields and the empty result when both are excluded.
     *
     * @param actual the formatted object.
     * @param excludedFields the fields expected to be excluded.
     */
    private void assertExcludedFields(final String actual, final String[] excludedFields) {
        final String[] entries = assertFieldEntries(fixture, actual, 2 - excludedFields.length);
        if (!ArrayUtils.contains(excludedFields, SECRET_FIELD)) {
            assertTrue(ArrayUtils.contains(entries, SECRET_FIELD + "=" + accessibleString(SECRET_VALUE)), actual);
        }
        if (!ArrayUtils.contains(excludedFields, NOT_SECRET_FIELD)) {
            assertTrue(ArrayUtils.contains(entries, NOT_SECRET_FIELD + "=" + accessibleString(NOT_SECRET_VALUE)), actual);
        }
    }

    @ParameterizedTest(name = "{0}")
    @MethodSource("excludeFieldNames")
    void test_toStringExcludeArray(final String[] names, final String[] excludedFields) {
        final String[] input = ArrayUtils.clone(names);
        assertExcludedFields(ReflectionToStringBuilder.toStringExclude(fixture, input), excludedFields);
        assertArrayEquals(names, input);
    }

    @ParameterizedTest(name = "{0}")
    @MethodSource("excludeFieldNames")
    void test_toStringExcludeCollection(final String[] names, final String[] excludedFields) {
        final List<String> original = names == null ? null : Arrays.asList(names);
        final List<String> input = original == null ? null : new ArrayList<>(original);
        assertExcludedFields(ReflectionToStringBuilder.toStringExclude(fixture, input), excludedFields);
        assertEquals(original, input);
    }
}
