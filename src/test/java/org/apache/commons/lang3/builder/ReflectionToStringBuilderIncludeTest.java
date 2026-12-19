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
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.List;
import java.util.stream.Stream;

import org.apache.commons.lang3.ArrayUtils;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.MethodSource;

/**
 * Tests field inclusion in {@link ReflectionToStringBuilder}.
 */
class ReflectionToStringBuilderIncludeTest extends AbstractBuilderTest {

    final class TestFeature {
        @SuppressWarnings("unused")
        private final String field1 = VALUES[0];

        @SuppressWarnings("unused")
        private final String field2 = VALUES[1];

        @SuppressWarnings("unused")
        private final String field3 = VALUES[2];

        @SuppressWarnings("unused")
        private final String field4 = VALUES[3];

        @SuppressWarnings("unused")
        private final String field5 = VALUES[4];
    }

    private static final String[] FIELDS = {"field1", "field2", "field3", "field4", "field5"};

    private static final String[] VALUES = {"value 1", "value 2", "value 3", "value 4", "value 5"};

    private static final String SINGLE_FIELD_TO_SHOW = FIELDS[2];

    private static final String[] FIELDS_TO_SHOW = {FIELDS[0], FIELDS[3]};

    /**
     * Supplies filters that include all fields, a single field, or two fields.
     *
     * @return the input names and expected inclusions.
     */
    static Stream<Arguments> includeFieldNames() {
        return fieldNameFilters(SINGLE_FIELD_TO_SHOW, FIELDS_TO_SHOW[0], FIELDS_TO_SHOW[1]);
    }

    private final TestFeature feature = new TestFeature();

    /**
     * Checks the fixture's identity and its expected field and value pairs in any order.
     *
     * @param actual the formatted object.
     * @param includedFields the fields to include, or an empty array for all fields.
     */
    private void assertIncludedFields(final String actual, final String... includedFields) {
        final String[] expectedFields = includedFields.length == 0 ? FIELDS : includedFields;
        final String[] entries = assertFieldEntries(feature, actual, expectedFields.length);
        for (int i = 0; i < FIELDS.length; i++) {
            final String field = FIELDS[i];
            if (ArrayUtils.contains(expectedFields, field)) {
                final String entry = field + "=" + accessibleString(VALUES[i]);
                assertTrue(ArrayUtils.contains(entries, entry), () -> entry + " in " + actual);
            }
        }
    }

    @Test
    void test_toStringDefaultBehavior() {
        final ReflectionToStringBuilder builder = new ReflectionToStringBuilder(feature);
        final String toString = builder.toString();
        assertIncludedFields(toString, FIELDS);
    }

    @ParameterizedTest(name = "{0}")
    @MethodSource("includeFieldNames")
    void test_toStringIncludeArray(final String[] names, final String[] includedFields) {
        final String[] input = ArrayUtils.clone(names);
        assertIncludedFields(ReflectionToStringBuilder.toStringInclude(feature, input), includedFields);
        assertArrayEquals(names, input);
    }

    @ParameterizedTest(name = "{0}")
    @MethodSource("includeFieldNames")
    void test_toStringIncludeCollection(final String[] names, final String[] includedFields) {
        final List<String> original = names == null ? null : Arrays.asList(names);
        final List<String> input = original == null ? null : new ArrayList<>(original);
        assertIncludedFields(ReflectionToStringBuilder.toStringInclude(feature, input), includedFields);
        assertEquals(original, input);
    }

    @Test
    void test_toStringIncludeWithoutInformingFields() {
        final String toString = ReflectionToStringBuilder.toStringInclude(feature);
        assertIncludedFields(toString, FIELDS);
    }

    @Test
    void test_toStringLegacyCollectionWithNullToString() {
        final List<?> legacyNames = Arrays.asList(new StringBuilder(SINGLE_FIELD_TO_SHOW), new Object() {
            @Override
            public String toString() {
                return null;
            }
        });
        @SuppressWarnings("unchecked")
        final List<String> fieldNames = (List<String>) legacyNames;
        assertEquals(ReflectionToStringBuilder.toStringInclude(feature, SINGLE_FIELD_TO_SHOW), ReflectionToStringBuilder.toStringInclude(feature, fieldNames));
        assertEquals(ReflectionToStringBuilder.toStringExclude(feature, SINGLE_FIELD_TO_SHOW), ReflectionToStringBuilder.toStringExclude(feature, fieldNames));
        final List<String> nullNameOnly = fieldNames.subList(1, 2);
        assertIncludedFields(ReflectionToStringBuilder.toStringInclude(feature, nullNameOnly), FIELDS);
    }

    @Test
    void test_toStringSetIncludeAndExcludeWithIntersection() {
        final ReflectionToStringBuilder builder = new ReflectionToStringBuilder(feature);
        builder.setExcludeFieldNames(FIELDS[1], FIELDS[4]);
        builder.setIncludeFieldNames(FIELDS[0], FIELDS[1]);
        assertThrows(IllegalStateException.class, () -> builder.toString());
    }

    @Test
    void test_toStringSetIncludeAndExcludeWithoutIntersection() {
        final ReflectionToStringBuilder builder = new ReflectionToStringBuilder(feature);
        builder.setExcludeFieldNames(FIELDS[1], FIELDS[4]);
        builder.setIncludeFieldNames(FIELDS_TO_SHOW);
        final String toString = builder.toString();
        assertIncludedFields(toString, FIELDS_TO_SHOW);
    }

    @Test
    void test_toStringSetIncludeAndExcludeWithRandomFieldsWithIntersection() {
        final ReflectionToStringBuilder builder = new ReflectionToStringBuilder(feature);
        builder.setExcludeFieldNames(FIELDS[1], "random1");
        builder.setIncludeFieldNames("random1");
        assertThrows(IllegalStateException.class, () -> builder.toString());
    }

    @Test
    void test_toStringSetIncludeAndExcludeWithRandomFieldsWithoutIntersection() {
        final ReflectionToStringBuilder builder = new ReflectionToStringBuilder(feature);
        builder.setExcludeFieldNames(FIELDS[1], "random1");
        builder.setIncludeFieldNames("random2", SINGLE_FIELD_TO_SHOW);
        final String toString = builder.toString();
        assertIncludedFields(toString, SINGLE_FIELD_TO_SHOW);
    }

    @Test
    void test_toStringSetIncludeWithMultipleNullFields() {
        validateClearingIncludeFields(null, null, null);
    }

    @Test
    void test_toStringSetIncludeWithNullArray() {
        validateClearingIncludeFields((String[]) null);
    }

    private void validateClearingIncludeFields(final String... fieldNames) {
        final ReflectionToStringBuilder builder = new ReflectionToStringBuilder(feature);
        builder.setExcludeFieldNames(FIELDS[1], FIELDS[4]);
        builder.setIncludeFieldNames(FIELDS_TO_SHOW);
        builder.setIncludeFieldNames(fieldNames);
        assertIncludedFields(builder.toString(), FIELDS[0], FIELDS[2], FIELDS[3]);
    }
}
