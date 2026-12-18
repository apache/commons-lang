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
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collection;
import java.util.List;

import org.apache.commons.lang3.ArrayUtils;
import org.apache.commons.lang3.StringUtils;
import org.junit.jupiter.api.Test;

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

    private final TestFeature feature = new TestFeature();

    /**
     * Checks the fixture's identity and its expected field and value pairs in any order.
     *
     * @param actual the formatted object.
     * @param expectedFields the field names expected in the output.
     */
    private void assertIncludedFields(final String actual, final String... expectedFields) {
        final String prefix = expectedIdentity(feature) + "[";
        assertTrue(actual.startsWith(prefix) && actual.endsWith("]"), actual);
        final String[] entries = StringUtils.splitPreserveAllTokens(actual.substring(prefix.length(), actual.length() - 1), ',');
        assertEquals(expectedFields.length, entries.length, actual);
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

    @Test
    void test_toStringInclude() {
        final String toString = ReflectionToStringBuilder.toStringInclude(feature, SINGLE_FIELD_TO_SHOW);
        assertIncludedFields(toString, SINGLE_FIELD_TO_SHOW);
    }

    @Test
    void test_toStringIncludeArray() {
        final String toString = ReflectionToStringBuilder.toStringInclude(feature, FIELDS_TO_SHOW);
        assertIncludedFields(toString, FIELDS_TO_SHOW);
    }

    @Test
    void test_toStringIncludeArrayWithNull() {
        final String toString = ReflectionToStringBuilder.toStringInclude(feature, new String[]{null});
        assertIncludedFields(toString, FIELDS);
    }

    @Test
    void test_toStringIncludeArrayWithNulls() {
        final String toString = ReflectionToStringBuilder.toStringInclude(feature, null, null);
        assertIncludedFields(toString, FIELDS);
    }

    @Test
    void test_toStringIncludeCollection() {
        final List<String> includeList = new ArrayList<>();
        includeList.add(SINGLE_FIELD_TO_SHOW);
        final String toString = ReflectionToStringBuilder.toStringInclude(feature, includeList);
        assertIncludedFields(toString, SINGLE_FIELD_TO_SHOW);
    }

    @Test
    void test_toStringIncludeCollectionWithNull() {
        final List<String> includeList = new ArrayList<>();
        includeList.add(null);
        final String toString = ReflectionToStringBuilder.toStringInclude(feature, includeList);
        assertIncludedFields(toString, FIELDS);
    }

    @Test
    void test_toStringIncludeCollectionWithNulls() {
        final List<String> includeList = new ArrayList<>();
        includeList.add(null);
        includeList.add(null);
        final String toString = ReflectionToStringBuilder.toStringInclude(feature, includeList);
        assertIncludedFields(toString, FIELDS);
    }

    @Test
    void test_toStringIncludeCollectionWithUnsortedFieldNames() {
        final List<String> original = Arrays.asList(FIELDS[3], null, FIELDS[3], FIELDS[0]);
        final List<String> includeList = new ArrayList<>(original);
        assertIncludedFields(ReflectionToStringBuilder.toStringInclude(feature, includeList), FIELDS_TO_SHOW);
        assertEquals(original, includeList);
    }

    @Test
    void test_toStringIncludeEmptyArray() {
        final String toString = ReflectionToStringBuilder.toStringInclude(feature, ArrayUtils.EMPTY_STRING_ARRAY);
        assertIncludedFields(toString, FIELDS);
    }

    @Test
    void test_toStringIncludeEmptyCollection() {
        final String toString = ReflectionToStringBuilder.toStringInclude(feature, new ArrayList<>());
        assertIncludedFields(toString, FIELDS);
    }

    @Test
    void test_toStringIncludeNullArray() {
        final String toString = ReflectionToStringBuilder.toStringInclude(feature, (String[]) null);
        assertIncludedFields(toString, FIELDS);
    }

    @Test
    void test_toStringIncludeNullArrayMultiplesValues() {
        final String toString = ReflectionToStringBuilder.toStringInclude(feature, null, null, null, null);
        assertIncludedFields(toString, FIELDS);
    }

    @Test
    void test_toStringIncludeNullCollection() {
        final String toString = ReflectionToStringBuilder.toStringInclude(feature, (Collection<String>) null);
        assertIncludedFields(toString, FIELDS);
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
