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

import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.File;
import java.lang.reflect.Field;
import java.math.BigInteger;
import java.time.LocalDate;
import java.util.ArrayList;
import java.util.HashMap;
import java.util.List;
import java.util.Map;

import org.apache.commons.lang3.AbstractLangTest;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.condition.EnabledForJreRange;
import org.junit.jupiter.api.condition.JRE;

/**
 * Tests {@link ToStringBuilder} and {@link ReflectionToStringBuilder} behavior when reflecting over
 * JDK encapsulated classes under strong encapsulation (LANG-1685).
 */
class ToStringBuilderJdkEncapsulationTest extends AbstractLangTest {

    private static final class AccessibleHolder {

        private final String name = "commons-lang";
        private final int count = 42;
    }

    private static final class NestedJdkHolder {

        private final String label = "nested";
        private final List<String> items = new ArrayList<>();
    }

    @Test
    void testAccessibleUserClassStillWorksNormally() {
        final AccessibleHolder holder = new AccessibleHolder();
        final String result = ToStringBuilder.reflectionToString(holder);
        assertNotNull(result);
        assertTrue(result.contains("name=commons-lang"));
        assertTrue(result.contains("count=42"));
        assertFalse(result.contains("[reflection inaccessible]"));
    }

    @Test
    void testArrayListReflectionDoesNotThrow() {
        final List<String> list = new ArrayList<>();
        list.add("alpha");
        final String result = assertDoesNotThrow(() -> ToStringBuilder.reflectionToString(list));
        assertNotNull(result);
        assertFalse(result.isEmpty());
    }

    @Test
    @EnabledForJreRange(min = JRE.JAVA_16)
    void testEncapsulatedJavaIoFileGracefulDegradation() {
        final File file = new File("sample.txt");
        final String result = assertDoesNotThrow(() -> ToStringBuilder.reflectionToString(file));
        assertNotNull(result);
        assertTrue(result.contains("[reflection inaccessible]"));
    }

    @Test
    @EnabledForJreRange(min = JRE.JAVA_16)
    void testEncapsulatedJavaMathBigIntegerGracefulDegradation() {
        final String result = assertDoesNotThrow(() -> ReflectionToStringBuilder.toString(BigInteger.TEN));
        assertNotNull(result);
        assertTrue(result.contains("[reflection inaccessible]"));
    }

    @Test
    void testHashMapReflectionDoesNotThrow() {
        final Map<String, String> map = new HashMap<>();
        map.put("key", "value");
        final String result = assertDoesNotThrow(() -> ToStringBuilder.reflectionToString(map));
        assertNotNull(result);
        assertFalse(result.isEmpty());
    }

    @Test
    void testLocalDateReflectionDoesNotThrow() {
        final LocalDate date = LocalDate.of(2026, 12, 11);
        final String result = assertDoesNotThrow(() -> ToStringBuilder.reflectionToString(date));
        assertNotNull(result);
        assertFalse(result.isEmpty());
    }

    @Test
    void testNestedJdkHolderWithExcludeNullValues() {
        final NestedJdkHolder holder = new NestedJdkHolder();
        final String result = assertDoesNotThrow(() -> ReflectionToStringBuilder.toString(holder, null, false, true));
        assertNotNull(result);
        assertTrue(result.contains("label=nested"));
    }

    @Test
    void testOtherRuntimeExceptionsAreStillPropagated() {
        final AccessibleHolder holder = new AccessibleHolder();
        final ReflectionToStringBuilder builder = new ReflectionToStringBuilder(holder) {
            @Override
            protected Object getValue(final Field field) throws IllegalAccessException {
                throw new IllegalStateException("simulated runtime failure");
            }
        };
        try {
            assertThrows(IllegalStateException.class, builder::toString);
        } finally {
            ToStringStyle.unregister(holder);
        }
    }
}
