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

import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;

import org.apache.commons.lang3.AbstractLangTest;
import org.junit.jupiter.api.Test;
import org.junitpioneer.jupiter.ClearSystemProperty;
import org.junitpioneer.jupiter.SetSystemProperty;

/**
 * Tests how {@link AbstractReflection#isForceAccessible()} resolves its value.
 */
class AbstractReflectionForceAccessibleTest extends AbstractLangTest {

    @Test
    @ClearSystemProperty(key = AbstractReflectionTest.FORCE_ACCESSIBLE)
    void testDefaultIsTrue() {
        assertTrue(new HashCodeBuilder().isForceAccessible());
        assertTrue(new HashCodeBuilder(17, 37).isForceAccessible());
        assertTrue(new EqualsBuilder().isForceAccessible());
        assertTrue(new CompareToBuilder().isForceAccessible());
        assertTrue(HashCodeBuilder.builder().setInitialOddNumber(17).setMultiplierOddNumber(37).get().isForceAccessible());
    }

    @Test
    @SetSystemProperty(key = AbstractReflectionTest.FORCE_ACCESSIBLE, value = "true")
    void testExplicitFalseOverridesSystemProperty() {
        assertFalse(HashCodeBuilder.builder().setInitialOddNumber(17).setMultiplierOddNumber(37).setForceAccessible(false).get().isForceAccessible());
        assertFalse(EqualsBuilder.builder().setForceAccessible(false).get().isForceAccessible());
    }

    @Test
    @SetSystemProperty(key = AbstractReflectionTest.FORCE_ACCESSIBLE, value = "false")
    void testExplicitTrueOverridesSystemProperty() {
        assertTrue(HashCodeBuilder.builder().setInitialOddNumber(17).setMultiplierOddNumber(37).setForceAccessible(true).get().isForceAccessible());
        assertTrue(EqualsBuilder.builder().setForceAccessible(true).get().isForceAccessible());
    }

    @Test
    @SetSystemProperty(key = AbstractReflectionTest.FORCE_ACCESSIBLE, value = "false")
    void testSystemPropertyFalse() {
        assertFalse(new HashCodeBuilder().isForceAccessible());
        assertFalse(new HashCodeBuilder(17, 37).isForceAccessible());
        assertFalse(new EqualsBuilder().isForceAccessible());
        assertFalse(new CompareToBuilder().isForceAccessible());
    }
}
