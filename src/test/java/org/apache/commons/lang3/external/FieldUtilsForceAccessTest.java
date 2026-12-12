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
package org.apache.commons.lang3.external;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;

import java.lang.reflect.Field;
import java.util.stream.Stream;

import org.apache.commons.lang3.reflect.FieldUtils;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.parallel.Execution;
import org.junit.jupiter.api.parallel.ExecutionMode;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.MethodSource;
import org.junit.jupiter.params.provider.ValueSource;

/**
 * Tests access to public fields on nested types from outside the package of {@link FieldUtils}.
 */
@Execution(ExecutionMode.SAME_THREAD)
class FieldUtilsForceAccessTest {

    /** Declares public instance and static fields on a private class. */
    private static class PrivateContainer {
        public static int shared = 7;
        public int value = 11;
    }

    /** Declares a public constant on a private interface. */
    private interface PrivateInterface {
        int CONSTANT = 13;
    }

    /** A protected member class has public access in the class file. */
    protected static final class ProtectedContainer {
        public final int fixed = 23;
    }

    /** Inherits public fields from both private types. */
    public static final class PublicChild extends PrivateContainer implements PublicInterface {
        public final int fixed = 23;
    }

    /** Exposes the constant through an interface with different visibility. */
    public interface PublicInterface extends PrivateInterface {
    }

    static Stream<Object> accessibleTargets() {
        return Stream.of(new PublicChild(), new ProtectedContainer());
    }

    static Stream<PrivateContainer> targets() {
        return Stream.of(new PrivateContainer(), new PublicChild());
    }

    @AfterEach
    void resetSharedField() {
        PrivateContainer.shared = 7;
    }

    @Test
    void testGetDeclaredField() throws IllegalAccessException {
        final PrivateContainer target = new PrivateContainer();
        assertEquals(11, FieldUtils.readField(FieldUtils.getDeclaredField(PrivateContainer.class, "value", true), target));
    }

    @Test
    void testGetDeclaredFieldExcludesInheritedFields() {
        assertNull(FieldUtils.getDeclaredField(PublicChild.class, "value", true));
        assertNull(FieldUtils.getDeclaredField(PublicChild.class, "shared", true));
        assertNull(FieldUtils.getDeclaredField(PublicChild.class, "CONSTANT", true));
    }

    @ParameterizedTest
    @MethodSource("targets")
    void testGetField(final PrivateContainer target) throws IllegalAccessException {
        final Field field = FieldUtils.getField(target.getClass(), "value", true);
        assertEquals(PrivateContainer.class, field.getDeclaringClass());
        assertEquals(11, FieldUtils.readField(field, target));
        assertThrows(IllegalAccessException.class, () -> FieldUtils.readField(FieldUtils.getField(target.getClass(), "value", false), target));
    }

    @Test
    void testGetMissingField() {
        assertNull(FieldUtils.getField(PublicChild.class, "missing", true));
        assertNull(FieldUtils.getDeclaredField(PrivateContainer.class, "missing", true));
    }

    @Test
    void testReadDeclaredField() throws IllegalAccessException {
        final PrivateContainer target = new PrivateContainer();
        assertThrows(IllegalAccessException.class, () -> FieldUtils.readDeclaredField(target, "value", false));
        assertEquals(11, FieldUtils.readDeclaredField(target, "value", true));
        assertThrows(IllegalAccessException.class, () -> FieldUtils.readDeclaredField(target, "value"));
    }

    @Test
    void testReadDeclaredStaticField() throws IllegalAccessException {
        assertThrows(IllegalAccessException.class, () -> FieldUtils.readDeclaredStaticField(PrivateContainer.class, "shared", false));
        assertEquals(7, FieldUtils.readDeclaredStaticField(PrivateContainer.class, "shared", true));
        assertThrows(IllegalAccessException.class, () -> FieldUtils.readDeclaredStaticField(PrivateContainer.class, "shared"));
    }

    @ParameterizedTest
    @MethodSource("targets")
    void testReadField(final PrivateContainer target) throws IllegalAccessException {
        assertThrows(IllegalAccessException.class, () -> FieldUtils.readField(target, "value", false));
        assertEquals(11, FieldUtils.readField(target, "value", true));
        assertThrows(IllegalAccessException.class, () -> FieldUtils.readField(target, "value"));
    }

    @ParameterizedTest
    @ValueSource(classes = { PrivateInterface.class, PublicInterface.class, PublicChild.class })
    void testReadInterfaceField(final Class<?> type) throws IllegalAccessException {
        final Field field = FieldUtils.getField(type, "CONSTANT", true);
        assertEquals(PrivateInterface.class, field.getDeclaringClass());
        assertEquals(13, FieldUtils.readStaticField(field));
        assertThrows(IllegalAccessException.class, () -> FieldUtils.readStaticField(type, "CONSTANT", false));
        assertEquals(13, FieldUtils.readStaticField(type, "CONSTANT", true));
        assertThrows(IllegalAccessException.class, () -> FieldUtils.readStaticField(type, "CONSTANT"));
    }

    @ParameterizedTest
    @ValueSource(classes = { PrivateContainer.class, PublicChild.class })
    void testReadStaticField(final Class<?> type) throws IllegalAccessException {
        assertThrows(IllegalAccessException.class, () -> FieldUtils.readStaticField(type, "shared", false));
        assertEquals(7, FieldUtils.readStaticField(type, "shared", true));
        assertThrows(IllegalAccessException.class, () -> FieldUtils.readStaticField(type, "shared"));
    }

    @Test
    void testStaticAccessRejectsInstanceField() {
        assertThrows(IllegalArgumentException.class, () -> FieldUtils.readDeclaredStaticField(PrivateContainer.class, "value", true));
        assertThrows(IllegalArgumentException.class, () -> FieldUtils.writeDeclaredStaticField(PrivateContainer.class, "value", 17, true));
        assertThrows(IllegalArgumentException.class, () -> FieldUtils.readStaticField(PublicChild.class, "value", true));
        assertThrows(IllegalArgumentException.class, () -> FieldUtils.writeStaticField(PublicChild.class, "value", 17, true));
    }

    @Test
    void testWriteDeclaredField() throws IllegalAccessException {
        final PrivateContainer target = new PrivateContainer();
        assertThrows(IllegalAccessException.class, () -> FieldUtils.writeDeclaredField(target, "value", 17, false));
        assertEquals(11, target.value);
        FieldUtils.writeDeclaredField(target, "value", 17, true);
        assertThrows(IllegalAccessException.class, () -> FieldUtils.writeDeclaredField(target, "value", 19));
        assertEquals(17, target.value);
    }

    @Test
    void testWriteDeclaredStaticField() throws IllegalAccessException {
        assertThrows(IllegalAccessException.class, () -> FieldUtils.writeDeclaredStaticField(PrivateContainer.class, "shared", 17, false));
        assertEquals(7, PrivateContainer.shared);
        FieldUtils.writeDeclaredStaticField(PrivateContainer.class, "shared", 17, true);
        assertThrows(IllegalAccessException.class, () -> FieldUtils.writeDeclaredStaticField(PrivateContainer.class, "shared", 19));
        assertEquals(17, PrivateContainer.shared);
    }

    @ParameterizedTest
    @MethodSource("targets")
    void testWriteField(final PrivateContainer target) throws IllegalAccessException {
        assertThrows(IllegalAccessException.class, () -> FieldUtils.writeField(target, "value", 17, false));
        assertEquals(11, target.value);
        FieldUtils.writeField(target, "value", 17, true);
        assertThrows(IllegalAccessException.class, () -> FieldUtils.writeField(target, "value", 19));
        assertEquals(17, target.value);
    }

    @ParameterizedTest
    @MethodSource("accessibleTargets")
    void testWriteFinalFieldOnAccessibleClass(final Object target) throws IllegalAccessException {
        assertEquals(23, FieldUtils.readField(target, "fixed", false));
        assertEquals(23, FieldUtils.readDeclaredField(target, "fixed", true));
        assertThrows(IllegalAccessException.class, () -> FieldUtils.writeField(target, "fixed", 17, true));
        assertThrows(IllegalAccessException.class, () -> FieldUtils.writeDeclaredField(target, "fixed", 17, true));
    }

    @Test
    void testWriteInterfaceConstant() {
        assertThrows(IllegalAccessException.class, () -> FieldUtils.writeStaticField(PublicChild.class, "CONSTANT", 17, true));
        assertThrows(IllegalAccessException.class, () -> FieldUtils.writeDeclaredStaticField(PrivateInterface.class, "CONSTANT", 17, true));
    }

    @ParameterizedTest
    @ValueSource(classes = { PrivateContainer.class, PublicChild.class })
    void testWriteStaticField(final Class<?> type) throws IllegalAccessException {
        assertThrows(IllegalAccessException.class, () -> FieldUtils.writeStaticField(type, "shared", 17, false));
        assertEquals(7, PrivateContainer.shared);
        FieldUtils.writeStaticField(type, "shared", 17, true);
        assertThrows(IllegalAccessException.class, () -> FieldUtils.writeStaticField(type, "shared", 19));
        assertEquals(17, PrivateContainer.shared);
    }
}
