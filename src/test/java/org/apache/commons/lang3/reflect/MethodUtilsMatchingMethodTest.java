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
package org.apache.commons.lang3.reflect;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.io.Serializable;
import java.lang.reflect.Method;
import java.util.stream.Stream;

import org.apache.commons.lang3.AbstractLangTest;
import org.apache.commons.lang3.reflect.testbed.Annotated;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.MethodSource;
import org.junit.jupiter.params.provider.ValueSource;

/**
 * Tests method declaration precedence and overload ambiguity in {@link MethodUtils#getMatchingMethod(Class, String, Class...)}.
 */
class MethodUtilsMatchingMethodTest extends AbstractLangTest {

    static class AmbiguousBase {
        public String choose(final CharSequence value) {
            return "CharSequence";
        }

        public String choose(final Number value) {
            return "Number";
        }
    }

    static class AmbiguousChild extends AmbiguousParent {
    }

    static class AmbiguousParent extends AmbiguousBase {
        @Override
        public String choose(final CharSequence value) {
            return "parent";
        }
    }

    static class BoxingOverloads {
        public void choose(final int first, final Integer second) {
        }

        public void choose(final Integer first, final int second) {
        }
    }

    static class BoxingTieBase {
        public String choose(final int first, final Number second) {
            return "boxing";
        }
    }

    static class BoxingTieChild extends BoxingTieBase {
        public String choose(final Number first, final long second) {
            return "no boxing";
        }
    }

    static class BoxingTieGrandchild extends BoxingTieChild {
    }

    static class BroadBase {
        public String choose(final Object value) {
            return "Object";
        }
    }

    static class BroadChild extends BroadParent {
    }

    static class BroadParent extends SpecificBase {
        public String choose(final Object value) {
            return "Object";
        }
    }

    static class CovariantBase {
        public Object convert(final Object value) {
            return value;
        }
    }

    static class CovariantChild extends CovariantParent {
    }

    static class CovariantParent extends CovariantBase {
        @Annotated
        @Override
        public String convert(final Object value) {
            return "converted";
        }
    }

    static class CrossedBase {
        public void choose(final CharSequence first, final Object second) {
        }
    }

    static class CrossedChild extends CrossedBase {
        public void choose(final Object first, final CharSequence second) {
        }
    }

    static class DefaultImplementation implements MatchContract {
    }

    interface ExtendedMatchContract extends MatchContract {
    }

    interface FirstContract {
        void method();
    }

    static class GenericBase<T> {
        public T convert(final T value) {
            return value;
        }
    }

    static class GenericChild extends GenericParent {
    }

    static class GenericParent extends GenericBase<String> {
        @Override
        public String convert(final String value) {
            return value;
        }
    }

    interface MatchContract {
        default String assignable(final Object value) {
            return "interface";
        }

        default String exact(final String value) {
            return "interface";
        }
    }

    static class MatchingBase implements ExtendedMatchContract {
        public static String hidden(final Object value) {
            return "base";
        }

        @Override
        public String assignable(final Object value) {
            return "base";
        }

        @Override
        public String exact(final String value) {
            return "base";
        }

        private String privateMethod(final Object value) {
            return "base";
        }
    }

    static class MatchingChild extends MatchingParent {
    }

    static class MatchingGrandchild extends MatchingChild {
    }

    static class MatchingParent extends MatchingBase {
        @Annotated
        public static String hidden(final Object value) {
            return "parent";
        }

        @Annotated
        @Override
        public String assignable(final Object value) {
            return "parent";
        }

        @Annotated
        @Override
        public String exact(final String value) {
            return "parent";
        }

        @Annotated
        private String privateMethod(final Object value) {
            return "parent";
        }
    }

    abstract static class MultipleContracts implements FirstContract, SecondContract {
    }

    static class NonBoxingTieBase {
        public String choose(final Number first, final long second) {
            return "no boxing";
        }
    }

    static class NonBoxingTieChild extends NonBoxingTieBase {
        public String choose(final int first, final Number second) {
            return "boxing";
        }
    }

    static class NonBoxingTieGrandchild extends NonBoxingTieChild {
    }

    static class PrimitiveBase {
        public String widen(final long value) {
            return "long";
        }
    }

    static class PrimitiveChild extends PrimitiveBase {
        public String widen(final int value) {
            return "int";
        }
    }

    static class RankedBase {
        public void distance(final Integer value) {
        }

        public void exact(final String value) {
        }
    }

    static class RankedChild extends RankedParent {
    }

    static class RankedParent extends RankedBase {
        public void distance(final Number value) {
        }

        public void exact(final Object value) {
        }
    }

    interface SecondContract {
        void method();
    }

    static class SpecificBase {
        public String choose(final CharSequence value) {
            return "CharSequence";
        }
    }

    static class SpecificChild extends SpecificParent {
    }

    static class SpecificParent extends BroadBase {
        public String choose(final CharSequence value) {
            return "CharSequence";
        }
    }

    static class SplitOverloadBase {
        public void choose(final CharSequence value) {
        }
    }

    static class SplitOverloadChild extends SplitOverloadParent {
    }

    static class SplitOverloadParent extends SplitOverloadBase {
        public void choose(final Serializable value) {
        }
    }

    static class ThreeOverloads {
        public void choose(final CharSequence value) {
        }

        public void choose(final Serializable value) {
        }

        public void choose(final String value) {
        }
    }

    static Stream<Arguments> covariantMatches() {
        return Stream.of(CovariantParent.class, CovariantChild.class)
                .flatMap(cls -> Stream.of(Object.class, String.class, null).map(type -> Arguments.of(cls, type)));
    }

    static Stream<Arguments> nearestOverrides() {
        return Stream.of(MatchingParent.class, MatchingChild.class, MatchingGrandchild.class)
                .flatMap(cls -> Stream.of("exact", "assignable").map(name -> Arguments.of(cls, name)));
    }

    static Stream<Object> nonBoxingTies() {
        return Stream.of(new BoxingTieChild(), new BoxingTieGrandchild(), new NonBoxingTieChild(), new NonBoxingTieGrandchild());
    }

    static Stream<Arguments> relatedOverloads() {
        return Stream.of(new BroadParent(), new BroadChild(), new SpecificParent(), new SpecificChild())
                .flatMap(object -> Stream.of("input", null).map(value -> Arguments.of(object, value)));
    }

    @ParameterizedTest
    @ValueSource(classes = { AmbiguousBase.class, AmbiguousParent.class, AmbiguousChild.class })
    void testAmbiguousInheritedOverloads(final Class<?> cls) {
        assertThrows(IllegalStateException.class, () -> MethodUtils.getMatchingMethod(cls, "choose", (Class<?>) null));
    }

    @Test
    void testAmbiguousInvocation() {
        assertThrows(IllegalStateException.class,
                () -> MethodUtils.invokeMethod(new AmbiguousChild(), true, "choose", new Object[] { null }));
    }

    @ParameterizedTest
    @ValueSource(classes = { int.class, Integer.class })
    void testBoxingDoesNotBreakTies(final Class<?> argumentType) {
        assertThrows(IllegalStateException.class, () -> MethodUtils.getMatchingMethod(BoxingOverloads.class, "choose", argumentType, argumentType));
    }

    @ParameterizedTest
    @MethodSource("covariantMatches")
    void testCovariantOverride(final Class<?> cls, final Class<?> argumentType) throws NoSuchMethodException {
        final Method actual = MethodUtils.getMatchingMethod(cls, "convert", argumentType);
        assertEquals(CovariantParent.class.getDeclaredMethod("convert", Object.class), actual);
        assertFalse(actual.isBridge());
        assertTrue(actual.isAnnotationPresent(Annotated.class));
    }

    @Test
    void testCovariantOverrideInvocation() throws ReflectiveOperationException {
        assertEquals("converted", MethodUtils.invokeMethod(new CovariantChild(), true, "convert", "input"));
    }

    @Test
    void testCrossedParameterTypesRemainAmbiguous() {
        assertThrows(IllegalStateException.class, () -> MethodUtils.getMatchingMethod(CrossedChild.class, "choose", String.class, String.class));
        assertThrows(IllegalStateException.class, () -> MethodUtils.getMatchingMethod(CrossedChild.class, "choose", null, null));
        assertThrows(IllegalStateException.class, () -> MethodUtils.invokeMethod(new CrossedChild(), true, "choose", "first", "second"));
    }

    @ParameterizedTest
    @ValueSource(strings = { "exact", "assignable" })
    void testDefaultMethod(final String methodName) throws ReflectiveOperationException {
        final Class<?> formalType = "exact".equals(methodName) ? String.class : Object.class;
        assertEquals(MatchContract.class.getDeclaredMethod(methodName, formalType),
                MethodUtils.getMatchingMethod(DefaultImplementation.class, methodName, String.class));
        assertEquals("interface", MethodUtils.invokeMethod(new DefaultImplementation(), true, methodName, "input"));
    }

    @Test
    void testErasedBridgeRemainsCallable() throws ReflectiveOperationException {
        final Method bridge = MethodUtils.getMatchingMethod(GenericChild.class, "convert", Object.class);
        assertEquals(GenericParent.class, bridge.getDeclaringClass());
        assertTrue(bridge.isBridge());
        assertEquals(bridge, MethodUtils.getMatchingMethod(GenericChild.class, "convert", CharSequence.class));
        assertEquals("input", MethodUtils.invokeMethod(new GenericChild(), true, "convert", new Object[] { "input" }, new Class<?>[] { Object.class }));
        assertEquals(GenericParent.class.getDeclaredMethod("convert", String.class),
                MethodUtils.getMatchingMethod(GenericChild.class, "convert", String.class));
    }

    @Test
    void testExactMatchBeforeNearestAssignableMatch() throws NoSuchMethodException {
        assertEquals(RankedBase.class.getDeclaredMethod("exact", String.class),
                MethodUtils.getMatchingMethod(RankedChild.class, "exact", String.class));
    }

    @Test
    void testGenericOverrideWithNullArgument() throws ReflectiveOperationException {
        assertEquals(GenericParent.class.getDeclaredMethod("convert", String.class),
                MethodUtils.getMatchingMethod(GenericChild.class, "convert", (Class<?>) null));
        assertNull(MethodUtils.invokeMethod(new GenericChild(), true, "convert", new Object[] { null }));
    }

    @Test
    void testInterfaceDeclarationOrder() throws NoSuchMethodException {
        assertEquals(SecondContract.class.getDeclaredMethod("method"), MethodUtils.getMatchingMethod(MultipleContracts.class, "method"));
    }

    @Test
    void testLowerDistanceBeforeNearestDeclaration() throws NoSuchMethodException {
        assertEquals(RankedBase.class.getDeclaredMethod("distance", Integer.class),
                MethodUtils.getMatchingMethod(RankedChild.class, "distance", int.class));
    }

    @ParameterizedTest
    @ValueSource(strings = { "hidden", "privateMethod" })
    void testNearestHiddenDeclaration(final String methodName) throws ReflectiveOperationException {
        final Method actual = MethodUtils.getMatchingMethod(MatchingChild.class, methodName, String.class);
        assertEquals(MatchingParent.class.getDeclaredMethod(methodName, Object.class), actual);
        assertTrue(actual.isAnnotationPresent(Annotated.class));
        assertEquals("parent", MethodUtils.invokeMethod(new MatchingChild(), true, methodName, "input"));
    }

    @ParameterizedTest
    @MethodSource("nearestOverrides")
    void testNearestOverride(final Class<?> cls, final String methodName) throws NoSuchMethodException {
        final Class<?> formalType = "exact".equals(methodName) ? String.class : Object.class;
        final Method actual = MethodUtils.getMatchingMethod(cls, methodName, String.class);
        assertEquals(MatchingParent.class.getDeclaredMethod(methodName, formalType), actual);
        assertTrue(actual.isAnnotationPresent(Annotated.class));
    }

    @ParameterizedTest
    @ValueSource(strings = { "exact", "assignable" })
    void testNearestOverrideWithNullArgument(final String methodName) throws ReflectiveOperationException {
        final Class<?> formalType = "exact".equals(methodName) ? String.class : Object.class;
        assertEquals(MatchingParent.class.getDeclaredMethod(methodName, formalType),
                MethodUtils.getMatchingMethod(MatchingChild.class, methodName, (Class<?>) null));
        assertEquals("parent", MethodUtils.invokeMethod(new MatchingChild(), true, methodName, new Object[] { null }));
    }

    @ParameterizedTest
    @MethodSource("nonBoxingTies")
    void testNonBoxingMatchBreaksTies(final Object object) throws ReflectiveOperationException {
        final Class<?> declaringClass = object instanceof NonBoxingTieBase ? NonBoxingTieBase.class : BoxingTieChild.class;
        assertEquals(declaringClass.getDeclaredMethod("choose", Number.class, long.class),
                MethodUtils.getMatchingMethod(object.getClass(), "choose", Integer.class, int.class));
        assertEquals("no boxing", MethodUtils.invokeMethod(object, true, "choose", new Object[] { 1, 1 }, new Class<?>[] { Integer.class, int.class }));
    }

    @Test
    void testPrimitiveWideningBreaksTies() throws ReflectiveOperationException {
        assertEquals(PrimitiveChild.class.getDeclaredMethod("widen", int.class),
                MethodUtils.getMatchingMethod(PrimitiveChild.class, "widen", short.class));
        assertEquals("int", MethodUtils.invokeMethod(new PrimitiveChild(), true, "widen", (short) 1));
    }

    @ParameterizedTest
    @MethodSource("relatedOverloads")
    void testRelatedOverloadsChooseMostSpecific(final Object object, final String value) throws ReflectiveOperationException {
        final Class<?> declaringClass = object instanceof SpecificBase ? SpecificBase.class : SpecificParent.class;
        assertEquals(declaringClass.getDeclaredMethod("choose", CharSequence.class),
                MethodUtils.getMatchingMethod(object.getClass(), "choose", value != null ? String.class : null));
        assertEquals("CharSequence", MethodUtils.invokeMethod(object, true, "choose", new Object[] { value }));
    }

    @Test
    void testSignatureMoreSpecificThanAllOtherCandidates() throws NoSuchMethodException {
        assertEquals(ThreeOverloads.class.getDeclaredMethod("choose", String.class),
                MethodUtils.getMatchingMethod(ThreeOverloads.class, "choose", (Class<?>) null));
    }

    @Test
    void testSplitOverloadsRemainAmbiguous() {
        assertThrows(IllegalStateException.class, () -> MethodUtils.getMatchingMethod(SplitOverloadChild.class, "choose", String.class));
        assertThrows(IllegalStateException.class, () -> MethodUtils.getMatchingMethod(SplitOverloadChild.class, "choose", (Class<?>) null));
        assertThrows(IllegalStateException.class, () -> MethodUtils.invokeMethod(new SplitOverloadChild(), true, "choose", "input"));
    }
}
