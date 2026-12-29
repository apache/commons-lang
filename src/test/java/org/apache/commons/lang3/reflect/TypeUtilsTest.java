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

import static org.apache.commons.lang3.LangAssertions.assertIllegalArgumentException;
import static org.apache.commons.lang3.LangAssertions.assertNullPointerException;
import static org.junit.jupiter.api.Assertions.assertArrayEquals;
import static org.junit.jupiter.api.Assertions.assertDoesNotThrow;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertInstanceOf;
import static org.junit.jupiter.api.Assertions.assertNotEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNotSame;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;
import static org.junit.jupiter.api.Assertions.assertThrowsExactly;
import static org.junit.jupiter.api.Assertions.assertTrue;

import java.awt.Insets;
import java.io.ByteArrayOutputStream;
import java.io.File;
import java.io.IOException;
import java.io.InputStream;
import java.io.Serializable;
import java.lang.invoke.MethodHandles;
import java.lang.reflect.Array;
import java.lang.reflect.Constructor;
import java.lang.reflect.Field;
import java.lang.reflect.GenericArrayType;
import java.lang.reflect.MalformedParameterizedTypeException;
import java.lang.reflect.Method;
import java.lang.reflect.ParameterizedType;
import java.lang.reflect.Proxy;
import java.lang.reflect.Type;
import java.lang.reflect.TypeVariable;
import java.lang.reflect.WildcardType;
import java.net.URI;
import java.net.URL;
import java.net.URLClassLoader;
import java.nio.charset.StandardCharsets;
import java.nio.file.Files;
import java.nio.file.Path;
import java.nio.file.Paths;
import java.security.Permission;
import java.security.ProtectionDomain;
import java.util.ArrayList;
import java.util.Arrays;
import java.util.Collection;
import java.util.Collections;
import java.util.Comparator;
import java.util.HashMap;
import java.util.HashSet;
import java.util.Iterator;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Properties;
import java.util.Set;
import java.util.SortedMap;
import java.util.TreeMap;
import java.util.TreeSet;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.atomic.AtomicBoolean;
import java.util.concurrent.atomic.AtomicInteger;
import java.util.function.BiConsumer;
import java.util.function.BiFunction;
import java.util.function.IntSupplier;
import java.util.function.Supplier;
import java.util.jar.Attributes;
import java.util.jar.JarEntry;
import java.util.jar.JarOutputStream;
import java.util.jar.Manifest;
import java.util.stream.Stream;

import javax.tools.JavaCompiler;
import javax.tools.ToolProvider;

import org.apache.commons.lang3.AbstractLangTest;
import org.apache.commons.lang3.ArrayUtils;
import org.apache.commons.lang3.ClassUtils;
import org.apache.commons.lang3.SystemUtils;
import org.apache.commons.lang3.reflect.testbed.Foo;
import org.apache.commons.lang3.reflect.testbed.GenericParent;
import org.apache.commons.lang3.reflect.testbed.GenericTypeHolder;
import org.apache.commons.lang3.reflect.testbed.StringParameterizedChild;
import org.junit.jupiter.api.Disabled;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.api.TestInfo;
import org.junit.jupiter.api.condition.EnabledForJreRange;
import org.junit.jupiter.api.condition.JRE;
import org.junit.jupiter.api.io.TempDir;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.CsvSource;
import org.junit.jupiter.params.provider.MethodSource;
import org.junit.jupiter.params.provider.ValueSource;
import org.objectweb.asm.ClassWriter;
import org.objectweb.asm.Opcodes;

/**
 * Test fixture for https://issues.apache.org/jira/browse/LANG-1524
 *
 * @param <T> Test fixture type, unused type parameter for test.
 */
class AAAAClass<T extends AAAAClass.BBBBClass.CCCClass> {
    public static class BBBBClass {
        public static class CCCClass {
            // empty
        }
    }
}

final class AAAClass extends AAClass<String> {
    public class BBBClass extends BBClass<String> {
        // empty
    }
}

/**
 * Test fixture.
 *
 * @param <T> Test fixture type, unused type parameter for test.
 */
class AAClass<T> {

    /**
     * Test fixture.
     *
     * @param <S> Test fixture type, unused type parameter for test.
     */
    public class BBClass<S> {
        // empty
    }
}

@SuppressWarnings("rawtypes")
//raw types, where used, are used purposely
final class AClass extends AAClass<String>.BBClass<Number> {

    @SuppressWarnings("unused") // Unused type parameter for test
    public interface AInterface<T> {
        // empty
    }

    @SuppressWarnings("unused") // Unused type parameter for test
    public class BClass<T> {
        // empty
    }

    @SuppressWarnings("unused") // Unused type parameter for test
    public class CClass<T> extends BClass {
        // empty
    }

    @SuppressWarnings("unused") // Unused type parameter for test
    public class DClass<T> extends CClass<T> {
        // empty
    }

    @SuppressWarnings("unused") // Unused type parameter for test
    public class EClass<T> extends DClass {
        // empty
    }

    public class FClass extends EClass<String> {
        // empty
    }

    public class GClass<T extends BClass<? extends T> & AInterface<AInterface<? super T>>> {
        // empty
    }

    public BClass<Number> bClass;

    public CClass<? extends String> cClass;

    public DClass<String> dClass;

    public EClass<String> eClass;

    public FClass fClass;

    public GClass gClass;

    AClass(final AAClass<String> enclosingInstance) {
        enclosingInstance.super();
    }
}
class DependentBounds<T extends Number, S extends T> {
    // empty
}

/**
 * Declares two independent argument positions for testing simultaneous substitution.
 *
 * @param <A> The first argument.
 * @param <B> The second argument.
 * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
 */
class DirectPair<A, B> {

    /**
     * Declares bounds that accept {@code DirectPair<B, A>} after substituting {@code B} for {@code F}.
     *
     * @param <F> The variable exchanged with the enclosing declaration's {@code B}.
     * @param <P> A pair whose second argument is the enclosing declaration's {@code A}.
     * @param <Q> A pair with an unrestricted second argument.
     * @see TypeUtilsTest#testTypesSatisfyVariablesDirectPairReversedArguments(boolean)
     */
    class ReversedBounds<F, P extends DirectPair<F, A>, Q extends DirectPair<F, ?>> {
    }
}

/**
 * Supplies both map arguments from its second type parameter.
 *
 * @param <A> An independent parameter that does not occur in the map supertype.
 * @param <B> The map key and value type.
 * @see Map
 * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
 */
class DuplicatedMapArguments<A, B> extends HashMap<B, B> implements Map<B, B> {
    private static final long serialVersionUID = 1L;
}

/**
 * Passes both arguments unchanged to its pair superclass.
 *
 * @param <A> The first argument.
 * @param <B> The second argument.
 * @see DirectPair
 */
class InheritedPair<A, B> extends DirectPair<A, B> {
}

class InterfaceBound<T extends List<String>> {
    // empty
}

class MultiBoundClass<U extends Number & Comparable<? super U>> {
    // empty
}

class MyClass<U extends MySuperClass<? super U>> {
    // empty
}

class MySuperClass<T> {
    // empty
}

class ParameterizedOwner<T> {
    class NonGenericInner {
        // empty
    }

    public NonGenericInner getInner() {
        return null;
    }
}

@SuppressWarnings("rawtypes")
abstract class Test1<G> {
    public abstract Object m0();
    public abstract String[] m1();
    public abstract <K, V> Map<? extends K, V[]> m10();
    public abstract <K, V> Map<? extends K, List<V[]>> m11();
    public abstract List m12();
    public abstract Map m13();
    public abstract Properties m14();
    public abstract G m15();
    public abstract List<G> m16();
    public abstract Enum m17();
    public abstract <E> E[] m2();
    public abstract <E> List<? extends E> m3();
    public abstract <E extends Enum<E>> List<? extends Enum<E>> m4();
    public abstract List<? extends Enum<?>> m5();
    public abstract List<? super Enum<?>> m6();
    public abstract List<?> m7();
    public abstract Map<? extends Enum<?>, ? super Enum<?>> m8();
    public abstract <K, V> Map<? extends K, ? super V[]> m9();
}

class TwoParams<T extends TwoParams<T, U>, U> {
    // empty
}

/**
 * Declares bounds that refer to an independently loaded list type.
 *
 * @param <E> A list of integers.
 */
interface VersionedBox<E extends VersionedList<Integer>> {

    /**
     * Declares the wildcard bound to check against {@code VersionedBox<? extends List>}.
     *
     * @param <T> A box containing a list of numbers.
     */
    <T extends VersionedBox<? extends List<? extends Number>>> void check();

    /**
     * Declares a wildcard whose upper bound can be left unresolved when comparing the type to itself.
     *
     * @param <T> A list of integer lists.
     */
    <T extends List<? extends VersionedList<Integer>>> void checkSelf();

    /**
     * Declares a lazy lower bound alongside a type variable.
     *
     * @param <F> The map value type.
     * @param <N> The map to check against its own bound.
     */
    <F, N extends Map<? super VersionedList<Integer>, F>> void checkSelfLower();

    /**
     * Declares a lazy upper bound alongside a type variable.
     *
     * @param <F> The map key type.
     * @param <N> The map to check against its own bound.
     */
    <F, N extends Map<F, ? extends VersionedList<Integer>>> void checkSelfUpper();
}

/**
 * Supplies the generic bound used when compiling {@link VersionedBox}.
 *
 * @param <E> The element type.
 */
interface VersionedList<E> extends List<E> {
}

/**
 * Declares a pair with a separately loadable bound on its first parameter.
 *
 * @param <X> A list of integers.
 * @param <Y> An unbounded type.
 */
interface VersionedPair<X extends VersionedList<Integer>, Y> {

    /**
     * Uses the same upper bound for both wildcards in the pair.
     *
     * @param <T> The list type used in both wildcards.
     * @param <V> A list whose element type is a supertype of the pair.
     */
    @SuppressWarnings("rawtypes")
    <T extends List, V extends List<? super VersionedPair<? extends T, ? extends T>>> void check();
}

/**
 * Tests {@link TypeUtils}.
 *
 * @param <B> Type for test fixtures.
 */
@SuppressWarnings({ "unused", "rawtypes" })
// raw types, where used, are used purposely
class TypeUtilsTest<B> extends AbstractLangTest {

    public interface And<K, V> extends This<Number, Number> {
        // empty
    }

    /**
     * Declares a wildcard lower bound with a type variable as the array component.
     *
     * @param <K> The array component type.
     * @param <A> A list whose element type is a supertype of {@code K[]}.
     */
    private static class ArrayLowerBound<K, A extends List<? super K[]>> {
    }

    private static class ArrayValues<T> extends ArrayList<T[]> {
        private static final long serialVersionUID = 1L;
    }

    private static class Bound<T extends List<? extends Comparable<?>>> {
    }

    /**
     * Uses a bounded type variable as the component type of the list elements.
     *
     * @param <E> The array component type, bounded by {@link Number}.
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.4">JLS 4.4, Type Variables</a>
     */
    private interface BoundedArrayValues<E extends Number> extends List<E[]> {
    }

    /**
     * Retains the upper bound {@link Number} when capturing the wildcard in {@code BoundedExtendsLists<?>}.
     *
     * @param <E> The upper bound of the inner wildcard.
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.10">JLS 5.1.10, Capture Conversion</a>
     */
    private interface BoundedExtendsLists<E extends Number> extends List<List<? extends E>> {
    }

    /**
     * Inherits {@link Fixed.Child} from a non-generic superclass even when {@code Bridge} is raw.
     *
     * @param <T> A type parameter independent of {@code Fixed}.
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.8">JLS 4.8, Raw Types</a>
     */
    private static class Bridge<T> extends Fixed {
    }

    /**
     * Declares valid list arguments for a chain of type variable assignments.
     *
     * @param <F> The required element type.
     * @param <G> The argument for {@code F}.
     * @param <H> The argument for both {@code G} and {@code H}.
     * @param <P> The list type to check.
     */
    private static class ChainedListBound<F, G, H, P extends List<F>> {
        ChainedListBound<G, H, H, List<G>> direct;
        ChainedListBound<G, H, H, ArrayList<G>> inherited;
    }

    /**
     * Declares a wildcard lower bound for testing chained type variable assignments.
     */
    private static class ChainedLowerBound<T, U, V extends List<? super T>> {
    }

    /**
     * Declares a wildcard upper bound for testing chained type variable assignments.
     */
    private static class ChainedUpperBound<T, U, V extends List<? extends T>> {
    }

    private static class ClassWildcardTypes<T extends List, U, V extends List<String>, W extends U> {
        Class<ArrayValues<String>> arrayValues;
        Class<ArrayValues<U>> variableArrayValues;
        Class<? extends List<String[]>> extendsStringArrays;
        Class<? extends List<U[]>> extendsVariableArrays;
        Class<ArrayList<? extends U>> upperVariableValues;
        Class<ArrayList<? super U>> lowerVariableValues;
        Class<? extends List<? extends U>> extendsUpperVariableValues;
        Class<? extends List<? super U>> extendsLowerVariableValues;
        Class<List<String>> strings;
        Class<List> rawList;
        Class<ArrayList<String>> stringArrayList;
        Class<? extends List> extendsRawList;
        Class<? extends List<String>> extendsStrings;
        Class<? extends List<?>> extendsUnknownList;
        Class<? super List> superRawList;
        Class<? super List<String>> superStrings;
        Class<T> rawBound;
        Class<? extends T> extendsRawBound;
        Class<V> parameterizedBound;
        Class<RawTestImpl> rawSubclass;
        Class<ParameterizedRawTestImpl<String>> parameterizedRawSubclass;
        Class<RawNumberTestImpl> rawAncestor;
        Class<NumberTestImpl> fixedSubclass;
        Class<GenericNumberOwner.Member> rawMember;
        Class<GenericNumberOwner.StaticMember> staticMember;
        Class<GenericNumberOwner<String>.Member> parameterizedMember;
        Class<TestImpl<Number>> parameterizedSubclass;
        Class<TestImpl<U>> variableSubclass;
        Class<? extends TestIF<?>> extendsUnknownInterface;
        Class<? extends TestIF<Number>> extendsNumberInterface;
        Class<? extends TestIF<U>> extendsVariableInterface;
        Class<List[]> rawArray;
        Class<List<String>[]> parameterizedArray;
        Class<? extends List[]> extendsRawArray;
        Class<? extends List<String>[]> extendsParameterizedArray;
        Class<? super List[]> superRawArray;
        Class<? super List<String>[]> superParameterizedArray;
        Class<List<? extends List>> nestedRaw;
        Class<List<? extends List<String>>> nestedParameterized;
        Class<? extends List<? extends List<String>>> extendsNestedParameterized;
        Class<? super List<? extends List>> superNestedRaw;
        Class<? super List<? extends List<String>>> superNestedParameterized;
        Class<U> unboundedVariable;
        Class<? extends U> extendsUnboundedVariable;
        Class<? super U> superUnboundedVariable;
        Class<W> dependentVariable;
        Class<? extends W> extendsDependentVariable;
        Class<? super W> superDependentVariable;
    }

    public static class ClassWithSuperClassWithGenericType extends ArrayList<Object> {
        private static final long serialVersionUID = 1L;

        public static <U> Iterable<U> methodWithGenericReturnType() {
            return null;
        }
    }

    /**
     * A custom {@link ParameterizedType} with a structural {@code hashCode()}, whose owner and type arguments can be set after construction so that tests can
     * create cycles.
     */
    private static final class CyclicParameterizedType implements ParameterizedType {

        private final Class<?> rawType;
        private Type[] typeArguments;
        private Type ownerType;

        CyclicParameterizedType(final Class<?> rawType, final Type... typeArguments) {
            this.rawType = rawType;
            this.typeArguments = typeArguments;
        }

        @Override
        public boolean equals(final Object obj) {
            return this == obj;
        }

        @Override
        public Type[] getActualTypeArguments() {
            return typeArguments.clone();
        }

        @Override
        public Type getOwnerType() {
            return ownerType;
        }

        @Override
        public Type getRawType() {
            return rawType;
        }

        @Override
        public int hashCode() {
            // Structural like the JDK implementation: it follows the owner, so a cycle would overflow the stack.
            return Objects.hash(rawType, Arrays.hashCode(typeArguments), ownerType);
        }

        void setOwnerType(final Type ownerType) {
            this.ownerType = ownerType;
        }

        void setTypeArguments(final Type... typeArguments) {
            this.typeArguments = typeArguments;
        }

        @Override
        public String toString() {
            return "CyclicParameterizedType<" + rawType.getName() + ">";
        }
    }

    /**
     * Checks cyclic generic superclass signatures in a child JVM so a loop cannot stall the test suite.
     *
     * @see #testTypesSatisfyVariablesCyclicSuperclassSignature(String, boolean, Path)
     */
    public static final class CyclicSuperclass {

        /**
         * Verifies the cycle and checks the inherited member without requiring JUnit in the child JVM.
         *
         * @param args The generated classes' directory URI, whether the wildcard has an upper bound, and the class names through the first repeated class.
         * @throws ClassNotFoundException If a generated class cannot be loaded.
         * @throws IOException If converting the directory URI to a URL or closing the class loader fails.
         * @see Class#getGenericSuperclass()
         * @see TypeUtilsTest#satisfiesInheritedOwner(Type, boolean)
         * @see URLClassLoader#URLClassLoader(URL[], ClassLoader)
         */
        public static void main(final String[] args) throws ClassNotFoundException, IOException {
            final URL directory = URI.create(args[0]).toURL();
            // Share only LoaderParent with the test class loader so unrelated classes cannot shadow the generated classes.
            try (URLClassLoader loader = new URLClassLoader(new URL[] { directory }, null) {
                @Override
                protected Class<?> findClass(final String name) throws ClassNotFoundException {
                    return name.equals(LoaderParent.class.getName()) ? LoaderParent.class : super.findClass(name);
                }
            }) {
                final Class<?> first = loader.loadClass(args[2]);
                Class<?> current = first;
                for (int i = 3; i < args.length; i++) {
                    final Class<?> next = loader.loadClass(args[i]);
                    if (current.getGenericSuperclass() != next) {
                        throw new AssertionError("Expected " + next + " as the generic superclass of " + current);
                    }
                    current = next;
                }
                if (!satisfiesInheritedOwner(first, Boolean.parseBoolean(args[1]))) {
                    throw new AssertionError("Expected the unresolved owner to be treated as raw");
                }
            }
            writeSuccessMarker(args);
        }
    }

    /**
     * Declares array lower bounds with additional constraints on another argument, an owner, or the component type.
     *
     * @param <T> The array component in the map and member bounds.
     * @param <M> A map with the same lower bound on both arguments.
     * @param <I> A member with the same lower bound on its owner and member arguments.
     * @param <S> A component type requiring a list of strings.
     * @param <A> A list whose element type is a supertype of {@code S[]}.
     */
    private static class DependentArrayBounds<T extends List, M extends Map<? super T[], ? super T[]>, I extends Outer<? super T[]>.InnerU<? super T[]>,
            S extends List<String>, A extends List<? super S[]>> {
    }

    /**
     * Declares lower bounds that depend on a type variable whose declared bound is raw.
     *
     * @param <T> The list type used in both lower bounds.
     * @param <A> A list whose element type is a supertype of {@code T[]}.
     * @param <N> A list whose element type is a supertype of {@code List<? extends T>}.
     */
    private static class DependentListBounds<T extends List, A extends List<? super T[]>, N extends List<? super List<? extends T>>> {

        /**
         * Declares a variable whose bound is the original {@code T}.
         *
         * @param <U> A subtype of {@code T}.
         * @see TypeVariable#getBounds()
         */
        <U extends T> void subtype() {
        }
    }

    /**
     * Declares array lower bounds involving raw types with non-generic supertypes or members.
     *
     * @param <T> The raw list type.
     * @param <I> The raw member type.
     * @param <A> A list whose element type is a supertype of {@code T[]}.
     * @param <B> A list whose element type is a supertype of {@code I[]}.
     */
    private static class DependentRawBounds<T extends ArrayList, I extends Outer.Inner, A extends List<? super T[]>, B extends List<? super I[]>> {
    }

    /**
     * Declares pair bounds with independent and repeated arguments.
     *
     * @param <F> The first substitution variable.
     * @param <G> The second substitution variable.
     * @param <P> A pair with independent arguments.
     * @param <Q> A pair with repeated arguments.
     * @see DirectPair
     */
    private static class DirectPairBounds<F, G, P extends DirectPair<F, G>, Q extends DirectPair<F, F>> {
    }

    /**
     * Checks nested lower bounds by collecting a field's type arguments and validating the resulting assignments in a child JVM.
     *
     * <p>
     * The fields exchange {@code A} and {@code B}. Collection can resolve the second argument through the first, leaving
     * {@code A = B} and {@code B = B}. The tests check the combined result without requiring a cycle in the collected map.
     * </p>
     *
     * @param <A> The variable replaced by {@code B} in the declared bound.
     * @param <B> The variable exchanged with {@code A}.
     * @param <C> An independent variable used in the mismatched arguments.
     * @param <P> The list subject to both lower bounds.
     * @see TypeUtilsTest#testTypesSatisfyVariablesDoubleLowerBound(String, Path)
     * @see TypeUtilsTest#testTypesSatisfyVariablesMixedLowerBound(String, Path)
     * @see TypeUtils#getTypeArguments(ParameterizedType)
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     */
    public static final class DoubleLowerBound<A, B, C, P extends List<? super List<? super Class<A>>>> {

        /**
         * Supplies the required element directly.
         */
        DoubleLowerBound<B, A, A, List<List<? super Class<B>>>> direct;

        /**
         * Replaces the inner class argument in {@link #direct}.
         */
        List<List<? super Class<C>>> directMismatch;

        /**
         * Supplies the required element through a lower-bounded wildcard.
         */
        DoubleLowerBound<B, A, A, List<? super List<? super Class<B>>>> directWildcard;

        /**
         * Replaces the inner class argument in {@link #directWildcard}.
         */
        List<? super List<? super Class<C>>> directWildcardMismatch;

        /**
         * Inherits the required element through {@link ArrayList}.
         */
        DoubleLowerBound<B, A, A, ArrayList<List<? super Class<B>>>> inherited;

        /**
         * Replaces the inner class argument in {@link #inherited}.
         */
        ArrayList<List<? super Class<C>>> inheritedMismatch;

        /**
         * Inherits the lower-bounded wildcard through {@link ArrayList}.
         */
        DoubleLowerBound<B, A, A, ArrayList<? super List<? super Class<B>>>> inheritedWildcard;

        /**
         * Replaces the inner class argument in {@link #inheritedWildcard}.
         */
        ArrayList<? super List<? super Class<C>>> inheritedWildcardMismatch;

        /**
         * Validates the assignments collected from a compiler-accepted field, then replaces only the assignment for {@code P}.
         *
         * @param args The declaration and field names for the valid parameterization.
         * @throws ReflectiveOperationException If the declaration or either field is missing.
         * @see MixedLowerBound
         * @see TypeUtilsTest#assertValidFieldArguments(Class, String)
         * @see TypeUtils#getTypeArguments(ParameterizedType)
         * @see TypeUtils#typesSatisfyVariables(Map)
         * @see TypeUtilsTest#writeSuccessMarker(String[])
         */
        public static void main(final String[] args) throws ReflectiveOperationException {
            final Class<?> declaration = Class.forName(args[0]);
            final Map<TypeVariable<?>, Type> assignments = assertValidFieldArguments(declaration, args[1]);
            final Type mismatch = declaration.getDeclaredField(args[1] + "Mismatch").getGenericType();
            assignments.put(declaration.getTypeParameters()[3], mismatch);
            if (TypeUtils.typesSatisfyVariables(assignments)) {
                throw new AssertionError("Accepted " + mismatch);
            }
            writeSuccessMarker(args);
        }
    }

    /**
     * Inherits a list whose elements contain an upper wildcard bound.
     *
     * @param <E> The upper bound.
     */
    private static class ExtendsLists<E> extends ArrayList<List<? extends E>> {
        private static final long serialVersionUID = 1L;
    }

    /**
     * Passes its type parameter unchanged to {@link ExtendsLists}.
     *
     * @param <E> The inherited upper bound.
     */
    private static class ExtendsListsChild<E> extends ExtendsLists<E> {
        private static final long serialVersionUID = 1L;
    }

    /** Declares a member whose superclass is independent of the type arguments of any subclass of {@code Fixed}. */
    private static class Fixed {

        /** Inherits {@code Outer<String>.Inner}. */
        class Child extends Outer<String> {
        }
    }

    /**
     * Fixes the inner wildcard's upper bound at {@link Integer}.
     *
     * @param <E> A type parameter independent of the list element type.
     */
    private interface FixedExtendsLists<E> extends List<List<? extends Integer>> {
    }

    /**
     * Passes {@code List<? extends E>} to {@link FixedExtendsLists}, which fixes the element type at {@code List<? extends Integer>}.
     *
     * @param <E> The upper bound used only in the intermediate type argument.
     */
    private interface FixedExtendsListsChild<E> extends FixedExtendsLists<List<? extends E>> {
    }

    /**
     * Inherits a fixed list element type independent of its type argument.
     *
     * @param <E> The independent type parameter.
     */
    private interface FixedLists<E> extends List<List<String>> {
    }

    /**
     * Fixes the list element type at {@link String} regardless of its type argument.
     *
     * @param <E> A type parameter independent of the list element type.
     */
    private interface FixedStringList<E> extends List<String> {
    }

    /**
     * Passes {@code E[]} to {@link FixedStringList}, which inherits {@code List<String>}.
     *
     * @param <E> The component type of the intermediate array argument.
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     */
    private interface FixedStringListChild<E> extends FixedStringList<E[]> {
    }

    /**
     * Fixes the inner wildcard's lower bound at {@link Number}.
     *
     * @param <E> A type parameter independent of the list element type.
     */
    private interface FixedSuperLists<E> extends List<List<? super Number>> {
    }

    /**
     * Passes {@code List<? super E>} to {@link FixedSuperLists}, which fixes the element type at {@code List<? super Number>}.
     *
     * @param <E> The lower bound used only in the intermediate type argument.
     */
    private interface FixedSuperListsChild<E> extends FixedSuperLists<List<? super E>> {
    }

    /**
     * Loads test fixtures without delegating to the application class loader.
     */
    private static class FixtureClassLoader extends ClassLoader {

        /**
         * Creates a loader with only the bootstrap classes available by default.
         */
        FixtureClassLoader() {
            super(null);
        }

        /**
         * Defines a fixture from its class file.
         *
         * @param bytes The class file bytes.
         * @return The isolated class.
         */
        Class<?> define(final byte[] bytes) {
            return defineClass(null, bytes, 0, bytes.length);
        }
    }

    private static class GenericNumberOwner<T> {
        class Member implements TestIF<Number> {
        }

        static class StaticMember implements TestIF<Number> {
        }
    }

    /**
     * Inherits {@code Outer<T>.Inner} through a parameterized superclass.
     *
     * @param <T> The type argument of {@code Outer}.
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.2">JLS 4.5.2, Members and Constructors of Parameterized Types</a>
     */
    private static class GenericOuterChild<T> extends Outer<T> {
    }

    /**
     * Inherits raw {@code Outer.Inner} through an intermediate subclass.
     *
     * @param <T> A type parameter independent of {@code Outer}.
     */
    private static class GenericRawOuterChild<T> extends RawOuterChild {
    }

    private static class HashCodeTypes<T> {
        T[] array;
        List<T[]> arrayArgument;
        Map.Entry<String, Integer> entry;
        List<String> list;
        List<String>[] listArray;
        Map<String, Integer> map;
        Outer<String>.InnerU<Integer> member;
        Map<String, List<Integer>> nested;
        T[][] nestedArray;
        List<String>[][] nestedListArray;
        ParameterizedOwner<String>.NonGenericInner nonGenericMember;
        List<? extends T[]> upperBoundedArrayArgument;
        List<? extends Number> upperBoundedList;
        List<T> variableList;
        List<? super T[]> wildcardArrayArgument;
        List<?> wildcardList;
    }

    /**
     * Declares a lower bound whose superclass introduces an array dimension.
     *
     * @param <K> The component type of the arrays in {@link ArrayValues}.
     * @param <V> A list whose element type is a supertype of {@code ArrayValues<K>}.
     */
    private static class InheritedArrayLowerBound<K, V extends List<? super ArrayValues<K>>> {
    }

    /**
     * Declares source and target types for assignment checks against {@code javac}.
     *
     * @param <N> A bounded component type.
     * @param <T> An unbounded component type.
     */
    private static class JavacAssignabilityTypes<N extends Number, T> {
        Cloneable cloneable;
        Comparable<String>[] comparableArray;
        List<? extends List<? extends Number>> extendsNumberLists;
        List<? extends List> extendsRawLists;
        List<? extends List<String>> extendsStringLists;
        N numberVariable;
        N[] numberVariableArray;
        Object object;
        Object[] objectArray;
        ArrayList rawArrayList;
        List<ArrayList> rawArrayLists;
        List rawList;
        List[] rawListArray;
        List<List> rawLists;
        Serializable serializable;
        List<String>[] stringListArray;
        List<List<String>> stringLists;
        List<String> strings;
        List<?>[] unknownListArray;
        T variable;
        T[] variableArray;
    }

    static class LexOrdering<T> extends MyOrdering<Iterable<T>> implements Serializable {
        private static final long serialVersionUID = 1L;
    }

    /**
     * Declares independent type variables with raw list bounds for checking simultaneous substitution.
     *
     * @param <T> The first type variable.
     * @param <U> The second type variable.
     */
    private static class ListVariableBounds<T extends List, U extends List> {
    }

    /**
     * Shares a superclass across loaders so overriding {@link #accept(LoaderToken)} constrains the identity of {@link LoaderToken}.
     *
     * @param <T> The type argument of the inherited owner.
     * @see <a href="https://docs.oracle.com/javase/specs/jvms/se8/html/jvms-5.html#jvms-5.4.2">JVMS 5.4.2, Preparation</a>
     */
    public abstract static class LoaderParent<T> extends Outer<T> {

        /**
         * Supplies the parameter type shared by both loaders.
         *
         * @param token The shared token.
         */
        public abstract void accept(LoaderToken token);
    }

    /** Resolving this class's generic superclass requires loading {@link LoaderToken}. */
    private static class LoaderPlugin extends LoaderParent<LoaderToken> {
        @Override
        public void accept(final LoaderToken token) {
            // Only the overriding signature matters.
        }
    }

    /** The class whose identity both loaders must share. */
    private static class LoaderToken {
        /** Resolving the declaring class of this member requires loading {@link LoaderToken}. */
        abstract class Child extends LoaderParent<String> {
        }
    }

    /**
     * Declares a wildcard lower bound that depends on another type parameter.
     */
    private static class LowerBound<K, V extends List<? super List<K>>> {
    }

    /**
     * Declares a map bound with an array of {@code T} as the key and {@code T} as the value.
     */
    private static class MapArrayKeyBound<T, V extends Map<T[], T>> {
    }

    /**
     * Declares a map bound with a list of {@code T} as the key and {@code T} as the value.
     */
    private static class MapListKeyBound<T, V extends Map<List<T>, T>> {
    }

    /**
     * Declares lower bounds with repeated and inherited type arguments.
     *
     * @param <T> The list type used in the nested wildcards.
     * @param <M> A list whose element type is a supertype of the map.
     * @param <F> A list whose element type is a supertype of {@code FixedLists<? extends T>}.
     */
    private static class MappedRawLowerBounds<T extends List, M extends List<? super Map<? extends T, ? extends T>>,
            F extends List<? super FixedLists<? extends T>>> {
    }

    /**
     * Declares a fixed inner argument where the supplied list has a lower-bounded wildcard.
     *
     * @param <A> The variable replaced by {@code B} in the bound.
     * @param <B> The variable exchanged with {@code A}.
     * @param <C> An independent variable used in the mismatched arguments.
     * @param <P> The list subject to the lower bound.
     * @see TypeUtilsTest#testTypesSatisfyVariablesMixedLowerBound(String, Path)
     */
    private static final class MixedLowerBound<A, B, C, P extends List<? super List<Class<A>>>> {

        /**
         * Supplies a list that can hold the required class.
         */
        MixedLowerBound<B, A, A, List<List<? super Class<B>>>> direct;

        /**
         * Replaces the inner class argument in {@link #direct}.
         */
        List<List<? super Class<C>>> directMismatch;

        /**
         * Supplies the list through a lower-bounded wildcard.
         */
        MixedLowerBound<B, A, A, List<? super List<? super Class<B>>>> directWildcard;

        /**
         * Replaces the inner class argument in {@link #directWildcard}.
         */
        List<? super List<? super Class<C>>> directWildcardMismatch;

        /**
         * Inherits the list through {@link ArrayList}.
         */
        MixedLowerBound<B, A, A, ArrayList<List<? super Class<B>>>> inherited;

        /**
         * Replaces the inner class argument in {@link #inherited}.
         */
        ArrayList<List<? super Class<C>>> inheritedMismatch;

        /**
         * Inherits the lower-bounded wildcard through {@link ArrayList}.
         */
        MixedLowerBound<B, A, A, ArrayList<? super List<? super Class<B>>>> inheritedWildcard;

        /**
         * Replaces the inner class argument in {@link #inheritedWildcard}.
         */
        ArrayList<? super List<? super Class<C>>> inheritedWildcardMismatch;
    }

    interface MyComparator<T> {
    }

    static class MyException extends Exception implements Iterable<Throwable> {

        private static final long serialVersionUID = 1L;

        @Override
        public Iterator<Throwable> iterator() {
            return null;
        }
    }

    /** This non-static inner class is parameterized. */
    private class MyInnerClass<T> {

        class MyInnerClass2<X> {
            // empty
        }
    }

    static class MyNonTransientException extends MyException {
        private static final long serialVersionUID = 1L;
    }

    static class MyOrdering<T> implements MyComparator<T> {
    }

    /**
     * Declares a lower bound whose nested element type depends on another type parameter.
     *
     * @param <K> The nested element type.
     * @param <V> A list whose element type is a supertype of {@code List<List<K>>}.
     */
    private static class NestedLowerBound<K, V extends List<? super List<List<K>>>> {
        NestedLowerBound<V, List<List<? extends List<V>>>> variable;
    }

    /**
     * Declares nested wildcard bounds and candidate types for checking those bounds.
     *
     * @param <C> A list of comparable elements.
     * @param <L> A list of lists of numbers.
     * @param <M> A map from strings to lists of numbers.
     * @param <K> A list of class objects.
     * @param <S> A list of boxes containing numbers.
     * @param <I> A list of inner classes whose enclosing type has a numeric type argument.
     * @param <T> A class whose type argument is a subtype of {@code List<String>}.
     * @param <D> A list of lists of lists of numbers.
     * @param <V> A map with unrestricted keys and lists of integers as values.
     * @param <B> A list whose element type is bounded by {@code List<Integer>} at its declaration.
     * @param <X> A pair of integer lists whose first type parameter declares the list bound.
     * @param <Y> A pair of integer lists whose second type parameter declares the list bound.
     */
    private static class NestedWildcardBounds<C extends List<? extends Comparable<?>>, L extends List<? extends List<? extends Number>>,
            M extends Map<String, ? extends List<? extends Number>>, K extends List<? extends Class<?>>,
            S extends List<? extends NestedWildcardBounds.Box<? extends Number>>, I extends List<? extends Outer<? extends Number>.Inner>,
            T extends Class<? extends List<String>>, D extends List<? extends List<? extends List<? extends Number>>>,
            V extends Map<?, ? extends List<Integer>>, B extends WildcardUpperBounds.IntegerLists<? extends List<? extends Number>>,
            X extends NestedWildcardBounds.First<? extends List<Integer>, ? extends List<Integer>>,
            Y extends NestedWildcardBounds.Second<? extends List<Integer>, ? extends List<Integer>>> {

        /**
         * A static nested class with an independent type parameter.
         *
         * @param <E> The element type.
         */
        static class Box<E> {
            // empty
        }

        /**
         * Bounds only the first type parameter.
         *
         * @param <A> A list of integers.
         * @param <B> An unrestricted type.
         */
        static class First<A extends List<Integer>, B> {
            // empty
        }

        /**
         * Bounds only the second type parameter.
         *
         * @param <A> An unrestricted type.
         * @param <B> A list of integers.
         */
        static class Second<A, B extends List<Integer>> {
            // empty
        }

        ArrayList<List<Integer>> arrayListOfIntegerLists;
        ArrayList<List> arrayListOfRawLists;
        WildcardUpperBounds.IntegerLists<? extends List> boundedLists;
        List<? extends ArrayList<Integer>> extendsIntegerArrayLists;
        First<? extends List, ? extends List> firstBounded;
        HashMap<List, List<Integer>> hashMapWithRawKey;
        HashMap<List<Integer>, List> hashMapWithRawValue;
        List<ArrayList<Integer>> integerArrayLists;
        Map<String, ArrayList<Integer>> integerArrayListsByString;
        List<Box<Integer>> integerBoxes;
        List<Class<Integer>> integerClasses;
        List<Outer<Integer>.Inner> integerInners;
        List<List<Integer>> integerLists;
        Map<Object, List<Integer>> integerListsByObject;
        Map<String, List<Integer>> integerListsByString;
        List<Integer> integers;
        Map<? extends List, List<Integer>> mapWithRawKeyUpperBound;
        Map<List<Integer>, ? extends List> mapWithRawValueUpperBound;
        List<Class<? extends Number>> numberClasses;
        List<Object> objects;
        List<? extends ArrayList> rawArrayLists;
        List<List> rawLists;
        Second<? extends ArrayList<Integer>, ? extends List> secondBounded;
        List<Box<String>> stringBoxes;
        List<Outer<String>.Inner> stringInners;
        Class<List<String>> stringListClass;
        List<List<String>> stringLists;
        Map<String, List<String>> stringListsByString;
        List<String> strings;
        List<TimeUnit> timeUnits;
        Class<List<L>> variableListClass;
    }

    /**
     * Declares a nested wildcard in the lower bound.
     *
     * @param <K> The upper bound of the inner wildcard.
     * @param <V> The candidate list type.
     */
    private static class NestedWildcardLowerBound<K, V extends List<? super List<? extends K>>> {
    }

    /**
     * Inherits a list of lists whose element type has a declared upper bound.
     *
     * @param <E> The element type of the inner list.
     */
    private static class NumberLists<E extends Number> extends ArrayList<List<E>> {
        private static final long serialVersionUID = 1L;
    }

    private static class NumberTestImpl implements TestIF<Number> {
    }

    public class Other<T> implements This<String, T> {
        // empty
    }

    /** LANG-1836: non-static inner classes whose owner type is parameterized. */
    static class Outer<T> {

        /**
         * Inherits {@code Outer<T>.Inner} unless the enclosing {@code Outer} is raw (JLS 4.8).
         *
         * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.8">JLS 4.8, Raw Types</a>
         */
        class Child extends Outer<T> {
        }

        class Inner {

            /** Inherits raw {@code Outer.Inner} when the enclosing {@code Outer} is raw (JLS 4.8). */
            class Child extends Outer<T> {
            }

            /**
             * Tests a member whose owner is itself a member of a raw type.
             */
            class Deep {
                // empty
            }
        }

        class InnerU<U> {

            class Deep<V> {
                // empty
            }

            Deep<T> deep;
        }

        /**
         * Inherits {@code ArrayList<Integer>} only when the enclosing {@code Outer} is parameterized (JLS 4.8).
         */
        class IntegerList extends ArrayList<Integer> {
            private static final long serialVersionUID = 1L;
        }

        /**
         * Inherits raw {@code ArrayList} when the enclosing {@code Outer} is raw (JLS 4.8).
         */
        class ListMember extends ArrayList<List> {
            private static final long serialVersionUID = 1L;
        }

        Map.Entry<T, Integer> entry;

        Inner inner;

        InnerU<Integer> innerUInteger;

        InnerU<T> innerUT;

        Map<T, T> map;
    }

    /**
     * Declares direct and chained bounds for type variables that qualify {@code Outer.Child}.
     *
     * @param <W> A variable bounded by {@code Outer<String>}.
     * @param <X> A variable bounded by {@code W}.
     * @param <R> A variable bounded by raw {@code Outer}.
     * @param <S> A variable bounded by {@code R}.
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.4">JLS 4.4, Type Variables</a>
     */
    private static class OwnerBounds<W extends Outer<String>, X extends W, R extends Outer, S extends R> {
    }

    /** Ways to qualify an inherited member when owner metadata cannot be resolved. */
    private enum OwnerLookup {
        /** Use the qualifying class directly. */
        DIRECT,
        /** Use a member of the qualifying class. */
        NESTED,
        /** Use a member of a type variable whose first bound is the local class. */
        INTERSECTION,
        /** Use a member of a variable bounded by {@code Outer<T>}. */
        DIRECT_BOUND,
        /** Use a member of a variable bounded by another variable that extends {@code Outer<T>}. */
        CHAINED_BOUND
    }

    private static class ParameterizedRawTestImpl<T> extends TestImpl {
    }

    /**
     * Passes its type parameter to its superclass inside a nested type argument.
     *
     * @param <T> The element type of the inner list.
     */
    private static class RawElements<T> extends ArrayList<List<T>> {
        private static final long serialVersionUID = 1L;
    }

    /**
     * Inherits a raw superclass (JLS 4.8).
     */
    private static class RawElementsChild extends RawElements {
        private static final long serialVersionUID = 1L;
    }

    private static class RawGenericNumberTestImpl<T> extends NumberTestImpl {
    }

    /**
     * Declares wildcard bounds containing the raw type {@code List} (JLS 4.8).
     *
     * @param <L> A list whose element type is a supertype of raw {@code List}.
     * @param <M> A list of maps from strings to raw lists.
     */
    private static class RawListBounds<L extends List<? super List>, M extends List<? extends Map<String, List>>> {
    }

    private static class RawNumberTestImpl extends RawGenericNumberTestImpl {
    }

    /**
     * Inherits {@code Inner} from raw {@code Outer}.
     */
    private static class RawOuterChild extends Outer {
    }

    private static class RawTestImpl extends TestImpl {
    }

    /**
     * Checks direct pair arguments when access to a type variable's declaring method or package is restricted.
     *
     * @param <F> The variable between {@code B} and the restricted variable in an assignment chain.
     * @param <P> A pair with a fixed second argument.
     * @param <Q> A pair with unrestricted arguments.
     * @param <R> A pair with a repeated variable bound.
     * @see TypeUtilsTest#testTypesSatisfyVariablesDirectPairPackageAccess(String, int, boolean, Path)
     * @see TypeUtilsTest#testTypesSatisfyVariablesDirectPairRestrictedMethod(String, boolean, Path)
     * @see TypeUtilsTest#testTypesSatisfyVariablesDirectPairSingleDeclarationRead(String, boolean, Path)
     * @see TypeVariable#getGenericDeclaration()
     */
    public static final class RestrictedPairBounds<F, P extends DirectPair<?, String>, Q extends DirectPair<?, ?>, R extends DirectPair<F, F>> {

        /**
         * Limits access to the pair's package, a private method's declaration, or both during validation.
         *
         * @see TypeUtilsTest#testTypesSatisfyVariablesDirectPairPackageAccess(String, int, boolean, Path)
         * @see TypeUtilsTest#testTypesSatisfyVariablesDirectPairSingleDeclarationRead(String, boolean, Path)
         */
        public static final class LimitedAccess {

            /**
             * Validates the pair with restricted access to its package or the private method.
             *
             * <p>
             * When the child JVM permits only one read of the method declaration, a subsequent list bound needs that read.
             * </p>
             *
             * @param args The pair scenario, permission name, number of permitted checks and expected result.
             * @throws ReflectiveOperationException If the method lookup or validation fails.
             * @throws IOException If reading the class file fails.
             * @see RestrictedPairBounds#restricted()
             * @see TypeVariable#getGenericDeclaration()
             * @see ProtectionDomain#implies(Permission)
             * @see ClassLoader#defineClass(String, byte[], int, int, ProtectionDomain)
             * @see #validate(Map)
             */
            public static void main(final String[] args) throws ReflectiveOperationException, IOException {
                final TypeVariable<?>[] method = RestrictedPairBounds.class.getDeclaredMethod("restricted").getTypeParameters();
                final Map<TypeVariable<?>, Type> assignments = assignments(args[0], method);
                final RuntimePermission access = new RuntimePermission(args[1]);
                final int limit = Integer.parseInt(args[2]);
                final boolean expected = Boolean.parseBoolean(args[3]);
                final boolean restrictMethod = "accessDeclaredMembers".equals(args[1]);
                if (restrictMethod) {
                    // Separate method lookups give the map key and the list bound distinct, equal representations of T.
                    final TypeVariable<?> list = RestrictedPairBounds.class.getDeclaredMethod("restricted").getTypeParameters()[3];
                    assignments.put(method[2], String.class);
                    assignments.put(list, TypeUtils.parameterize(List.class, expected ? String.class : Integer.class));
                }
                final AtomicInteger reads = new AtomicInteger(-1);
                final ProtectionDomain domain = new ProtectionDomain(null, null) {
                    @Override
                    public boolean implies(final Permission permission) {
                        return !access.equals(permission) || reads.get() < 0 || reads.incrementAndGet() <= limit;
                    }
                };
                // Only the call to validate() runs with the additional restriction, leaving fixture setup outside the count.
                final byte[] bytes = classBytes(LimitedAccess.class);
                final Class<?> validator = new ClassLoader() {
                    Class<?> define() {
                        return defineClass(null, bytes, 0, bytes.length, domain);
                    }
                }.define();
                final Method validate = validator.getMethod("validate", Map.class);
                if (!restrictMethod) {
                    // Load classes through the isolated validator before counting package checks made by type variable comparisons.
                    validate.invoke(null, assignments);
                }
                reads.set(0);
                final boolean actual = (boolean) validate.invoke(null, assignments);
                // Successful swap cases tolerate one additional denied request. The number of permitted checks stays the same.
                final int maxAttempts = expected && args[0].startsWith("swap") ? limit + 1 : limit;
                if (actual != expected || reads.get() == 0 || reads.get() > maxAttempts) {
                    throw new AssertionError("Result = " + actual + ", " + access.getName() + " checks = " + reads.get());
                }
                writeSuccessMarker(args);
            }

            /**
             * Validates assignments in the protection domain of the isolated copy of this class.
             *
             * @param assignments The pair and any subsequent assignments in validation order.
             * @return Whether the assignments satisfy the declared bounds.
             * @see TypeUtils#typesSatisfyVariables(Map)
             */
            public static boolean validate(final Map<TypeVariable<?>, Type> assignments) {
                return TypeUtils.typesSatisfyVariables(assignments);
            }
        }

        /**
         * Builds the pair assignments for a restricted declaration check.
         *
         * @param scenario The position or assignment involving the restricted variable.
         * @param method The type parameters of the private method.
         * @return The assignments in validation order.
         * @see #restricted()
         * @see BiConsumer
         */
        private static Map<TypeVariable<?>, Type> assignments(final String scenario, final TypeVariable<?>[] method) {
            final TypeVariable<?> x = method[0];
            final TypeVariable<?>[] bounds = RestrictedPairBounds.class.getTypeParameters();
            final TypeVariable<?>[] parameters = DirectPair.class.getTypeParameters();
            final TypeVariable<?> b = parameters[1];
            final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
            switch (scenario) {
            case "firstString":
            case "firstInteger":
                assignments.put(bounds[1], TypeUtils.parameterize(DirectPair.class, x, "firstString".equals(scenario) ? String.class : Integer.class));
                break;
            case "second":
                assignments.put(bounds[2], TypeUtils.parameterize(DirectPair.class, b, x));
                break;
            case "chain":
                assignments.put(bounds[0], x);
                assignments.put(b, bounds[0]);
                assignments.put(bounds[3], TypeUtils.parameterize(DirectPair.class, b, parameters[0]));
                break;
            case "swap":
                assignments.put(x, b);
                assignments.put(b, x);
                assignments.put(method[1], TypeUtils.parameterize(DirectPair.class, b, parameters[0]));
                break;
            case "swapInteger":
            case "swapString":
                // BiConsumer is in another package. The later DirectPair needs the only permitted check for this package.
                final TypeVariable<?>[] consumer = BiConsumer.class.getTypeParameters();
                assignments.put(x, consumer[1]);
                assignments.put(consumer[1], x);
                assignments.put(method[4], TypeUtils.parameterize(BiConsumer.class, consumer[1], consumer[0]));
                assignments.put(bounds[1], TypeUtils.parameterize(DirectPair.class, x, String.class));
                assignments.put(method[5], "swapInteger".equals(scenario) ? Integer.class : String.class);
                break;
            default:
                throw new AssertionError(scenario);
            }
            return assignments;
        }

        /**
         * Checks one assignment in a child JVM that denies the {@code accessDeclaredMembers} permission.
         *
         * @param args The case name and the expected result with access to the private method denied.
         * @throws NoSuchMethodException If the private method is missing.
         * @see #restricted()
         * @see TypeUtils#typesSatisfyVariables(Map)
         * @see TypeUtilsTest#writeSuccessMarker(String[])
         * @see SecurityException
         */
        public static void main(final String[] args) throws NoSuchMethodException {
            final TypeVariable<?>[] method = RestrictedPairBounds.class.getDeclaredMethod("restricted").getTypeParameters();
            try {
                method[0].getGenericDeclaration();
                throw new AssertionError("Expected access to the private method's declaration to be denied");
            } catch (final SecurityException expected) {
                // Verify the child JVM enforces the restriction before exercising TypeUtils.
            }
            if (TypeUtils.typesSatisfyVariables(assignments(args[0], method)) != Boolean.parseBoolean(args[1])) {
                throw new AssertionError("Unexpected result for " + args[0]);
            }
            writeSuccessMarker(args);
        }

        /**
         * Declares the variables for the restricted pair and subsequent bounds.
         *
         * @param <X> The restricted variable used in the pair check.
         * @param <S> The pair checked after exchanging {@code X} with {@code DirectPair.B}.
         * @param <T> The variable whose lookup requires the permitted declaration read.
         * @param <L> The list checked after the pair.
         * @param <C> The reversed pair from a different package.
         * @param <N> The final bound that determines the result after the package check.
         * @see #assignments(String, TypeVariable[])
         * @see TypeUtilsTest#testTypesSatisfyVariablesDirectPairPackageAccess(String, int, boolean, Path)
         */
        private static <X, S extends DirectPair<X, X>, T, L extends List<T>, C extends BiConsumer<X, X>, N extends Number> void restricted() {
            // Only the generic signature is used.
        }
    }

    /**
     * Checks rotated type arguments in a separate JVM so a nonterminating lookup cannot hang the test suite.
     *
     * @param <X> The first type parameter.
     * @param <Y> The second type parameter.
     * @param <Z> The third type parameter.
     */
    public static final class Rotate<X, Y, Z> {

        /**
         * Declares an array lower bound involving {@code T extends Rotate}.
         */
        private static class ArrayBound<T extends Rotate, V extends List<? super T[]>> {
        }

        /**
         * Declares a nested lower bound involving {@code T extends Rotate}.
         */
        private static class NestedBound<T extends Rotate, V extends List<? super List<? extends T>>> {
        }

        ArrayBound<Rotate<Y, Z, X>, List<Rotate<?, ?, ?>[]>> array;
        NestedBound<Rotate<Y, Z, X>, List<List<? extends Rotate<?, ?, ?>>>> nested;
        UpperBound<Rotate<Y, Z, X>, ? extends List<? extends Rotate<Y, Z, X>>> upper;

        /**
         * Checks the bounds of the named field without requiring JUnit in the child JVM.
         *
         * @param args The field name.
         * @throws NoSuchFieldException If the field does not exist.
         */
        public static void main(final String[] args) throws NoSuchFieldException {
            final ParameterizedType type = (ParameterizedType) Rotate.class.getDeclaredField(args[0]).getGenericType();
            if (!TypeUtils.typesSatisfyVariables(TypeUtils.getTypeArguments(type))) {
                throw new AssertionError(type);
            }
            writeSuccessMarker(args);
        }
    }

    /**
     * Declares a wildcard bound that refers to a static nested class.
     */
    private static class StaticBound<T extends List<? extends StaticBound.Box<?>>> {
        static class Box<E> {
        }
    }

    /**
     * Inherits {@code Outer<String>.Inner} through a parameterized superclass.
     */
    private static class StringOuterChild extends Outer<String> {
    }

    /**
     * Inherits a list whose elements contain a lower wildcard bound.
     *
     * @param <E> The lower bound.
     */
    private static class SuperLists<E> extends ArrayList<List<? super E>> {
        private static final long serialVersionUID = 1L;
    }

    /**
     * Passes its type parameter unchanged to {@link SuperLists}.
     *
     * @param <E> The inherited lower bound.
     */
    private static class SuperListsChild<E> extends SuperLists<E> {
        private static final long serialVersionUID = 1L;
    }

    /**
     * Declares valid assignments in which the second type argument is the first type parameter.
     *
     * @param <X> The first type parameter.
     * @param <Y> The second type parameter.
     */
    private static class Swap<X, Y> {

        /**
         * Declares an array lower bound involving {@code T extends Swap}.
         */
        private static class ArrayBound<T extends Swap, V extends List<? super T[]>> {
        }

        /**
         * Declares a nested lower bound involving {@code T extends Swap}.
         */
        private static class NestedBound<T extends Swap, V extends List<? super List<? extends T>>> {
        }

        ArrayBound<Swap<Y, X>, List<Swap<?, ? extends X>[]>> array;
        NestedBound<Swap<Y, X>, List<List<? extends Swap<?, ? extends X>>>> nested;
    }

    /**
     * Declares a lower wildcard bound on a class argument alongside swapped variables.
     *
     * @param <F> The first variable in the swap.
     * @param <G> An unused parameter. The test supplies a synthetic variable for the swap.
     * @param <V> The lower wildcard bound.
     * @param <W> The class type to check.
     */
    private static class SwappedClassLowerBound<F, G, V, W extends Class<? super V>> {
    }

    /**
     * Declares an upper wildcard bound on a class argument using a swapped variable.
     *
     * @param <F> The required list element type.
     * @param <G> An unused parameter. The test supplies a synthetic variable for the swap.
     * @param <V> The class type to check.
     */
    private static class SwappedClassUpperBound<F, G, V extends Class<? extends List<F>>> {
    }

    /**
     * Checks the combined result of collecting and validating type arguments for fields that swap or rotate variables.
     *
     * <p>
     * For example, {@link #direct} supplies {@code B, A} in its first two positions (JLS 4.5). During collection, the assignment
     * {@code A = B} can cause the second position to resolve to {@code B} as well. These tests check that validation accepts
     * the collected assignments. They do not require the map to preserve the swap.
     * </p>
     *
     * @param <A> The key type in the declared bound.
     * @param <B> The value type in the declared bound.
     * @param <P> A map with those argument types.
     * @see TypeUtilsTest#testTypesSatisfyVariablesSwappedFieldArguments(String, Path)
     * @see TypeUtilsTest#testTypesSatisfyVariablesNestedWildcardDirection(Field, Path)
     * @see TypeUtilsTest#testTypesSatisfyVariablesSwappedNestedLowerBound(Class, String, Path)
     * @see TypeUtils#getTypeArguments(ParameterizedType)
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     */
    public static final class SwappedArguments<A, B, P extends Map<A, B>> {

        /**
         * Rotates three variables so the lower bound becomes {@code Class<Y>}.
         *
         * @param <X> The variable replaced by {@code Z}.
         * @param <Y> The variable replaced by {@code X}.
         * @param <Z> The variable replaced by {@code Y} in the bound.
         * @param <T> The candidate list.
         */
        private static final class ClassLower<X, Y, Z, T extends List<? super Class<Z>>> {

            /**
             * Supplies the required class directly.
             */
            ClassLower<Z, X, Y, List<Class<Y>>> direct;

            /**
             * Supplies the required class through a lower-bounded wildcard.
             */
            ClassLower<Z, X, Y, List<? super Class<Y>>> directWildcard;

            /**
             * Inherits the required class argument.
             */
            ClassLower<Z, X, Y, ArrayList<Class<Y>>> inherited;

            /**
             * Inherits the lower-bounded wildcard argument.
             */
            ClassLower<Z, X, Y, ArrayList<? super Class<Y>>> inheritedWildcard;
        }

        /**
         * Maps the variable in the lower bound to one of two exchanged variables.
         *
         * @param <X> The variable replaced by {@code Y}.
         * @param <Y> The variable replaced by {@code X}.
         * @param <Z> The variable replaced by {@code X} in the bound.
         * @param <T> The candidate list.
         */
        private static final class ListLower<X, Y, Z, T extends List<? super List<Z>>> {

            /**
             * Supplies the required list directly.
             */
            ListLower<Y, X, X, List<List<X>>> direct;

            /**
             * Supplies the required list through a lower-bounded wildcard.
             */
            ListLower<Y, X, X, List<? super List<X>>> directWildcard;

            /**
             * Inherits the required list argument.
             */
            ListLower<Y, X, X, ArrayList<List<X>>> inherited;

            /**
             * Inherits the lower-bounded wildcard argument.
             */
            ListLower<Y, X, X, ArrayList<? super List<X>>> inheritedWildcard;
        }

        /**
         * Exercises the separate argument lookup for {@link Class} inside a wildcard bound.
         *
         * @param <X> The variable used in the nested bound.
         * @param <Y> The replacement for {@code X}.
         * @param <T> A list satisfying the nested bound.
         */
        private static final class Nested<X, Y, T extends List<? extends Class<X>>> {

            /**
             * Substituting {@code Y} for {@code X} gives {@code List<? extends Class<Y>>}.
             */
            Nested<Y, X, List<Class<Y>>> nested;
        }

        /**
         * Reverses the comparison twice before checking the innermost lower bound.
         *
         * @param <X> The variable exchanged with {@code Y}.
         * @param <Y> The variable exchanged with {@code X}.
         * @param <Z> The variable replaced by {@code X} in the bound.
         * @param <T> The candidate list.
         */
        private static final class ThreeLower<X, Y, Z, T extends List<? super List<? super List<? super List<Z>>>>> {

            /**
             * Supplies the outer element directly.
             */
            ThreeLower<Y, X, X, List<List<? super List<? super List<X>>>>> direct;

            /**
             * Supplies a wildcard at each level.
             */
            ThreeLower<Y, X, X, List<? super List<? super List<? super List<X>>>>> directWildcard;

            /**
             * Inherits the fixed outer element.
             */
            ThreeLower<Y, X, X, ArrayList<List<? super List<? super List<X>>>>> inherited;

            /**
             * Inherits the outer wildcard.
             */
            ThreeLower<Y, X, X, ArrayList<? super List<? super List<? super List<X>>>>> inheritedWildcard;
        }

        /**
         * Preserves the comparison direction through two upper bounds.
         *
         * @param <X> The variable exchanged with {@code Y}.
         * @param <Y> The variable exchanged with {@code X}.
         * @param <Z> The variable replaced by {@code X} in the bound.
         * @param <T> The candidate list.
         */
        private static final class TwoUpperLower<X, Y, Z, T extends List<? extends List<? extends List<? super List<Z>>>>> {

            /**
             * Supplies fixed arguments at all levels.
             */
            TwoUpperLower<Y, X, X, List<List<List<List<X>>>>> direct;

            /**
             * Inherits the fixed arguments.
             */
            TwoUpperLower<Y, X, X, ArrayList<List<List<List<X>>>>> inherited;
        }

        /**
         * Preserves the comparison direction through an upper bound before checking a lower bound.
         *
         * @param <X> The variable exchanged with {@code Y}.
         * @param <Y> The variable exchanged with {@code X}.
         * @param <Z> The variable replaced by {@code X} in the bound.
         * @param <T> The candidate list.
         */
        private static final class UpperLower<X, Y, Z, T extends List<? extends List<? super List<Z>>>> {

            /**
             * Supplies both the upper and lower wildcards.
             */
            UpperLower<Y, X, X, List<? extends List<? super List<X>>>> bothWildcards;

            /**
             * Supplies fixed arguments at both levels.
             */
            UpperLower<Y, X, X, List<List<List<X>>>> direct;

            /**
             * Supplies the inner wildcard.
             */
            UpperLower<Y, X, X, List<List<? super List<X>>>> directWildcard;

            /**
             * Inherits the fixed arguments.
             */
            UpperLower<Y, X, X, ArrayList<List<List<X>>>> inherited;

            /**
             * Inherits the inner wildcard.
             */
            UpperLower<Y, X, X, ArrayList<List<? super List<X>>>> inheritedWildcard;

            /**
             * Supplies the outer wildcard.
             */
            UpperLower<Y, X, X, List<? extends List<List<X>>>> outerWildcard;
        }

        /**
         * Supplies the substituted bound directly.
         */
        SwappedArguments<B, A, Map<B, A>> direct;

        /**
         * Supplies the same arguments through the direct superinterface of {@link HashMap}.
         */
        SwappedArguments<B, A, HashMap<B, A>> inherited;

        /**
         * Validates the assignments collected from the named field in a child JVM so a loop cannot stall the test suite.
         *
         * @param args The declaring class name and field name.
         * @throws ReflectiveOperationException If the class or field cannot be found.
         * @see TypeUtilsTest#assertValidFieldArguments(Class, String)
         * @see TypeUtils#getTypeArguments(ParameterizedType)
         * @see TypeUtils#typesSatisfyVariables(Map)
         * @see TypeUtilsTest#writeSuccessMarker(String[])
         */
        public static void main(final String[] args) throws ReflectiveOperationException {
            assertValidFieldArguments(Class.forName(args[0]), args[1]);
            writeSuccessMarker(args);
        }
    }

    /**
     * Declares map bounds whose value type depends on a swapped variable.
     *
     * @param <F> The variable swapped with one of {@link Map}'s type parameters.
     * @param <P> A map with string keys.
     * @param <Q> A map whose key and value have the same type.
     */
    private static class SwappedMapBounds<F, P extends Map<String, F>, Q extends Map<F, F>> {
    }

    /**
     * Declares member classes that inherit the map value type from their enclosing type.
     *
     * @param <A> The first owner argument, independent of the map value type.
     * @param <X> The inherited map value type.
     */
    private static class SwappedMapOwner<A, X> {

        /**
         * Supplies its own key type.
         *
         * @param <Y> The map key type.
         */
        class Child<Y> extends HashMap<Y, X> {
            private static final long serialVersionUID = 1L;
        }

        /** Inherits string keys and declares no type parameters of its own. */
        class Simple extends HashMap<String, X> {
            private static final long serialVersionUID = 1L;
        }
    }

    public class Tester implements This<String, B> {
        // empty
    }

    private interface TestIF<T> {
    }

    private static class TestImpl<T> implements TestIF<T> {
    }

    private static class TestImpl2<R> implements TestIF<Number> {
    }

    public class That<K, V> implements This<K, V> {
        // empty
    }

    public class The<K, V> extends That<Number, Number> implements And<String, String> {
        // empty
    }

    public class Thing<Q> extends Other<B> {
        // empty
    }

    public interface This<K, V> {
        // empty
    }

    /**
     * Selects the candidate metadata whose reads are limited during validation.
     */
    private enum TypeAccess {
        /** Limits {@link ParameterizedType#getActualTypeArguments()}. */
        ARGUMENTS,
        /** Limits {@link ParameterizedType#getOwnerType()}. */
        OWNER,
        /** Limits {@link ParameterizedType#getRawType()}. */
        RAW_TYPE
    }

    /**
     * Declares a dependent wildcard upper bound and a self-referential use of it.
     *
     * @param <K> The upper bound of the list element type.
     * @param <V> The list type.
     */
    private static class UpperBound<K, V extends List<? extends K>> {
        UpperBound<UpperBound<K, V>, ? extends List<? extends UpperBound<K, V>>> self;
    }

    /**
     * Declares wildcard lower bounds for a non-generic class and a raw class.
     *
     * @param <S> A list whose element type is a supertype of {@code String}.
     * @param <A> A list whose element type is a supertype of raw {@code ArrayList}.
     */
    private static class WildcardLowerBounds<S extends List<? super String>, A extends List<? super ArrayList>> {
    }

    /**
     * Declares field types for checking wildcard upper bounds through reflection.
     *
     * @param <P> The second argument of the nested {@code Pair}.
     */
    private static class WildcardUpperBounds<P extends List<Integer>> {

        /**
         * Uses the first type argument as the inherited list element type.
         *
         * @param <X> The element type.
         * @param <Y> The type used as the element type in the field's wildcard bound.
         */
        static class FirstList<X, Y> extends ArrayList<X> {
            private static final long serialVersionUID = 1L;

            ListBound<? extends FirstList<Y, List>> bound;
        }

        /**
         * Restricts each list element to a subtype of {@code List<Integer>}.
         *
         * @param <E> A list of integers.
         */
        static class IntegerLists<E extends List<Integer>> extends ArrayList<E> {
            private static final long serialVersionUID = 1L;
        }

        /**
         * Declares a nested wildcard bound on a list of lists.
         *
         * @param <T> A list of lists of numbers.
         */
        static class ListBound<T extends List<? extends List<? extends Number>>> {
        }

        /**
         * Applies the same bound to both arguments of a nested map.
         *
         * @param <T> A list of maps whose keys and values are lists of integers.
         */
        static class ListOfMapsBound<T extends List<? extends Map<? extends List<Integer>, ? extends List<Integer>>>> {
        }

        /**
         * Declares a member whose list element type is independent of its non-generic owner.
         */
        static class ListOwner {
            /**
             * Inherits {@code List<Integer>} even when the owner is unavailable at run time.
             */
            class IntegerList extends ArrayList<Integer> {
                private static final long serialVersionUID = 1L;
            }

            /**
             * Adds an intermediate declaring class between a list member and {@code ListOwner}.
             */
            class Middle {
                /**
                 * Inherits a fixed element type independently of both declaring classes.
                 */
                class IntegerList extends ArrayList<Integer> {
                    private static final long serialVersionUID = 1L;
                }
            }

            /**
             * Uses a raw list as a fixed element type without making the superclass raw.
             */
            class RawElementList extends ArrayList<List> {
                private static final long serialVersionUID = 1L;
            }

            /**
             * Inherits a raw list superclass whose element type is unspecified.
             */
            class RawList extends ArrayList {
                private static final long serialVersionUID = 1L;
            }

            /**
             * Inherits through raw {@link Owner}, whose generic superclass is {@code ArrayList<Integer>}.
             *
             * @see TypeUtilsTest#testTypesSatisfyVariablesSwappedListBoundClassUnsupportedOwnerVersion(boolean)
             */
            class RawParentList extends Owner {
                private static final long serialVersionUID = 1L;
            }

            /**
             * Inherits through raw {@link RawElements}, erasing its nested element type.
             */
            class RawSuperList extends RawElements {
                private static final long serialVersionUID = 1L;
            }
        }

        /**
         * Declares independent bounds on an owner and its member class.
         *
         * @param <K> The owner's list type.
         */
        static class Owner<K extends List<?>> extends ArrayList<Integer> {
            private static final long serialVersionUID = 1L;

            /**
             * Declares a bound independent of the owner's type parameter.
             *
             * @param <V> A list of integers.
             */
            class Inner<V extends List<Integer>> {
            }
        }

        /**
         * Declares independent bounds on two parameters of the same class.
         *
         * @param <K> A list of any element type.
         * @param <V> A list of integers.
         */
        static class Pair<K extends List<?>, V extends List<Integer>> extends ArrayList<Integer> {
            private static final long serialVersionUID = 1L;
        }

        /**
         * Inherits a list of raw lists when parameterized.
         *
         * @param <E> An unused parameter that allows raw use of this class.
         */
        static class RawLists<E> extends ArrayList<List> {
            private static final long serialVersionUID = 1L;
        }

        /**
         * Inherits raw {@code ArrayList} through the raw superclass {@code RawLists} (JLS 4.8).
         *
         * @param <E> A type parameter independent of the superclass.
         */
        static class RawListsChild<E> extends RawLists {
            private static final long serialVersionUID = 1L;
        }

        /**
         * Declares a list of raw {@code Outer.Inner} elements.
         *
         * @param <E> An unused parameter that allows raw use of this interface.
         */
        interface RawMembers<E> extends List<Outer.Inner> {
        }

        /**
         * Uses the second type argument as the inherited list element type.
         *
         * @param <X> The type used as the element type in the field's wildcard bound.
         * @param <Y> The element type.
         */
        static class SecondList<X, Y> extends ArrayList<Y> {
            /**
             * Declares array and list bounds that depend on the enclosing list's first parameter.
             *
             * @param <AL> A list with an array lower bound.
             * @param <AU> A list with an array upper bound.
             * @param <LL> A list with a nested list lower bound.
             * @param <LU> A list with a nested list upper bound.
             */
            class ArrayAndListBounds<AL extends List<? super X[]>, AU extends List<? extends X[]>, LL extends List<? super List<X>>,
                    LU extends List<? extends List<X>>> {
            }

            /**
             * Declares a bound that depends on the first parameter of the enclosing list.
             *
             * @param <N> The list whose element type must be a supertype of {@code List<? extends X>}.
             */
            class Bounds<N extends List<? super List<? extends X>>> {
            }

            private static final long serialVersionUID = 1L;

            ListBound<? extends SecondList<List, X>> bound;
        }

        /**
         * Declares a list of {@code Outer<String>.Inner} elements.
         *
         * @param <E> An unused parameter that allows raw use of this interface.
         */
        interface StringMembers<E> extends List<Outer<String>.Inner> {
        }

        ListBound<IntegerLists<? extends List>> inherited = new ListBound<>();
        ChainedLowerBound<Outer.Inner, Object, ? extends StringMembers> lowerMembers;
        ListBound<? extends RawLists> rawUpper;
        ChainedUpperBound<Outer<String>.Inner, Object, ? extends RawMembers> upperMembers;
        Owner<? extends List<String>>.Inner<Owner<? extends List>> withOwner = new Owner<List<String>>().new Inner<Owner<? extends List>>();
        Pair<? extends List<String>, Pair<? extends List, P>> withoutOwner = new Pair<List<String>, Pair<? extends List, P>>();
    }

    public static Comparable<Integer> intComparable;

    public static Comparable<Long> longComparable;

    public static Comparable<String> stringComparable;

    public static List<String>[] stringListArray;

    public static URI uri;

    public static Comparable<URI> uriComparable;

    public static Comparable<?> wildcardComparable;

    /**
     * Adds a pair of swapped variables with a bounded number of lookups so a cycle cannot hang the test JVM.
     *
     * @param assignments The assignments to extend.
     * @param sourceParameter The first variable in the swap, or {@code null} to use a synthetic variable.
     * @see #newTypeVariable(String, Type, boolean, IntSupplier)
     * @see #testTypesSatisfyVariablesRejectsMismatchBeforeCycle()
     */
    private static void addSwappedVariables(final Map<TypeVariable<?>, Type> assignments, final TypeVariable<?> sourceParameter) {
        final TypeVariable<?> parameter = List.class.getTypeParameters()[0];
        final AtomicInteger calls = new AtomicInteger();
        final IntSupplier hash = () -> {
            assertTrue(calls.incrementAndGet() < 100, "Repeatedly resolving swapped variables");
            return parameter.hashCode();
        };
        final TypeVariable<?> first = sourceParameter != null ? sourceParameter : newTypeVariable("F", Object.class, false, hash);
        final TypeVariable<?> second = newTypeVariable("G", Object.class, false, hash);
        // Insert the list parameter before the synthetic variables that share its hash code.
        assignments.put(parameter, Object.class);
        assignments.put(first, second);
        assignments.put(second, first);
    }

    /**
     * Runs a potentially nonterminating check in a child JVM and verifies its success marker.
     *
     * <p>
     * A regression in type variable resolution can cause repeated map lookups to follow a cycle such as {@code A -> B -> A} indefinitely.
     * A preemptive JUnit timeout interrupts the worker thread, but a loop that never checks its interrupt status can keep running after the test fails.
     * Running the check in a separate process lets the parent stop it without relying on the loop to handle interrupts.
     * </p>
     *
     * <p>
     * The parent waits up to 15 seconds for the child to exit. The child must call {@link #writeSuccessMarker(String[])} only after completing the check.
     * The parent requires both a zero exit code and a marker matching the arguments so that an early return from {@code main} cannot pass the test.
     * </p>
     *
     * <p>
     * In a {@code finally} block, the parent calls {@link Process#destroyForcibly()} and waits up to 10 seconds to confirm termination, even if the check
     * times out or an assertion fails.
     * </p>
     *
     * @param mainClass The class to run.
     * @param tempDir The directory for generated classes and the child JVM log.
     * @param args The arguments to pass to the child JVM.
     * @throws Exception If starting or waiting for the child JVM or reading its log fails.
     * @see org.junit.jupiter.api.Assertions#assertTimeoutPreemptively(java.time.Duration, org.junit.jupiter.api.function.Executable)
     * @see Thread#interrupt()
     * @see Process#destroyForcibly()
     * @see Process#waitFor(long, TimeUnit)
     * @see #writeSuccessMarker(String[])
     */
    private static void assertChildJvm(final Class<?> mainClass, final Path tempDir, final String... args) throws Exception {
        assertChildJvm(mainClass, tempDir, Collections.emptyList(), args);
    }

    /**
     * Runs a check with JVM options that apply only to the child process.
     *
     * @param mainClass The class to run.
     * @param tempDir The directory for the child JVM log.
     * @param options The JVM options to place before the class path.
     * @param args The arguments to pass to the main method.
     * @throws Exception If starting or waiting for the child JVM or reading its log fails.
     * @see #assertChildJvm(Class, Path, String...)
     */
    private static void assertChildJvm(final Class<?> mainClass, final Path tempDir, final List<String> options, final String... args) throws Exception {
        final Path java = Paths.get(System.getProperty("java.home"), "bin", SystemUtils.IS_OS_WINDOWS ? "java.exe" : "java");
        // Reflection loads the enclosing test class, whose superclass may be in a separate output directory.
        final String classPath = Paths.get(mainClass.getProtectionDomain().getCodeSource().getLocation().toURI()) + File.pathSeparator
                + Paths.get(AbstractLangTest.class.getProtectionDomain().getCodeSource().getLocation().toURI()) + File.pathSeparator
                + Paths.get(TypeUtils.class.getProtectionDomain().getCodeSource().getLocation().toURI());
        final Path log = tempDir.resolve("child.log");
        final List<String> command = new ArrayList<>();
        command.add(java.toString());
        command.addAll(options);
        Collections.addAll(command, "-cp", classPath, mainClass.getName());
        Collections.addAll(command, args);
        final String check = String.join(" ", args);
        // Preserve the working directory for relative paths in inherited JVM options.
        final Process process = new ProcessBuilder(command)
                .redirectErrorStream(true).redirectOutput(log.toFile()).start();
        try {
            assertTrue(process.waitFor(15, TimeUnit.SECONDS), "Checking " + check + " timed out");
            final String output = new String(Files.readAllBytes(log), StandardCharsets.UTF_8);
            assertEquals(0, process.exitValue(), output);
            assertTrue(output.contains("Checked " + check), output);
        } finally {
            process.destroyForcibly();
            assertTrue(process.waitFor(10, TimeUnit.SECONDS), "The child JVM must terminate even if the test fails");
        }
    }

    /**
     * Checks that a raw member and its synthetic representation satisfy a mapped wildcard bound when the owner cannot be resolved.
     *
     * @param declaration The class declaring the upper or lower wildcard bound.
     * @param member The member class.
     * @param owner The lazy owner lookup.
     * @param failure The expected failure when resolving the owner.
     * @see Class#getDeclaringClass()
     * @see ParameterizedType#getOwnerType()
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     */
    private static void assertInaccessibleOwner(final Class<?> declaration, final Class<?> member, final Supplier<Type> owner,
            final Class<? extends Throwable> failure) {
        // Resolve the owner lazily so that creating the test input does not require access to the declaring class.
        final ParameterizedType synthetic = new ParameterizedType() {
            @Override
            public Type[] getActualTypeArguments() {
                return ArrayUtils.EMPTY_TYPE_ARRAY;
            }

            @Override
            public Type getOwnerType() {
                return owner.get();
            }

            @Override
            public Type getRawType() {
                return member;
            }
        };
        final boolean upper = declaration == ChainedUpperBound.class;
        final Type list = TypeUtils.parameterize(List.class, upper ? member : synthetic);
        final ParameterizedType type = TypeUtils.parameterize(declaration, upper ? synthetic : member, Object.class, list);
        assertTrue(TypeUtils.typesSatisfyVariables(TypeUtils.getTypeArguments(type)));
        assertThrows(failure, synthetic::getOwnerType);
    }

    /**
     * Checks whether the assignment between two declared field types agrees with {@code javac}.
     *
     * @param fromField The field declaring the source type.
     * @param toField The field declaring the target type.
     * @param expected Whether the assignment compiles.
     * @throws NoSuchFieldException If a named field does not exist.
     */
    private static void assertJavacAssignability(final String fromField, final String toField, final boolean expected) throws NoSuchFieldException {
        final Type from = JavacAssignabilityTypes.class.getDeclaredField(fromField).getGenericType();
        final Type to = JavacAssignabilityTypes.class.getDeclaredField(toField).getGenericType();
        assertEquals(expected, TypeUtils.isAssignable(from, to), () -> from + " -> " + to);
    }

    /**
     * Checks wildcard containment for a member class {@code M} that inherits {@code List<Integer>}.
     *
     * <p>
     * Assigning {@code List<M>} to {@code List<? extends List<E>>} and assigning {@code List<List<E>>} to {@code List<? super M>}
     * both require {@code M} to be a subtype of {@code List<E>}. Only {@code E = Integer} satisfies that requirement.
     * </p>
     *
     * @param member The member class whose declaring class cannot be resolved.
     * @param element The element type {@code E} of the nested list.
     * @param upper Whether to test the upper-bounded wildcard.
     * @see TypeUtils#isAssignable(Type, Type)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     */
    private static void assertNestedWildcardAssignment(final Class<?> member, final Class<?> element, final boolean upper) {
        final Type list = TypeUtils.parameterize(List.class, element);
        final Type source = TypeUtils.parameterize(List.class, upper ? member : list);
        final Type target = upper ? listExtending(list) : TypeUtils.parameterize(List.class, TypeUtils.wildcardType().withLowerBounds(member).build());
        assertEquals(element == Integer.class, TypeUtils.isAssignable(source, target));
    }

    /**
     * Assigns a candidate that permits at most two reads of one property for equality and argument collection.
     *
     * <p>
     * Count attempted reads so that catching the exception from a third read cannot hide redundant access.
     * </p>
     *
     * @param assignments The assignments to complete and validate.
     * @param variable The bounded variable to assign.
     * @param candidate The parameterized type to wrap.
     * @param restricted The property with limited access.
     * @param expected Whether the candidate satisfies the bound.
     * @see ParameterizedType
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see SecurityException
     */
    private static void assertRestrictedCandidate(final Map<TypeVariable<?>, Type> assignments, final TypeVariable<?> variable,
            final ParameterizedType candidate, final TypeAccess restricted, final boolean expected) {
        final AtomicInteger reads = new AtomicInteger();
        assignments.put(variable, new ParameterizedType() {
            /**
             * Counts reads of the restricted property.
             *
             * @param property The property being read.
             */
            private void checkAccess(final TypeAccess property) {
                if (property == restricted && reads.incrementAndGet() > 2) {
                    throw new SecurityException("Unexpected access to " + property);
                }
            }

            @Override
            public boolean equals(final Object other) {
                return other == this || candidate.equals(other);
            }

            @Override
            public Type[] getActualTypeArguments() {
                checkAccess(TypeAccess.ARGUMENTS);
                return candidate.getActualTypeArguments();
            }

            @Override
            public Type getOwnerType() {
                checkAccess(TypeAccess.OWNER);
                return candidate.getOwnerType();
            }

            @Override
            public Type getRawType() {
                checkAccess(TypeAccess.RAW_TYPE);
                return candidate.getRawType();
            }

            @Override
            public int hashCode() {
                return candidate.hashCode();
            }
        });
        assertEquals(expected, TypeUtils.typesSatisfyVariables(assignments));
        assertTrue(reads.get() <= 2, () -> restricted + " reads = " + reads.get());
    }

    /**
     * Checks that {@code VersionedBox<? extends List>} still satisfies its bound when reflection cannot resolve the declared bound of {@code E}.
     * At compile time, {@code VersionedList<Integer>} makes the capture a subtype of {@code List<? extends Number>}.
     *
     * @param box The isolated copy of {@link VersionedBox}.
     * @param failure The expected error or exception when resolving the declared bound directly.
     * @throws NoSuchMethodException If the fixture method cannot be found.
     * @see TypeVariable#getBounds()
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.10">JLS 5.1.10, Capture Conversion</a>
     */
    private static void assertUnresolvedBoxBound(final Class<?> box, final Class<? extends Throwable> failure) throws NoSuchMethodException {
        final TypeVariable<?> variable = box.getDeclaredMethod("check").getTypeParameters()[0];
        final Type candidate = TypeUtils.parameterize(box, TypeUtils.wildcardType().withUpperBounds(List.class).build());
        assertTrue(TypeUtils.typesSatisfyVariables(Collections.singletonMap(variable, candidate)));
        assertThrows(failure, box.getTypeParameters()[0]::getBounds);
    }

    /**
     * Checks that argument collection preserves the field's final type argument and that the collected assignments satisfy their bounds.
     *
     * <p>
     * The last parameter carries the bound under test. If its assignment is missing, {@link TypeUtils#typesSatisfyVariables(Map)}
     * can accept the remaining assignments without checking that bound.
     * </p>
     *
     * @param declaration The class declaring a field of its own parameterized type.
     * @param fieldName The name of the field to check.
     * @return The validated assignments.
     * @throws NoSuchFieldException If the field is missing.
     * @see ParameterizedType#getActualTypeArguments()
     * @see TypeUtils#getTypeArguments(ParameterizedType)
     * @see TypeUtils#typesSatisfyVariables(Map)
     */
    private static Map<TypeVariable<?>, Type> assertValidFieldArguments(final Class<?> declaration, final String fieldName) throws NoSuchFieldException {
        final ParameterizedType type = (ParameterizedType) declaration.getDeclaredField(fieldName).getGenericType();
        final Map<TypeVariable<?>, Type> assignments = TypeUtils.getTypeArguments(type);
        final TypeVariable<?>[] parameters = declaration.getTypeParameters();
        final int last = parameters.length - 1;
        final Type expected = type.getActualTypeArguments()[last];
        final Type actual = assignments.get(parameters[last]);
        if (!expected.equals(actual)) {
            throw new AssertionError("Expected " + parameters[last] + " = " + expected + " in " + type + " but got " + actual);
        }
        if (!TypeUtils.typesSatisfyVariables(assignments)) {
            throw new AssertionError("Rejected " + type);
        }
        return assignments;
    }

    /**
     * Checks that {@code ? extends List<E>} satisfies the list bound when the declaring class of {@code E} cannot be resolved.
     * The member inherits {@code List<Integer>}, which satisfies the upper bound {@code List<? extends Number>}.
     *
     * @param declaration The class declaring the unbounded or bounded wildcard in its list constraint.
     * @param elementType The class used as {@code E}.
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     */
    private static void assertWildcardListElement(final Class<?> declaration, final Class<?> elementType) {
        final TypeVariable<?> variable = declaration.getTypeParameters()[0];
        final Type upper = TypeUtils.parameterize(List.class, elementType);
        final Type wildcard = TypeUtils.wildcardType().withUpperBounds(upper).build();
        assertTrue(TypeUtils.typesSatisfyVariables(Collections.singletonMap(variable, wildcard)));
    }

    /**
     * Checks a nested map as a fixed element type and as a wildcard upper bound.
     *
     * @param key The map key type.
     * @param value The map value type.
     * @param expected Whether both assignments satisfy the bound.
     * @see WildcardUpperBounds.ListOfMapsBound
     */
    private static void assertWildcardMapArguments(final Type key, final Type value, final boolean expected) {
        final TypeVariable<?> variable = WildcardUpperBounds.ListOfMapsBound.class.getTypeParameters()[0];
        final Type map = TypeUtils.parameterize(Map.class, key, value);
        final Type fixed = TypeUtils.wildcardType().withUpperBounds(TypeUtils.parameterize(List.class, map)).build();
        final Type extending = TypeUtils.wildcardType().withUpperBounds(listExtending(map)).build();
        assertEquals(expected, TypeUtils.typesSatisfyVariables(Collections.singletonMap(variable, fixed)), "List<Map<K, V>>");
        assertEquals(expected, TypeUtils.typesSatisfyVariables(Collections.singletonMap(variable, extending)), "List<? extends Map<K, V>>");
    }

    /**
     * Reads a class file so the class can be defined in an isolated loader.
     *
     * @param type The class to read.
     * @return The class file bytes.
     * @throws IOException If reading the class file fails.
     */
    private static byte[] classBytes(final Class<?> type) throws IOException {
        final String resource = "/" + type.getName().replace('.', '/') + ".class";
        try (InputStream input = TypeUtilsTest.class.getResourceAsStream(resource)) {
            // This helper also runs in a child JVM without JUnit on its class path.
            if (input == null) {
                throw new AssertionError(resource);
            }
            final ByteArrayOutputStream output = new ByteArrayOutputStream();
            final byte[] buffer = new byte[8192];
            int count;
            while ((count = input.read(buffer)) != -1) {
                output.write(buffer, 0, count);
            }
            return output.toByteArray();
        }
    }

    /**
     * Defines a hidden copy of a member class whose original owner does not declare the copy.
     *
     * @return The hidden class that inherits {@code List<Integer>}.
     * @throws IOException If reading the member class fails.
     * @throws ReflectiveOperationException If defining the hidden class fails.
     * @see Class#getDeclaringClass()
     * @see <a href="https://openjdk.org/jeps/371">JEP 371, Hidden Classes</a>
     */
    private static Class<?> hiddenIntegerList() throws IOException, ReflectiveOperationException {
        // Invoke the Java 15 API reflectively so the test still compiles on Java 8.
        final Object options = Array.newInstance(Class.forName("java.lang.invoke.MethodHandles$Lookup$ClassOption"), 0);
        final Method defineHiddenClass = MethodHandles.Lookup.class.getMethod("defineHiddenClass", byte[].class, boolean.class, options.getClass());
        final byte[] bytes = classBytes(WildcardUpperBounds.ListOwner.IntegerList.class);
        final MethodHandles.Lookup lookup = (MethodHandles.Lookup) defineHiddenClass.invoke(MethodHandles.lookup(), bytes, false, options);
        return lookup.lookupClass();
    }

    /**
     * Creates the type {@code List<? extends T>} for a given upper bound.
     *
     * @param bound The upper bound.
     * @return The parameterized list type.
     */
    private static ParameterizedType listExtending(final Type bound) {
        return TypeUtils.parameterize(List.class, TypeUtils.wildcardType().withUpperBounds(bound).build());
    }

    /**
     * Loads a fixture in isolation and simulates a dependency compiled for a newer Java version.
     *
     * @param type The fixture to load.
     * @param dependency The class whose version the loader rejects.
     * @return The isolated fixture class.
     * @throws IOException If reading the fixture fails.
     * @see UnsupportedClassVersionError
     */
    private static Class<?> loadWithUnsupportedDependency(final Class<?> type, final Class<?> dependency) throws IOException {
        return newUnsupportedDependencyLoader(dependency).define(classBytes(type));
    }

    /**
     * Loads a list member and verifies that its intermediate declaring class has an unsupported outer owner.
     *
     * @return The member inheriting {@code List<Integer>}.
     * @throws IOException If reading a fixture class fails.
     * @see Class#getDeclaringClass()
     * @see UnsupportedClassVersionError
     * @see #newUnsupportedDependencyLoader(Class)
     */
    private static Class<?> memberWithUnsupportedOuterVersion() throws IOException {
        final FixtureClassLoader loader = newUnsupportedDependencyLoader(WildcardUpperBounds.ListOwner.class);
        final Class<?> middle = loader.define(classBytes(WildcardUpperBounds.ListOwner.Middle.class));
        final Class<?> member = loader.define(classBytes(WildcardUpperBounds.ListOwner.Middle.IntegerList.class));
        assertThrowsExactly(UnsupportedClassVersionError.class, middle::getDeclaringClass);
        return member;
    }

    /**
     * Creates an isolated loader that rejects a dependency during declaring-class lookup.
     *
     * @param dependency The declaring class that cannot be resolved.
     * @param error The expected declaring-class lookup failure.
     * @return The loader for the test fixtures.
     * @see Class#getDeclaringClass()
     * @see NoClassDefFoundError
     * @see IncompatibleClassChangeError
     * @see UnsupportedClassVersionError
     */
    private static FixtureClassLoader newUnavailableDependencyLoader(final Class<?> dependency, final Class<? extends LinkageError> error) {
        return new FixtureClassLoader() {
            @Override
            protected Class<?> findClass(final String name) throws ClassNotFoundException {
                if (name.equals(dependency.getName())) {
                    if (error == IncompatibleClassChangeError.class) {
                        throw new IncompatibleClassChangeError(name);
                    }
                    if (error == UnsupportedClassVersionError.class) {
                        throw new UnsupportedClassVersionError(name);
                    }
                }
                return super.findClass(name);
            }
        };
    }

    /**
     * Creates an isolated loader that rejects one dependency as compiled for a newer Java version.
     *
     * @param dependency The class whose version the loader rejects.
     * @return The loader for the test fixtures.
     * @see UnsupportedClassVersionError
     * @see FixtureClassLoader#define(byte[])
     */
    private static FixtureClassLoader newUnsupportedDependencyLoader(final Class<?> dependency) {
        return new FixtureClassLoader() {
            @Override
            protected Class<?> findClass(final String name) throws ClassNotFoundException {
                if (name.equals(dependency.getName())) {
                    throw new UnsupportedClassVersionError(name);
                }
                return super.findClass(name);
            }
        };
    }

    /**
     * Compiles local classes whose enclosing method or constructor is missing from the version of {@code Host} loaded at run time.
     *
     * @param executable The kind of enclosing executable whose parameter type changed.
     * @param tempDir The directory for compiling the two versions.
     * @return The isolated class loader, to be closed by the caller.
     * @throws IOException If creating the fixture fails.
     * @see <a href="https://docs.oracle.com/javase/specs/jvms/se8/html/jvms-4.html#jvms-4.7.7">JVMS 4.7.7, The EnclosingMethod Attribute</a>
     */
    private static URLClassLoader newMissingEnclosingExecutableLoader(final Class<?> executable, final Path tempDir) throws IOException {
        final JavaCompiler compiler = ToolProvider.getSystemJavaCompiler();
        assertNotNull(compiler, "A JDK compiler is required to change the enclosing executable");
        final Path source = tempDir.resolve("Host.java");
        final Path host = tempDir.resolve("Host.class");
        final String[] options = { "-proc:none", "-encoding", "UTF-8", "-d", tempDir.toString(), source.toString() };
        final boolean constructor = executable == Constructor.class;
        final String code = "class Outer<T> implements Comparable<String> { public int compareTo(String s) { return 0; } "
                + "class Inner {} class Nested extends Outer<T> {} } "
                + "public class Host { public static Class<?> child, bounds; static { " + (constructor ? "new Host(0);" : "make(0);") + " } "
                + (constructor ? "<T> Host" : "static <T> void make") + "(int i) { class Child extends Outer<T> { java.util.List<T> values; } "
                + "class Bounds<V extends Child & Comparable<String>, W extends Outer<T>, X extends W> {} "
                + "child = Child.class; bounds = Bounds.class; } }";
        Files.write(source, code.getBytes(StandardCharsets.UTF_8));
        assertEquals(0, compiler.run(null, null, null, options));
        final byte[] firstHost = Files.readAllBytes(host);
        Files.write(source, code.replace("int i", "long i").getBytes(StandardCharsets.UTF_8));
        assertEquals(0, compiler.run(null, null, null, options));
        // Keep the InnerClasses entries consistent while Child and Bounds still refer to the missing long overload.
        Files.write(host, firstHost);
        return new URLClassLoader(new URL[] { tempDir.toUri().toURL() }, null);
    }

    /**
     * Creates generic wrappers preserving the supplied map's lookup semantics.
     *
     * @param assignments The map to wrap.
     * @return Unmodifiable, synchronized and checked map views.
     * @see Collections#unmodifiableMap(Map)
     * @see Collections#synchronizedMap(Map)
     * @see Collections#checkedMap(Map, Class, Class)
     */
    private static List<Map<TypeVariable<?>, Type>> newMapWrappers(final Map<TypeVariable<?>, Type> assignments) {
        // The unbounded wildcard imposes no additional restriction on the class token.
        @SuppressWarnings("unchecked")
        final Class<TypeVariable<?>> keyType = (Class<TypeVariable<?>>) (Class<?>) TypeVariable.class;
        return Arrays.asList(Collections.unmodifiableMap(assignments), Collections.synchronizedMap(assignments),
                Collections.checkedMap(assignments, keyType, Type.class));
    }

    /**
     * Creates a type variable whose equality check inspects the other variable's declaration.
     * This models the access check for a private method's type parameter on older JDKs without installing a security manager.
     *
     * @param name The variable name.
     * @param bound The declared upper bound.
     * @param restricted Whether access to the declaration is denied.
     * @return The synthetic variable.
     * @see TypeVariable#getGenericDeclaration()
     * @see SecurityException
     */
    private static TypeVariable<?> newTypeVariable(final String name, final Type bound, final boolean restricted) {
        return newTypeVariable(name, bound, restricted, name::hashCode);
    }

    /**
     * Creates a synthetic type variable with a controllable hash code for testing collisions.
     *
     * @param name The variable name.
     * @param bound The declared upper bound.
     * @param restricted Whether access to the declaration is denied.
     * @param hash The hash code supplier.
     * @return The synthetic variable.
     * @see #newTypeVariable(String, Type, boolean)
     */
    private static TypeVariable<?> newTypeVariable(final String name, final Type bound, final boolean restricted, final IntSupplier hash) {
        return newTypeVariable(name, bound, () -> restricted ? new SecurityException(name) : null, hash);
    }

    /**
     * Creates a type variable with controllable declaration-access failures and hash code.
     *
     * @param name The variable name.
     * @param bound The declared upper bound.
     * @param declarationFailure The supplier of an exception for a declaration read, or of {@code null} to permit access.
     * @param hash The hash code supplier.
     * @return The synthetic variable.
     * @see TypeVariable#getGenericDeclaration()
     * @see SecurityException
     */
    private static TypeVariable<?> newTypeVariable(final String name, final Type bound, final Supplier<SecurityException> declarationFailure,
            final IntSupplier hash) {
        return newTypeVariable(name, bound, declarationFailure, hash, TypeUtilsTest.class);
    }

    /**
     * Creates a synthetic type variable for the given declaring class.
     *
     * @param name The variable name.
     * @param bound The declared upper bound.
     * @param declarationFailure The supplier of an exception for a declaration read, or of {@code null} to permit access.
     * @param hash The hash code supplier.
     * @param declaration The class declaring the variable.
     * @return The synthetic variable.
     * @see TypeVariable#getGenericDeclaration()
     * @see SecurityException
     */
    private static TypeVariable<?> newTypeVariable(final String name, final Type bound, final Supplier<SecurityException> declarationFailure,
            final IntSupplier hash, final Class<?> declaration) {
        return (TypeVariable<?>) Proxy.newProxyInstance(TypeUtilsTest.class.getClassLoader(), new Class<?>[] { TypeVariable.class }, (proxy, method, args) -> {
            switch (method.getName()) {
            case "getName":
            case "toString":
                return name;
            case "hashCode":
                return hash.getAsInt();
            case "getBounds":
                return new Type[] { bound };
            case "getGenericDeclaration":
                final SecurityException failure = declarationFailure.get();
                if (failure != null) {
                    throw failure;
                }
                return declaration;
            case "equals":
                if (!(args[0] instanceof TypeVariable<?>)) {
                    return false;
                }
                final TypeVariable<?> other = (TypeVariable<?>) args[0];
                return other.getGenericDeclaration() == declaration && name.equals(other.getName());
            default:
                throw new AssertionError(method);
            }
        });
    }

    /**
     * Checks whether raw {@code Outer.Inner} is a subtype of the member inherited through the given qualifier.
     *
     * @param qualifier The type qualifying {@code Outer.Child}.
     * @param upper Whether to check an upper wildcard bound or a lower one.
     * @return Whether the candidate satisfies the wildcard bound.
     * @see TypeUtils#parameterizeWithOwner(Type, Class, Type...)
     * @see TypeUtils#typesSatisfyVariables(Map)
     */
    private static boolean satisfiesInheritedOwner(final Type qualifier, final boolean upper) {
        final Type child = TypeUtils.parameterizeWithOwner(qualifier, Outer.Child.class);
        final Type member = TypeUtils.parameterizeWithOwner(child, Outer.Inner.class);
        final Class<?> declaration = upper ? ChainedUpperBound.class : ChainedLowerBound.class;
        final Type candidate = TypeUtils.parameterize(List.class, upper ? Outer.Inner.class : member);
        final ParameterizedType type = TypeUtils.parameterize(declaration, upper ? member : Outer.Inner.class, Object.class, candidate);
        return TypeUtils.typesSatisfyVariables(TypeUtils.getTypeArguments(type));
    }

    public static <G extends Comparable<G>> G stub() {
        return null;
    }

    public static <G extends Comparable<? super G>> G stub2() {
        return null;
    }

    public static <T extends Comparable<? extends T>> T stub3() {
        return null;
    }

    /**
     * Generates an empty abstract subclass with an optional generic signature.
     *
     * @param name The internal class name.
     * @param parent The internal superclass name.
     * @param signature The class signature, or {@code null} to omit the attribute.
     * @return The class file bytes.
     * @see ClassWriter#visit(int, int, String, String, String, String[])
     */
    private static byte[] subclassBytes(final String name, final String parent, final String signature) {
        final ClassWriter writer = new ClassWriter(0);
        writer.visit(Opcodes.V1_8, Opcodes.ACC_PUBLIC | Opcodes.ACC_ABSTRACT, name, signature, parent, null);
        writer.visitEnd();
        return writer.toByteArray();
    }

    /**
     * Generates a non-static member with a cyclic generic superclass signature and {@code ArrayList} as its actual superclass.
     *
     * @param name The internal member class name under {@code CyclicOwner}.
     * @param genericParent The internal class name used as its generic superclass.
     * @return The class file bytes.
     * @see Class#getSuperclass()
     * @see Class#getGenericSuperclass()
     * @see ClassWriter#visitInnerClass(String, String, String, int)
     */
    private static byte[] cyclicMemberBytes(final String name, final String genericParent) {
        final ClassWriter writer = new ClassWriter(0);
        writer.visit(Opcodes.V1_8, Opcodes.ACC_PUBLIC | Opcodes.ACC_ABSTRACT, name, "L" + genericParent + ";", "java/util/ArrayList", null);
        writer.visitInnerClass(name, "CyclicOwner", name.substring(name.indexOf('$') + 1), Opcodes.ACC_PUBLIC);
        writer.visitEnd();
        return writer.toByteArray();
    }

    static Stream<Arguments> testHashCodeMatchesJdk() {
        final Type variable = HashCodeTypes.class.getTypeParameters()[0];
        final Type array = TypeUtils.genericArrayType(variable);
        final Type strings = TypeUtils.parameterize(List.class, String.class);
        return Stream.of(
                Arguments.of("array", array),
                Arguments.of("arrayArgument", TypeUtils.parameterize(List.class, array)),
                Arguments.of("entry", TypeUtils.parameterizeWithOwner(Map.class, Map.Entry.class, String.class, Integer.class)),
                Arguments.of("list", strings),
                Arguments.of("listArray", TypeUtils.genericArrayType(strings)),
                Arguments.of("map", TypeUtils.parameterize(Map.class, String.class, Integer.class)),
                Arguments.of("member", TypeUtils.parameterizeWithOwner(TypeUtils.parameterize(Outer.class, String.class),
                        Outer.InnerU.class, Integer.class)),
                Arguments.of("nested", TypeUtils.parameterize(Map.class, String.class, TypeUtils.parameterize(List.class, Integer.class))),
                Arguments.of("nestedArray", TypeUtils.genericArrayType(array)),
                Arguments.of("nestedListArray", TypeUtils.genericArrayType(TypeUtils.genericArrayType(strings))),
                Arguments.of("nonGenericMember", TypeUtils.parameterizeWithOwner(TypeUtils.parameterize(ParameterizedOwner.class, String.class),
                        ParameterizedOwner.NonGenericInner.class)),
                Arguments.of("upperBoundedArrayArgument", TypeUtils.parameterize(List.class, TypeUtils.wildcardType().withUpperBounds(array).build())),
                Arguments.of("upperBoundedList", TypeUtils.parameterize(List.class, TypeUtils.wildcardType().withUpperBounds(Number.class).build())),
                Arguments.of("variableList", TypeUtils.parameterize(List.class, variable)),
                Arguments.of("wildcardArrayArgument", TypeUtils.parameterize(List.class, TypeUtils.wildcardType().withLowerBounds(array).build())),
                Arguments.of("wildcardList", TypeUtils.parameterize(List.class, TypeUtils.WILDCARD_ALL)));
    }

    static Stream<Arguments> testIsAssignable_ClassWildcardBounds() {
        return Stream.of(
                Arguments.of("arrayValues", "extendsStringArrays", true),
                Arguments.of("variableArrayValues", "extendsVariableArrays", true),
                Arguments.of("arrayValues", "extendsVariableArrays", false),
                Arguments.of("upperVariableValues", "extendsUpperVariableValues", true),
                Arguments.of("lowerVariableValues", "extendsLowerVariableValues", true),
                Arguments.of("upperVariableValues", "extendsLowerVariableValues", false),
                Arguments.of("lowerVariableValues", "extendsUpperVariableValues", false),
                Arguments.of("extendsRawList", "extendsStrings", false),
                Arguments.of("extendsRawList", "extendsUnknownList", false),
                Arguments.of("rawBound", "extendsStrings", false),
                Arguments.of("rawBound", "extendsUnknownList", false),
                Arguments.of("extendsRawBound", "extendsStrings", false),
                Arguments.of("rawSubclass", "extendsUnknownInterface", false),
                Arguments.of("parameterizedRawSubclass", "extendsUnknownInterface", false),
                Arguments.of("rawAncestor", "extendsNumberInterface", false),
                Arguments.of("rawMember", "extendsNumberInterface", false),
                Arguments.of("nestedRaw", "extendsNestedParameterized", false),
                Arguments.of("rawArray", "extendsParameterizedArray", false),
                Arguments.of("extendsRawArray", "extendsParameterizedArray", false),
                Arguments.of("strings", "superRawList", false),
                Arguments.of("superStrings", "superRawList", false),
                Arguments.of("parameterizedBound", "superRawList", false),
                Arguments.of("nestedParameterized", "superNestedRaw", false),
                Arguments.of("parameterizedArray", "superRawArray", false),
                Arguments.of("unboundedVariable", "extendsRawBound", false),
                Arguments.of("unboundedVariable", "extendsDependentVariable", false),
                Arguments.of("dependentVariable", "superUnboundedVariable", false),
                Arguments.of("rawBound", "extendsUnboundedVariable", false),
                Arguments.of("rawBound", "superUnboundedVariable", false),
                Arguments.of("strings", "extendsStrings", true),
                Arguments.of("stringArrayList", "extendsStrings", true),
                Arguments.of("parameterizedBound", "extendsStrings", true),
                Arguments.of("fixedSubclass", "extendsNumberInterface", true),
                Arguments.of("staticMember", "extendsNumberInterface", true),
                Arguments.of("parameterizedMember", "extendsNumberInterface", true),
                Arguments.of("parameterizedSubclass", "extendsNumberInterface", true),
                Arguments.of("variableSubclass", "extendsVariableInterface", true),
                Arguments.of("rawList", "superStrings", true),
                Arguments.of("rawArray", "superParameterizedArray", true),
                Arguments.of("nestedRaw", "superNestedParameterized", true),
                Arguments.of("parameterizedArray", "extendsParameterizedArray", true),
                Arguments.of("nestedParameterized", "extendsNestedParameterized", true),
                Arguments.of("unboundedVariable", "extendsUnboundedVariable", true),
                Arguments.of("unboundedVariable", "superUnboundedVariable", true),
                Arguments.of("dependentVariable", "extendsUnboundedVariable", true),
                Arguments.of("unboundedVariable", "superDependentVariable", true));
    }

    /**
     * Supplies assignment cases for generic arrays and non-array controls.
     *
     * @return The source and target field names and the expected result.
     */
    static Stream<Arguments> testIsAssignable_GenericArrayToArrayInterfaces() {
        return Stream.of(
                Arguments.of("stringListArray", "cloneable", true),
                Arguments.of("stringListArray", "serializable", true),
                Arguments.of("unknownListArray", "cloneable", true),
                Arguments.of("unknownListArray", "serializable", true),
                Arguments.of("comparableArray", "cloneable", true),
                Arguments.of("comparableArray", "serializable", true),
                Arguments.of("numberVariableArray", "cloneable", true),
                Arguments.of("numberVariableArray", "serializable", true),
                Arguments.of("variableArray", "cloneable", true),
                Arguments.of("variableArray", "serializable", true),
                Arguments.of("variableArray", "object", true),
                Arguments.of("variableArray", "objectArray", true),
                Arguments.of("numberVariable", "cloneable", false),
                Arguments.of("variable", "serializable", false),
                Arguments.of("strings", "cloneable", false));
    }

    /**
     * Supplies assignments involving raw types, raw type arguments, and their parameterized counterparts.
     *
     * @return The source and target field names and the expected result.
     */
    static Stream<Arguments> testIsAssignable_RawTypeArguments() {
        return Stream.of(
                Arguments.of("rawLists", "extendsStringLists", false),
                Arguments.of("rawLists", "extendsNumberLists", false),
                Arguments.of("extendsRawLists", "extendsStringLists", false),
                Arguments.of("rawArrayLists", "extendsStringLists", false),
                Arguments.of("rawLists", "extendsRawLists", true),
                Arguments.of("rawArrayLists", "extendsRawLists", true),
                Arguments.of("stringLists", "extendsRawLists", true),
                Arguments.of("stringLists", "extendsStringLists", true),
                Arguments.of("rawList", "stringLists", true),
                Arguments.of("rawList", "strings", true),
                Arguments.of("rawArrayList", "strings", true),
                Arguments.of("rawListArray", "stringListArray", true));
    }

    /**
     * Supplies both cyclic superclass signatures, both wildcard directions, and all three declaring-class lookup failures.
     *
     * @return The lookup failure, whether the signature involves two classes, and whether to test an upper wildcard bound.
     * @see #testIsAssignableNestedWildcardCyclicSuperclass(Class, boolean, boolean)
     */
    static Stream<Arguments> testIsAssignableNestedWildcardCyclicSuperclass() {
        return Stream.of(NoClassDefFoundError.class, IncompatibleClassChangeError.class, UnsupportedClassVersionError.class)
                .flatMap(error -> Stream.of(
                        Arguments.of(error, false, false),
                        Arguments.of(error, false, true),
                        Arguments.of(error, true, false),
                        Arguments.of(error, true, true)));
    }

    /**
     * Supplies matching and mismatched list element types for both wildcard directions.
     *
     * @return The list element type and whether to test the upper-bounded wildcard.
     * @see #assertNestedWildcardAssignment(Class, Class, boolean)
     */
    static Stream<Arguments> testIsAssignableNestedWildcardBounds() {
        return Stream.of(
                Arguments.of(Integer.class, true),
                Arguments.of(String.class, true),
                Arguments.of(Integer.class, false),
                Arguments.of(String.class, false));
    }

    /**
     * Supplies declaring-class lookup failures for both wildcard directions with a raw superclass.
     *
     * @return The lookup failure and whether to test an upper wildcard bound.
     * @see #testIsAssignableNestedWildcardRawSuperclassUnavailableOwner(Class, boolean)
     */
    static Stream<Arguments> testIsAssignableNestedWildcardRawSuperclassUnavailableOwner() {
        return Stream.of(NoClassDefFoundError.class, IncompatibleClassChangeError.class, UnsupportedClassVersionError.class)
                .flatMap(error -> Stream.of(Arguments.of(error, false), Arguments.of(error, true)));
    }

    /**
     * Supplies wildcard targets for a member class that inherits {@code List<Integer>}.
     *
     * @return The target list type and whether it accepts the inherited element type.
     * @see #testIsAssignableWildcardHiddenMember(Type, boolean)
     * @see #testIsAssignableWildcardMissingOwner(Type, boolean)
     * @see #testIsAssignableWildcardUnsupportedOwnerVersion(Type, boolean)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     */
    static Stream<Arguments> testIsAssignableWildcardListTargets() {
        return Stream.of(
                Arguments.of(TypeUtils.parameterize(List.class, TypeUtils.WILDCARD_ALL), true),
                Arguments.of(listExtending(Number.class), true),
                Arguments.of(listExtending(String.class), false));
    }

    /**
     * Supplies a raw element type and a raw superclass for each declaring-class lookup failure.
     *
     * @return The lookup failure, source declaration, and expected assignability.
     * @see #testIsAssignableWildcardRawSuperclassUnavailableOwner(Class, Class, boolean)
     */
    static Stream<Arguments> testIsAssignableWildcardRawSuperclassUnavailableOwner() {
        return Stream.of(NoClassDefFoundError.class, IncompatibleClassChangeError.class, UnsupportedClassVersionError.class)
                .flatMap(error -> Stream.of(
                        Arguments.of(error, WildcardUpperBounds.ListOwner.RawElementList.class, false),
                        Arguments.of(error, WildcardUpperBounds.ListOwner.RawSuperList.class, true)));
    }

    static Stream<Arguments> testNormalizeUpperBoundsEquivalentTypes() throws NoSuchFieldException {
        final Type list = TypeUtils.parameterize(List.class, String.class);
        final Type otherList = TypeUtils.parameterize(List.class, String.class);
        final Type jdkList = HashCodeTypes.class.getDeclaredField("list").getGenericType();
        final Type array = TypeUtils.genericArrayType(list);
        final Type jdkArray = HashCodeTypes.class.getDeclaredField("listArray").getGenericType();
        return Stream.of(
                Arguments.of(list, otherList),
                Arguments.of(jdkList, list),
                Arguments.of(list, jdkList),
                Arguments.of(array, TypeUtils.genericArrayType(otherList)),
                Arguments.of(jdkArray, array),
                Arguments.of(array, jdkArray));
    }

    /**
     * Supplies candidate types for the bounds declared by {@link NestedWildcardBounds}.
     *
     * @return The type parameter name, candidate field name, and expected result.
     */
    static Stream<Arguments> testTypesSatisfyVariables_NestedWildcardBounds() {
        return Stream.of(
                Arguments.of("C", "strings", true),
                Arguments.of("C", "integers", true),
                Arguments.of("C", "timeUnits", true),
                Arguments.of("C", "objects", false),
                Arguments.of("C", "stringLists", false),
                Arguments.of("L", "arrayListOfIntegerLists", true),
                Arguments.of("L", "arrayListOfRawLists", false),
                Arguments.of("L", "integerLists", true),
                Arguments.of("L", "integerArrayLists", true),
                Arguments.of("L", "extendsIntegerArrayLists", true),
                Arguments.of("L", "stringLists", false),
                Arguments.of("L", "rawLists", false),
                Arguments.of("L", "rawArrayLists", false),
                Arguments.of("L", "strings", false),
                Arguments.of("M", "integerListsByString", true),
                Arguments.of("M", "integerArrayListsByString", true),
                Arguments.of("M", "stringListsByString", false),
                Arguments.of("M", "integerListsByObject", false),
                Arguments.of("K", "integerClasses", true),
                Arguments.of("K", "numberClasses", true),
                Arguments.of("K", "strings", false),
                Arguments.of("S", "integerBoxes", true),
                Arguments.of("S", "stringBoxes", false),
                Arguments.of("I", "integerInners", true),
                Arguments.of("I", "stringInners", false),
                Arguments.of("T", "stringListClass", true),
                Arguments.of("T", "variableListClass", false),
                Arguments.of("V", "hashMapWithRawKey", true),
                Arguments.of("V", "hashMapWithRawValue", false),
                Arguments.of("V", "mapWithRawKeyUpperBound", true),
                Arguments.of("V", "mapWithRawValueUpperBound", false),
                Arguments.of("B", "boundedLists", true),
                Arguments.of("X", "firstBounded", false),
                Arguments.of("Y", "secondBounded", true));
    }

    /**
     * Supplies fixed and lower-bounded wildcard arguments for arrays with parameterized components.
     *
     * @return The bound declaration, the assignment for {@code T}, the candidate list element type, and the expected result.
     * @see TypeUtils#genericArrayType(Type)
     */
    static Stream<Arguments> testTypesSatisfyVariablesArrayComponentArguments() {
        final Type integers = TypeUtils.parameterize(Swap.class, String.class, Integer.class);
        final Type numbers = TypeUtils.genericArrayType(TypeUtils.parameterize(Swap.class, String.class, Number.class));
        final Type extendsNumber = TypeUtils.wildcardType().withUpperBounds(Number.class).build();
        final Type subtypes = TypeUtils.genericArrayType(TypeUtils.parameterize(Swap.class, String.class, extendsNumber));
        final Type values = TypeUtils.parameterize(ArrayValues.class, String.class);
        final Type lists = TypeUtils.genericArrayType(TypeUtils.parameterize(List.class, String[].class));
        final Type boundedValues = TypeUtils.parameterize(BoundedArrayValues.class, Integer.class);
        final Type fixedStrings = TypeUtils.parameterize(FixedStringListChild.class, Integer.class);
        final Type stringLists = TypeUtils.genericArrayType(TypeUtils.parameterize(List.class, String.class));
        final Type superStringLists = TypeUtils.wildcardType().withLowerBounds(stringLists).build();
        return Stream.of(
                Arguments.of(Swap.ArrayBound.class, integers, numbers, false),
                Arguments.of(Swap.ArrayBound.class, integers, TypeUtils.wildcardType().withLowerBounds(numbers).build(), false),
                Arguments.of(Swap.ArrayBound.class, integers, subtypes, true),
                Arguments.of(Swap.ArrayBound.class, integers, TypeUtils.wildcardType().withLowerBounds(subtypes).build(), true),
                Arguments.of(DependentListBounds.class, values, lists, true),
                Arguments.of(DependentListBounds.class, values, TypeUtils.wildcardType().withLowerBounds(lists).build(), true),
                Arguments.of(DependentListBounds.class, boundedValues, stringLists, false),
                Arguments.of(DependentListBounds.class, boundedValues, superStringLists, false),
                Arguments.of(DependentListBounds.class, fixedStrings, stringLists, true),
                Arguments.of(DependentListBounds.class, fixedStrings, superStringLists, true));
    }

    /**
     * Supplies list element types for {@code A extends List<? super K[]>} when {@code K} already has 255 dimensions.
     *
     * @return The candidate element types and expected results.
     */
    static Stream<Arguments> testTypesSatisfyVariablesArrayLowerBoundMaximumDimensions() {
        return Stream.of(
                Arguments.of(Object.class, true),
                Arguments.of(Cloneable.class, true),
                Arguments.of(Serializable.class, true),
                Arguments.of(String.class, false),
                Arguments.of(TypeUtils.wildcardType().withLowerBounds(Object[].class).build(), true),
                Arguments.of(TypeUtils.wildcardType().withLowerBounds(String[].class).build(), false));
    }

    /**
     * Supplies map candidates with the required array or list key type and an incompatible {@code String} value type.
     *
     * @return The parameterized types with an external type variable.
     */
    static Stream<ParameterizedType> testTypesSatisfyVariablesBoundWithExternalTypeVariable() {
        final TypeVariable<?> x = DependentBounds.class.getTypeParameters()[0];
        final Type arrayMap = TypeUtils.parameterize(Map.class, TypeUtils.genericArrayType(x), String.class);
        final Type listMap = TypeUtils.parameterize(Map.class, TypeUtils.parameterize(List.class, x), String.class);
        return Stream.of(
                TypeUtils.parameterize(MapArrayKeyBound.class, x, arrayMap),
                TypeUtils.parameterize(MapListKeyBound.class, x, listMap));
    }

    /**
     * Supplies map bounds and their key types after substituting {@code String} for {@code T}.
     *
     * @return The declarations and their substituted key types.
     */
    static Stream<Arguments> testTypesSatisfyVariablesBoundWithMappedTypeVariable() {
        return Stream.of(
                Arguments.of(MapArrayKeyBound.class, String[].class),
                Arguments.of(MapListKeyBound.class, TypeUtils.parameterize(List.class, String.class)));
    }

    /**
     * Supplies candidates that use the required map key type as the value type as well.
     *
     * @return The parameterized types with {@code K} declared by {@link Map}.
     */
    static Stream<ParameterizedType> testTypesSatisfyVariablesBoundWithMapTypeVariable() {
        final TypeVariable<?> k = Map.class.getTypeParameters()[0];
        final Type arrayOfK = TypeUtils.genericArrayType(k);
        final Type listOfK = TypeUtils.parameterize(List.class, k);
        return Stream.of(
                TypeUtils.parameterize(MapArrayKeyBound.class, k, TypeUtils.parameterize(Map.class, arrayOfK, arrayOfK)),
                TypeUtils.parameterize(MapListKeyBound.class, k, TypeUtils.parameterize(Map.class, listOfK, listOfK)));
    }

    /**
     * Supplies array and nested lower bounds for an assignment with a cyclic owner.
     *
     * @return The variable to check and the candidate list element type.
     */
    static Stream<Arguments> testTypesSatisfyVariablesCyclicOwner() {
        final TypeVariable<?>[] variables = DependentListBounds.class.getTypeParameters();
        final Type strings = TypeUtils.parameterize(List.class, String.class);
        return Stream.of(
                Arguments.of(variables[1], TypeUtils.genericArrayType(strings)),
                Arguments.of(variables[2], listExtending(strings)));
    }

    /**
     * Supplies short and long chains of superclasses and type variable bounds for both wildcard directions.
     * The first generated class extends either raw {@code LoaderParent} or {@code LoaderParent<String>}.
     * Define each superclass before its subclass so class loading does not recurse through the chain.
     *
     * @return The warm-up qualifier, the deep qualifier, whether the bound is upper, and whether the owner is raw.
     * @see LoaderParent
     * @see #newTypeVariable(String, Type, boolean)
     */
    static Stream<Arguments> testTypesSatisfyVariablesDeeplyInheritedOwner() {
        // This depth exposed the extra stack use on HotSpot 25 and 27 with -Xss256k -Xbatch -XX:TieredStopAtLevel=1.
        final int depth = 420;
        return Stream.of(false, true).flatMap(raw -> {
            final FixtureClassLoader loader = new FixtureClassLoader() {
                @Override
                protected Class<?> findClass(final String name) throws ClassNotFoundException {
                    return name.equals(LoaderParent.class.getName()) ? LoaderParent.class : super.findClass(name);
                }
            };
            final Class<?>[] classes = new Class<?>[depth + 1];
            final Type[] variables = new Type[depth + 1];
            classes[0] = LoaderParent.class;
            variables[0] = raw ? Outer.class : TypeUtils.parameterize(Outer.class, String.class);
            for (int i = 1; i <= depth; i++) {
                final String parent = classes[i - 1].getName().replace('.', '/');
                final String signature = i == 1 && !raw ? "L" + parent + "<Ljava/lang/String;>;" : null;
                classes[i] = loader.define(subclassBytes("Owner" + i, parent, signature));
                variables[i] = newTypeVariable("X" + i, variables[i - 1], false);
            }
            return Stream.of(classes, variables).flatMap(chain -> Stream.of(
                    Arguments.of(chain[30], chain[depth], false, raw),
                    Arguments.of(chain[30], chain[depth], true, raw)));
        });
    }

    /**
     * Supplies candidates where one matching array argument cannot satisfy the other constraints.
     *
     * @return The component variable, the variable being checked, and its candidate type.
     */
    static Stream<Arguments> testTypesSatisfyVariablesDependentArrayBounds() {
        final TypeVariable<?>[] variables = DependentArrayBounds.class.getTypeParameters();
        final Type arrayOfT = TypeUtils.genericArrayType(variables[0]);
        final Type arrayOfU = TypeUtils.genericArrayType(ListVariableBounds.class.getTypeParameters()[1]);
        final Type owner = TypeUtils.parameterize(Outer.class, arrayOfT);
        return Stream.of(
                Arguments.of(variables[0], variables[1], TypeUtils.parameterize(Map.class, arrayOfU, arrayOfT)),
                Arguments.of(variables[0], variables[1], TypeUtils.parameterize(Map.class, arrayOfT, arrayOfU)),
                Arguments.of(variables[0], variables[2], TypeUtils.parameterizeWithOwner(owner, Outer.InnerU.class, arrayOfU)),
                Arguments.of(variables[3], variables[4], TypeUtils.parameterize(List.class, arrayOfU)));
    }

    /**
     * Supplies concrete and wildcard candidates for lower bounds involving a variable declared with a raw list bound.
     *
     * @return The variable to check, the assignment for {@code T}, the candidate element type, and the expected result.
     */
    static Stream<Arguments> testTypesSatisfyVariablesDependentListBounds() {
        final TypeVariable<?>[] variables = DependentListBounds.class.getTypeParameters();
        final Type strings = TypeUtils.parameterize(List.class, String.class);
        final Type integers = TypeUtils.parameterize(List.class, Integer.class);
        final Type array = TypeUtils.genericArrayType(strings);
        final Type nested = listExtending(strings);
        final Type nestedRaw = listExtending(List.class);
        final Type superArray = TypeUtils.wildcardType().withLowerBounds(array).build();
        final Type superNested = TypeUtils.wildcardType().withLowerBounds(nested).build();
        final TypeVariable<?> u = ListVariableBounds.class.getTypeParameters()[1];
        final Type arrayOfU = TypeUtils.genericArrayType(u);
        final Type superArrayOfU = TypeUtils.wildcardType().withLowerBounds(arrayOfU).build();
        final TypeVariable<?> other = ListVariableBounds.class.getTypeParameters()[0];
        return Stream.of(
                Arguments.of(variables[1], other, arrayOfU, false),
                Arguments.of(variables[1], other, superArrayOfU, false),
                Arguments.of(variables[1], strings, array, true),
                Arguments.of(variables[1], strings, superArray, true),
                Arguments.of(variables[1], integers, array, false),
                Arguments.of(variables[1], integers, superArray, false),
                Arguments.of(variables[1], List.class, array, false),
                Arguments.of(variables[1], List.class, superArray, false),
                Arguments.of(variables[2], strings, nested, true),
                Arguments.of(variables[2], strings, superNested, true),
                Arguments.of(variables[2], integers, nested, false),
                Arguments.of(variables[2], integers, superNested, false),
                Arguments.of(variables[2], List.class, nestedRaw, true),
                Arguments.of(variables[2], List.class, TypeUtils.wildcardType().withLowerBounds(nestedRaw).build(), true),
                Arguments.of(variables[2], List.class, nested, false),
                Arguments.of(variables[2], List.class, superNested, false));
    }

    /**
     * Supplies original-variable arrays and supertype controls for a mapped array lower bound.
     *
     * @return The assignment for {@code T}, the candidate array argument, and the expected result.
     * @throws NoSuchMethodException If the subtype fixture cannot be found.
     * @see DependentListBounds
     */
    static Stream<Arguments> testTypesSatisfyVariablesDependentListBoundsCompanionArray() throws NoSuchMethodException {
        final TypeVariable<?> t = DependentListBounds.class.getTypeParameters()[0];
        final TypeVariable<?> independent = ListVariableBounds.class.getTypeParameters()[1];
        final TypeVariable<?> subtype = DependentListBounds.class.getDeclaredMethod("subtype").getTypeParameters()[0];
        final Type array = TypeUtils.genericArrayType(t);
        return Stream.of(false, true).flatMap(wildcard -> {
            final Type original = wildcard ? TypeUtils.wildcardType().withLowerBounds(array).build() : array;
            final Type supertype = wildcard ? TypeUtils.wildcardType().withLowerBounds(Object[].class).build() : Object[].class;
            return Stream.of(
                    Arguments.of(independent, original, false),
                    Arguments.of(t, original, true),
                    Arguments.of(subtype, original, true),
                    Arguments.of(independent, supertype, true));
        });
    }

    /**
     * Supplies original-variable wildcards and supertype controls for a mapped nested lower bound.
     *
     * @return The assignment for {@code T}, the candidate for {@code N}, and the expected result.
     * @throws NoSuchMethodException If the subtype fixture cannot be found.
     * @see DependentListBounds
     * @see WildcardType#getLowerBounds()
     */
    static Stream<Arguments> testTypesSatisfyVariablesDependentListBoundsCompanionNested() throws NoSuchMethodException {
        final TypeVariable<?>[] variables = DependentListBounds.class.getTypeParameters();
        final TypeVariable<?> independent = ListVariableBounds.class.getTypeParameters()[1];
        final TypeVariable<?> subtype = DependentListBounds.class.getDeclaredMethod("subtype").getTypeParameters()[0];
        final ParameterizedType bound = (ParameterizedType) variables[2].getBounds()[0];
        final WildcardType declared = (WildcardType) bound.getActualTypeArguments()[0];
        final Type reflected = declared.getLowerBounds()[0];
        return Stream.of(false, true).flatMap(wildcard -> {
            final Type original = listExtending(variables[0]);
            final Type supertype = listExtending(Object.class);
            final Stream<Type> candidates = wildcard ? Stream.of(
                    TypeUtils.parameterize(List.class, TypeUtils.wildcardType().withLowerBounds(original).build()),
                    TypeUtils.parameterize(List.class, TypeUtils.wildcardType().withLowerBounds(reflected).build()),
                    bound, TypeUtils.parameterize(List.class, declared))
                    : Stream.of(TypeUtils.parameterize(List.class, original), TypeUtils.parameterize(List.class, reflected));
            return Stream.concat(candidates.flatMap(candidate -> {
                return Stream.of(
                        Arguments.of(independent, candidate, false),
                        Arguments.of(variables[0], candidate, true),
                        Arguments.of(subtype, candidate, true));
            }), Stream.of(Arguments.of(independent,
                    TypeUtils.parameterize(List.class, wildcard ? TypeUtils.wildcardType().withLowerBounds(supertype).build() : supertype), true)));
        });
    }

    /**
     * Supplies fixed and lower-bounded array arguments followed by valid and invalid assignments for {@code N}.
     *
     * @return The element types of {@code A} and {@code N}, and the expected result.
     */
    static Stream<Arguments> testTypesSatisfyVariablesDependentListBoundsAccessOrder() {
        final Type array = TypeUtils.genericArrayType(TypeUtils.parameterize(List.class, String.class));
        return Stream.of(array, TypeUtils.wildcardType().withLowerBounds(array).build()).flatMap(element -> Stream.of(
                Arguments.of(element, Object.class, true),
                Arguments.of(element, String.class, false)));
    }

    /**
     * Supplies each declared wildcard and its explicit bound as inherited list elements.
     *
     * @return The variable to check, the candidate element type, the assignment for {@code X}, and the expected result.
     * @see WildcardUpperBounds.SecondList.ArrayAndListBounds
     */
    static Stream<Arguments> testTypesSatisfyVariablesDependentListBoundsInheritedArrayAndList() {
        final TypeVariable<?> x = WildcardUpperBounds.SecondList.class.getTypeParameters()[0];
        return Arrays.stream(WildcardUpperBounds.SecondList.ArrayAndListBounds.class.getTypeParameters()).flatMap(variable -> {
            final ParameterizedType bound = (ParameterizedType) variable.getBounds()[0];
            final WildcardType wildcard = (WildcardType) bound.getActualTypeArguments()[0];
            final Type[] lower = wildcard.getLowerBounds();
            final Type fixed = lower.length == 0 ? wildcard.getUpperBounds()[0] : lower[0];
            return Stream.of(fixed, wildcard).flatMap(element -> Stream.of(
                    Arguments.of(variable, element, x, true),
                    Arguments.of(variable, element, String.class, false)));
        });
    }

    /**
     * Supplies equivalent array representations inside an invariant list argument.
     *
     * <p>
     * Reflection represents {@code int[]} and {@code String[]} as classes. Commons Lang also supports a synthetic {@link GenericArrayType} for each.
     * Both representations denote the same array type, so switching between them must preserve the type argument of {@code List} (JLS 4.3.4 and 4.5.1).
     * </p>
     *
     * @return The variable to check, the assignment for {@code T}, the candidate element type, and the expected result.
     * @see TypeUtils#genericArrayType(Type)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.3.4">JLS 4.3.4, When Reference Types Are the Same</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     */
    static Stream<Arguments> testTypesSatisfyVariablesDependentListBoundsMixedArrays() {
        final TypeVariable<?>[] variables = DependentListBounds.class.getTypeParameters();
        return Stream.of(int[].class, String[].class).flatMap(array -> {
            final Type reflected = TypeUtils.parameterize(List.class, array);
            final Type synthetic = TypeUtils.parameterize(List.class, TypeUtils.genericArrayType(array.getComponentType()));
            return Stream.of(
                    Arguments.of(variables[1], reflected, TypeUtils.genericArrayType(synthetic), true),
                    Arguments.of(variables[1], synthetic, TypeUtils.genericArrayType(reflected), true),
                    Arguments.of(variables[2], reflected, listExtending(synthetic), true),
                    Arguments.of(variables[2], synthetic, listExtending(reflected), true));
        });
    }

    /**
     * Supplies fixed and lower-bounded wildcard arguments for {@code T = List}.
     * The synthetic {@code List[]} has a {@link Class} component, while {@code List<String>[]} has a {@link ParameterizedType} component.
     *
     * @return The element type of {@code A} and the expected result.
     * @see TypeUtils#genericArrayType(Type)
     */
    static Stream<Arguments> testTypesSatisfyVariablesDependentListBoundsRawArray() {
        final Type rawArray = TypeUtils.genericArrayType(List.class);
        final Type stringListArray = TypeUtils.genericArrayType(TypeUtils.parameterize(List.class, String.class));
        return Stream.of(
                Arguments.of(rawArray, true),
                Arguments.of(TypeUtils.wildcardType().withLowerBounds(rawArray).build(), true),
                Arguments.of(stringListArray, false),
                Arguments.of(TypeUtils.wildcardType().withLowerBounds(stringListArray).build(), false));
    }

    /**
     * Supplies concrete and wildcard candidates for the inherited array bound.
     *
     * @return The candidate element types and expected results.
     */
    static Stream<Arguments> testTypesSatisfyVariablesInheritedArrayLowerBoundMaximumDimensions() {
        final Type anyList = TypeUtils.parameterize(List.class, TypeUtils.WILDCARD_ALL);
        final Type stringArrays = TypeUtils.parameterize(List.class, String[].class);
        return Stream.of(
                Arguments.of(anyList, true),
                Arguments.of(stringArrays, false),
                Arguments.of(TypeUtils.wildcardType().withLowerBounds(anyList).build(), true),
                Arguments.of(TypeUtils.wildcardType().withLowerBounds(stringArrays).build(), false));
    }

    /**
     * Supplies inherited wildcard bounds for {@code A extends List<? super T[]>}.
     *
     * <p>
     * Both {@code S[]} and {@code ? super S[]} require {@code T[]} to be a subtype of {@code S[]} (JLS 4.5.1 and 4.10.3).
     * In the component types, {@code ? extends Number} contains {@code ? extends Integer}, whereas {@code ? super Integer}
     * contains {@code ? super Number}. Reversing either comparison fails even when a subclass passes its parameter unchanged.
     * </p>
     *
     * <p>
     * The capture of {@code ?} in {@code BoundedExtendsLists<?>} has upper bound {@code Number} (JLS 5.1.10).
     * In {@link FixedExtendsLists} and {@link FixedSuperLists}, the inherited element type is independent of the type parameter.
     * This remains true when a child passes a list containing a wildcard as the intermediate type argument (JLS 4.10.2).
     * </p>
     *
     * @return The variable {@code A}, the assignment for {@code T}, the candidate element type, and the expected result.
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.3">JLS 4.10.3, Subtyping among Array Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.10">JLS 5.1.10, Capture Conversion</a>
     */
    static Stream<Arguments> testTypesSatisfyVariablesInheritedArrayWildcardBounds() {
        final TypeVariable<?> variable = DependentListBounds.class.getTypeParameters()[1];
        final Type extendsInteger = TypeUtils.wildcardType().withUpperBounds(Integer.class).build();
        final Type extendsNumber = TypeUtils.wildcardType().withUpperBounds(Number.class).build();
        final Type superInteger = TypeUtils.wildcardType().withLowerBounds(Integer.class).build();
        final Type superNumber = TypeUtils.wildcardType().withLowerBounds(Number.class).build();
        final Type extendsIntegerLists = TypeUtils.genericArrayType(listExtending(TypeUtils.parameterize(List.class, extendsInteger)));
        final Type extendsNumberLists = TypeUtils.genericArrayType(listExtending(TypeUtils.parameterize(List.class, extendsNumber)));
        final Type superIntegerLists = TypeUtils.genericArrayType(listExtending(TypeUtils.parameterize(List.class, superInteger)));
        final Type superNumberLists = TypeUtils.genericArrayType(listExtending(TypeUtils.parameterize(List.class, superNumber)));
        final Type bounded = TypeUtils.parameterize(BoundedExtendsLists.class, TypeUtils.WILDCARD_ALL);
        return Stream.of(
                Arguments.of(variable, TypeUtils.parameterize(ExtendsLists.class, extendsInteger), extendsNumberLists, true),
                Arguments.of(variable, TypeUtils.parameterize(SuperLists.class, superNumber), superIntegerLists, true),
                Arguments.of(variable, TypeUtils.parameterize(ExtendsLists.class, extendsNumber),
                        TypeUtils.wildcardType().withLowerBounds(extendsIntegerLists).build(), false),
                Arguments.of(variable, TypeUtils.parameterize(SuperLists.class, superInteger),
                        TypeUtils.wildcardType().withLowerBounds(superNumberLists).build(), false),
                Arguments.of(variable, bounded, extendsNumberLists, true),
                Arguments.of(variable, bounded, TypeUtils.wildcardType().withLowerBounds(extendsNumberLists).build(), true),
                Arguments.of(variable, TypeUtils.parameterize(ExtendsListsChild.class, extendsNumber), extendsIntegerLists, false),
                Arguments.of(variable, TypeUtils.parameterize(SuperListsChild.class, superInteger), superNumberLists, false),
                Arguments.of(variable, TypeUtils.parameterize(FixedExtendsLists.class, extendsNumber), extendsIntegerLists, true),
                Arguments.of(variable, TypeUtils.parameterize(FixedSuperLists.class, superInteger), superNumberLists, true),
                Arguments.of(variable, TypeUtils.parameterize(FixedExtendsListsChild.class, extendsNumber), extendsIntegerLists, true),
                Arguments.of(variable, TypeUtils.parameterize(FixedSuperListsChild.class, superInteger), superNumberLists, true));
    }

    /**
     * Supplies assignments that introduce wildcards in an inherited type argument.
     *
     * <p>
     * For {@code ExtendsLists<? extends Number>}, the capture of the type argument for {@code E} has upper bound {@code Number}.
     * For {@code SuperLists<? super Integer>}, the capture of the type argument for {@code E} has lower bound {@code Integer} (JLS 5.1.10).
     * In the inherited list element type, the first capture need not be a subtype of {@code Integer}, and the second need not be
     * a supertype of {@code Number}. The corresponding {@code ? extends Integer} and {@code ? super Number} wildcards therefore
     * fail containment (JLS 4.5.1 and 4.10.2), so the array types also fail the lower bound on {@code A} (JLS 4.10.3).
     * </p>
     *
     * <p>
     * For {@code N extends List<? super List<? extends T>>}, both {@code List<List<? extends S>>} and
     * {@code List<? super List<? extends S>>} require {@code List<? extends T>} to be a subtype of {@code List<? extends S>}.
     * In both cases {@code T} must be a subtype of {@code S} (JLS 4.5.1 and 4.10.2), so the same two incompatible inherited bounds fail for {@code N}.
     * </p>
     *
     * <p>
     * For {@code ArrayValues<? super Number>}, the capture {@code C} is a supertype of {@code Number}, so {@code Integer[]} is a subtype of {@code C[]}
     * (JLS 4.10.3). The inherited {@code List<C[]>} therefore satisfies {@code List<? super Integer[]>}.
     * </p>
     *
     * <p>
     * For both {@code NumberLists<?>} and {@code NumberLists<? super Integer>}, the capture {@code C} retains the declared upper bound {@code Number}.
     * The inherited {@code List<List<C>>} therefore satisfies {@code List<? extends List<? extends Number>>} (JLS 4.10.2 and 5.1.10).
     * </p>
     *
     * @return The variable to check, the assignment for {@code T}, the candidate element type, and the expected result.
     * @see DependentListBounds
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.3">JLS 4.10.3, Subtyping among Array Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.10">JLS 5.1.10, Capture Conversion</a>
     */
    static Stream<Arguments> testTypesSatisfyVariablesInheritedDependentListBounds() {
        final TypeVariable<?>[] variables = DependentListBounds.class.getTypeParameters();
        final Type extendsNumber = TypeUtils.wildcardType().withUpperBounds(Number.class).build();
        final Type superInteger = TypeUtils.wildcardType().withLowerBounds(Integer.class).build();
        final Type upper = TypeUtils.parameterize(ExtendsLists.class, extendsNumber);
        final Type lower = TypeUtils.parameterize(SuperLists.class, superInteger);
        final Type arrays = TypeUtils.parameterize(ArrayValues.class, TypeUtils.wildcardType().withLowerBounds(Number.class).build());
        final Type integerArrays = TypeUtils.parameterize(List.class, TypeUtils.wildcardType().withLowerBounds(Integer[].class).build());
        final Type anyNumbers = TypeUtils.parameterize(NumberLists.class, TypeUtils.WILDCARD_ALL);
        final Type superIntegers = TypeUtils.parameterize(NumberLists.class, superInteger);
        final Type numbers = listExtending(listExtending(Number.class));
        final Type integers = listExtending(TypeUtils.parameterize(List.class, superInteger));
        final Type narrow = listExtending(listExtending(Integer.class));
        final Type wide = listExtending(TypeUtils.parameterize(List.class, TypeUtils.wildcardType().withLowerBounds(Number.class).build()));
        return Stream.of(
                Arguments.of(variables[1], upper, TypeUtils.genericArrayType(numbers), true),
                Arguments.of(variables[1], upper, TypeUtils.genericArrayType(narrow), false),
                Arguments.of(variables[1], lower, TypeUtils.genericArrayType(integers), true),
                Arguments.of(variables[1], lower, TypeUtils.genericArrayType(wide), false),
                Arguments.of(variables[2], upper, listExtending(numbers), true),
                Arguments.of(variables[2], upper, listExtending(narrow), false),
                Arguments.of(variables[2], upper, TypeUtils.wildcardType().withLowerBounds(listExtending(narrow)).build(), false),
                Arguments.of(variables[2], lower, listExtending(integers), true),
                Arguments.of(variables[2], lower, listExtending(wide), false),
                Arguments.of(variables[2], lower, TypeUtils.wildcardType().withLowerBounds(listExtending(wide)).build(), false),
                Arguments.of(variables[1], arrays, TypeUtils.genericArrayType(integerArrays), true),
                Arguments.of(variables[2], arrays, listExtending(integerArrays), true),
                Arguments.of(variables[1], anyNumbers, TypeUtils.genericArrayType(numbers), true),
                Arguments.of(variables[2], anyNumbers, listExtending(numbers), true),
                Arguments.of(variables[1], superIntegers, TypeUtils.genericArrayType(numbers), true),
                Arguments.of(variables[2], superIntegers, listExtending(numbers), true));
    }

    /**
     * Supplies both wildcard directions and both owner lookups for each operation that violates a loading constraint.
     *
     * @return The bound declaration, the class that triggers the lookup, and the owner lookup.
     */
    static Stream<Arguments> testTypesSatisfyVariablesLoaderConstraint() {
        return Stream.of(ChainedUpperBound.class, ChainedLowerBound.class).flatMap(declaration -> Stream.of(LoaderPlugin.class, LoaderToken.Child.class)
                .flatMap(qualifier -> Stream.of(OwnerLookup.DIRECT, OwnerLookup.NESTED).map(lookup -> Arguments.of(declaration, qualifier, lookup))));
    }

    /**
     * Supplies fixed and lower-bounded wildcard arguments for the nested types in {@link MappedRawLowerBounds}.
     *
     * @return The variable to check, the assignment for {@code T}, the candidate element type, and the expected result.
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     */
    static Stream<Arguments> testTypesSatisfyVariablesMappedRawLowerBounds() {
        final TypeVariable<?>[] variables = MappedRawLowerBounds.class.getTypeParameters();
        final Type raw = TypeUtils.wildcardType().withUpperBounds(List.class).build();
        final Type strings = TypeUtils.parameterize(List.class, String.class);
        final Type matching = TypeUtils.parameterize(Map.class, raw, raw);
        final Type conflicting = TypeUtils.parameterize(Map.class, raw, TypeUtils.wildcardType().withUpperBounds(strings).build());
        final Type inherited = listExtending(strings);
        final Type integers = TypeUtils.parameterize(List.class, Integer.class);
        final Type numbers = TypeUtils.parameterize(List.class, Number.class);
        final Type key = TypeUtils.wildcardType().withUpperBounds(integers).build();
        final Type numberValues = TypeUtils.parameterize(Map.class, key, TypeUtils.wildcardType().withUpperBounds(numbers).build());
        final Type subtypeValues = TypeUtils.parameterize(Map.class, key, TypeUtils.wildcardType().withUpperBounds(listExtending(Number.class)).build());
        return Stream.of(
                Arguments.of(variables[1], List.class, matching, true),
                Arguments.of(variables[1], List.class, TypeUtils.wildcardType().withLowerBounds(matching).build(), true),
                Arguments.of(variables[1], List.class, conflicting, false),
                Arguments.of(variables[1], List.class, TypeUtils.wildcardType().withLowerBounds(conflicting).build(), false),
                Arguments.of(variables[2], List.class, inherited, true),
                Arguments.of(variables[2], List.class, TypeUtils.wildcardType().withLowerBounds(inherited).build(), true),
                Arguments.of(variables[1], integers, numberValues, false),
                Arguments.of(variables[1], integers, TypeUtils.wildcardType().withLowerBounds(numberValues).build(), false),
                Arguments.of(variables[1], integers, subtypeValues, true),
                Arguments.of(variables[1], integers, TypeUtils.wildcardType().withLowerBounds(subtypeValues).build(), true));
    }

    /**
     * Supplies both wildcard directions and each owner lookup for a missing enclosing method or constructor.
     *
     * @return The bound declaration, the kind of enclosing executable, and the owner lookup.
     */
    static Stream<Arguments> testTypesSatisfyVariablesMissingEnclosingExecutable() {
        return Stream.of(ChainedUpperBound.class, ChainedLowerBound.class).flatMap(declaration -> Stream.of(Method.class, Constructor.class)
                .flatMap(executable -> Stream.of(OwnerLookup.values()).map(lookup -> Arguments.of(declaration, executable, lookup))));
    }

    /**
     * Supplies both missing executables, both positions of the lazy array component, and both argument forms.
     *
     * @return The executable kind, whether the source is lazy, and whether to use a lower-bounded wildcard.
     */
    static Stream<Arguments> testTypesSatisfyVariablesMissingEnclosingExecutableArray() {
        return Stream.of(Method.class, Constructor.class).flatMap(executable -> Stream.of(true, false).flatMap(lazySource -> Stream.of(
                Arguments.of(executable, lazySource, false),
                Arguments.of(executable, lazySource, true))));
    }

    /**
     * Supplies both missing executables and both argument forms for a lazy raw type lookup.
     *
     * @return The executable kind and whether to use a lower-bounded wildcard.
     */
    static Stream<Arguments> testTypesSatisfyVariablesMissingEnclosingExecutableRawType() {
        return Stream.of(Method.class, Constructor.class).flatMap(executable -> Stream.of(
                Arguments.of(executable, false),
                Arguments.of(executable, true)));
    }

    /**
     * Supplies explicit upper bounds for outer wildcards and the expected results after capture conversion.
     *
     * @return The type variable, the upper bound of its wildcard argument, and the expected result.
     */
    static Stream<Arguments> testTypesSatisfyVariablesOuterWildcardCapture() {
        final TypeVariable<?>[] variables = NestedWildcardBounds.class.getTypeParameters();
        final TypeVariable<?> lists = variables[1];
        final TypeVariable<?> nestedLists = variables[7];
        final TypeVariable<?>[] rawBounds = RawListBounds.class.getTypeParameters();
        final Type rawLists = TypeUtils.parameterize(List.class, List.class);
        final Type listOfIntegers = TypeUtils.parameterize(List.class, Integer.class);
        final Type genericRawOwner = TypeUtils.parameterize(GenericRawOuterChild.class, String.class);
        final Type integerList = TypeUtils.parameterizeWithOwner(TypeUtils.parameterize(Outer.class, String.class), Outer.IntegerList.class);
        return Stream.of(
                Arguments.of(lists, listExtending(List.class), true),
                Arguments.of(lists, listExtending(ArrayList.class), true),
                Arguments.of(lists, rawLists, false),
                Arguments.of(lists, TypeUtils.parameterize(List.class, ArrayList.class), false),
                Arguments.of(lists, TypeUtils.parameterize(WildcardUpperBounds.RawListsChild.class, Integer.class), true),
                Arguments.of(lists, Outer.ListMember.class, true),
                Arguments.of(lists, TypeUtils.parameterize(Outer.ListMember.class), true),
                Arguments.of(lists, TypeUtils.parameterizeWithOwner(RawOuterChild.class, Outer.ListMember.class), true),
                Arguments.of(lists, TypeUtils.parameterizeWithOwner(genericRawOwner, Outer.ListMember.class), true),
                Arguments.of(lists, TypeUtils.parameterize(List.class, Outer.IntegerList.class), false),
                Arguments.of(lists, TypeUtils.parameterize(List.class, integerList), true),
                Arguments.of(lists, listExtending(String.class), false),
                Arguments.of(rawBounds[0], TypeUtils.parameterize(List.class, listOfIntegers), false),
                Arguments.of(rawBounds[0], TypeUtils.parameterize(List.class, TypeUtils.wildcardType().withLowerBounds(listOfIntegers).build()), true),
                Arguments.of(rawBounds[1], listExtending(Map.class), true),
                Arguments.of(rawBounds[1], TypeUtils.parameterize(List.class, Map.class), false),
                Arguments.of(nestedLists, listExtending(listExtending(List.class)), true),
                Arguments.of(nestedLists, listExtending(TypeUtils.parameterize(List.class, listOfIntegers)), true),
                Arguments.of(nestedLists, listExtending(rawLists), false),
                Arguments.of(nestedLists, TypeUtils.parameterize(List.class, listExtending(listOfIntegers)), true),
                Arguments.of(nestedLists, TypeUtils.parameterize(List.class, listExtending(List.class)), false));
    }

    /**
     * Supplies both orders of a member with an unavailable owner and a raw or parameterized list.
     *
     * @return The owner lookup error, whether the member is the key, the other argument, and the expected result.
     */
    static Stream<Arguments> testTypesSatisfyVariablesOuterWildcardCaptureMap() {
        final Type integers = TypeUtils.parameterize(List.class, Integer.class);
        return Stream.of(NoClassDefFoundError.class, UnsupportedClassVersionError.class).flatMap(error -> Stream.of(
                Arguments.of(error, true, List.class, false),
                Arguments.of(error, false, List.class, false),
                Arguments.of(error, true, integers, true),
                Arguments.of(error, false, integers, true)));
    }

    /**
     * Pairs a hidden member with a raw or parameterized list in both map argument orders.
     *
     * @return The key type, value type, and expected result.
     * @throws IOException If reading the member class fails.
     * @throws ReflectiveOperationException If defining the hidden class fails.
     * @see #hiddenIntegerList()
     */
    static Stream<Arguments> testTypesSatisfyVariablesOuterWildcardCaptureMapHiddenMember() throws IOException, ReflectiveOperationException {
        final Class<?> member = hiddenIntegerList();
        final Type integers = TypeUtils.parameterize(List.class, Integer.class);
        return Stream.of(
                Arguments.of(member, List.class, false),
                Arguments.of(List.class, member, false),
                Arguments.of(member, integers, true),
                Arguments.of(integers, member, true));
    }

    /**
     * Supplies fixtures with a 256-dimensional array in a generic superinterface or superclass signature.
     *
     * <p>
     * The array occurs only in the {@code Signature} attribute (JVMS 4.7.9.1). Both fixtures load, but resolving all the type
     * arguments requires an array class beyond the 255 dimensions permitted by JVMS 4.3.2.
     * </p>
     *
     * @param tempDir The directory for compiling the fixtures.
     * @return The fixture, whether to resolve the target arguments lazily, and whether to use a lower-bounded wildcard.
     * @throws IOException If writing the source or reading a class file fails.
     * @see <a href="https://docs.oracle.com/javase/specs/jvms/se8/html/jvms-4.html#jvms-4.3.2">JVMS 4.3.2, Field Descriptors</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jvms/se8/html/jvms-4.html#jvms-4.7.9.1">JVMS 4.7.9.1, Signatures</a>
     */
    static Stream<Arguments> testTypesSatisfyVariablesOversizedArraySignature(@TempDir final Path tempDir) throws IOException {
        final JavaCompiler compiler = ToolProvider.getSystemJavaCompiler();
        assertNotNull(compiler, "A JDK compiler is required to create the array signatures");
        final Path source = tempDir.resolve("ArraySignatures.java");
        final String array = "String" + String.join("", Collections.nCopies(256, "[]"));
        final String code = "interface ViaInterface<E> extends java.util.List<String>, java.util.function.Function<E, " + array + "> {} "
                + "abstract class Base<E, F> extends java.util.AbstractList<E> {} "
                + "abstract class ViaSuperclass<E> extends Base<E, " + array + "> {}";
        Files.write(source, code.getBytes(StandardCharsets.UTF_8));
        assertEquals(0, compiler.run(null, null, null, "-proc:none", "-encoding", "UTF-8", "-d", tempDir.toString(), source.toString()));
        final FixtureClassLoader loader = new FixtureClassLoader();
        final Class<?> viaInterface = loader.define(Files.readAllBytes(tempDir.resolve("ViaInterface.class")));
        loader.define(Files.readAllBytes(tempDir.resolve("Base.class")));
        final Class<?> viaSuperclass = loader.define(Files.readAllBytes(tempDir.resolve("ViaSuperclass.class")));
        return Stream.of(false, true).flatMap(wildcard -> Stream.of(
                Arguments.of(viaInterface, false, wildcard),
                Arguments.of(viaSuperclass, false, wildcard),
                Arguments.of(viaInterface, true, wildcard)));
    }

    /**
     * Supplies list element types for the wildcard bounds in {@link RawListBounds}.
     *
     * @return The type variable, candidate element type, and expected result.
     */
    static Stream<Arguments> testTypesSatisfyVariablesRawListInWildcardBounds() {
        final TypeVariable<?>[] variables = RawListBounds.class.getTypeParameters();
        final Type integers = TypeUtils.parameterize(List.class, Integer.class);
        final Type map = TypeUtils.parameterize(Map.class, String.class, List.class);
        return Stream.of(
                Arguments.of(variables[0], integers, false),
                Arguments.of(variables[0], List.class, true),
                Arguments.of(variables[0], TypeUtils.parameterize(Collection.class, Integer.class), false),
                Arguments.of(variables[0], Collection.class, true),
                Arguments.of(variables[0], TypeUtils.wildcardType().withLowerBounds(integers).build(), false),
                Arguments.of(variables[0], TypeUtils.wildcardType().withLowerBounds(Collection.class).build(), true),
                Arguments.of(variables[1], Map.class, false),
                Arguments.of(variables[1], map, true));
    }

    /**
     * Supplies both type argument resolution failures for fixed and lower-bounded wildcard arguments.
     *
     * @return The exception class and whether to use a wildcard.
     * @see ParameterizedType#getActualTypeArguments()
     */
    static Stream<Arguments> testTypesSatisfyVariablesRawLowerBoundUnresolvedArguments() {
        return Stream.of(TypeNotPresentException.class, MalformedParameterizedTypeException.class).flatMap(failure -> Stream.of(
                Arguments.of(failure, false),
                Arguments.of(failure, true)));
    }

    /**
     * Supplies declaring-class lookup failures for both directions of a class wildcard bound.
     *
     * @return The declaring-class failure and whether to test the upper wildcard bound.
     * @see #testTypesSatisfyVariablesSwappedClassWildcardUnavailableOwner(Class, boolean)
     */
    static Stream<Arguments> testTypesSatisfyVariablesSwappedClassWildcardUnavailableOwner() {
        return Stream.of(NoClassDefFoundError.class, IncompatibleClassChangeError.class, UnsupportedClassVersionError.class)
                .flatMap(error -> Stream.of(Arguments.of(error, true), Arguments.of(error, false)));
    }

    /**
     * Supplies each declaring-class failure for a member class and its subclass.
     *
     * @return The lookup error and whether the candidate inherits from the member.
     * @see #testTypesSatisfyVariablesSwappedListBoundClassUnavailableOwner(Class, boolean)
     */
    static Stream<Arguments> testTypesSatisfyVariablesSwappedListBoundClassUnavailableOwner() {
        return Stream.of(NoClassDefFoundError.class, IncompatibleClassChangeError.class)
                .flatMap(error -> Stream.of(Arguments.of(error, false), Arguments.of(error, true)));
    }

    /**
     * Supplies direct map arguments for repeated-variable and fixed-key bounds after swapping variables.
     *
     * @return The bounded variable, the variable swapped with {@code F}, the candidate map, and the expected result.
     * @see SwappedMapBounds
     * @see #testTypesSatisfyVariablesSwappedMapBoundDirect(TypeVariable, TypeVariable, Type, boolean)
     */
    static Stream<Arguments> testTypesSatisfyVariablesSwappedMapBoundDirect() {
        final TypeVariable<?>[] variables = SwappedMapBounds.class.getTypeParameters();
        final TypeVariable<?>[] parameters = Map.class.getTypeParameters();
        final TypeVariable<?> k = parameters[0];
        final TypeVariable<?> v = parameters[1];
        return Stream.of(
                Arguments.of(variables[2], v, TypeUtils.parameterize(Map.class, v, v), true),
                Arguments.of(variables[2], v, TypeUtils.parameterize(Map.class, v, k), false),
                Arguments.of(variables[2], v, TypeUtils.parameterize(Map.class, k, v), false),
                Arguments.of(variables[2], v, TypeUtils.parameterize(Map.class, k, k), false),
                Arguments.of(variables[1], k, TypeUtils.parameterize(Map.class, String.class, k), true));
    }

    /**
     * Supplies direct, inherited and raw candidates for the repeated pair bound in both assignment orders.
     *
     * @return The candidate for {@code R} and whether to assign {@code Q} first.
     * @see RestrictedPairBounds
     * @see #testTypesSatisfyVariablesDirectPairIndependentBounds(Type, boolean)
     */
    static Stream<Arguments> testTypesSatisfyVariablesDirectPairIndependentBounds() {
        final TypeVariable<?> b = DirectPair.class.getTypeParameters()[1];
        return Stream.of(TypeUtils.parameterize(DirectPair.class, b, b), TypeUtils.parameterize(InheritedPair.class, b, b), DirectPair.class)
                .flatMap(candidate -> Stream.of(Arguments.of(candidate, true), Arguments.of(candidate, false)));
    }

    /**
     * Supplies matching and mismatching arguments for a repeated pair bound after swapping either pair parameter.
     *
     * @return The parameter swapped with {@code F}, both candidate arguments, and the expected result.
     * @see DirectPairBounds
     * @see #testTypesSatisfyVariablesDirectPairRepeatedArguments(TypeVariable, Type, Type, boolean)
     */
    static Stream<Arguments> testTypesSatisfyVariablesDirectPairRepeatedArguments() {
        final TypeVariable<?>[] parameters = DirectPair.class.getTypeParameters();
        final TypeVariable<?> a = parameters[0];
        final TypeVariable<?> b = parameters[1];
        return Stream.of(
                Arguments.of(a, a, a, true),
                Arguments.of(a, a, b, false),
                Arguments.of(a, b, a, false),
                Arguments.of(a, b, b, false),
                Arguments.of(b, a, a, false),
                Arguments.of(b, a, b, false),
                Arguments.of(b, b, b, true),
                Arguments.of(b, b, String.class, false));
    }

    /**
     * Supplies candidates whose direct map supertype preserves or duplicates arguments.
     *
     * @return The variable swapped with {@code F}, the candidate map and whether it satisfies the repeated bound.
     * @see SwappedMapBounds
     * @see DuplicatedMapArguments
     * @see #testTypesSatisfyVariablesSwappedMapBoundDirectParent(TypeVariable, Type, boolean)
     */
    static Stream<Arguments> testTypesSatisfyVariablesSwappedMapBoundDirectParent() {
        final TypeVariable<?>[] parameters = Map.class.getTypeParameters();
        final TypeVariable<?> k = parameters[0];
        final TypeVariable<?> v = parameters[1];
        return Stream.of(
                Arguments.of(v, TypeUtils.parameterize(HashMap.class, v, v), true),
                Arguments.of(v, TypeUtils.parameterize(HashMap.class, v, String.class), false),
                Arguments.of(v, TypeUtils.parameterize(HashMap.class, k, v), false),
                Arguments.of(v, TypeUtils.parameterize(HashMap.class, k, k), false),
                Arguments.of(v, TypeUtils.parameterize(DuplicatedMapArguments.class, String.class, v), true),
                Arguments.of(k, TypeUtils.parameterize(HashMap.class, k, k), true),
                Arguments.of(k, TypeUtils.parameterize(HashMap.class, k, String.class), false));
    }

    /**
     * Supplies member types that inherit their map value type from a parameterized owner.
     *
     * @return The key parameter of {@link Map} and the candidate map type.
     * @see SwappedMapOwner
     * @see TypeUtils#parameterizeWithOwner(Type, Class, Type...)
     */
    static Stream<Arguments> testTypesSatisfyVariablesSwappedMapBoundOwner() {
        final TypeVariable<?> k = Map.class.getTypeParameters()[0];
        final Type owner = TypeUtils.parameterize(SwappedMapOwner.class, Object.class, k);
        return Stream.of(
                Arguments.of(k, TypeUtils.parameterizeWithOwner(owner, SwappedMapOwner.Child.class, String.class)),
                Arguments.of(k, TypeUtils.parameterizeWithOwner(owner, SwappedMapOwner.Simple.class)));
    }

    /**
     * Supplies upper and lower wildcard bounds for members inherited through different declaring classes of {@code Child}.
     *
     * <p>
     * Raw {@code Bridge} inherits {@code Child} from {@code Fixed}. Erasure leaves {@code Fixed} unchanged,
     * so {@code Bridge.Child.Inner} and {@code Bridge.Child.Child.Inner} both denote {@code Outer<String>.Inner}
     * (JLS 4.6, 4.8 and 8.5). Neither admits raw {@code Outer.Inner} as a subtype (JLS 4.10.2 and 5.1.9).
     * </p>
     *
     * <p>
     * {@code Outer.Inner} declares no type parameters and is a non-static member of raw {@code Outer}.
     * Consequently, {@code Outer.Inner.Child.Inner} and {@code Outer.Inner.Child.Child.Inner} both denote raw
     * {@code Outer.Inner} (JLS 4.8).
     * </p>
     *
     * @return The declaration, the assignment for {@code T}, the candidate list element type, and the expected result.
     * @see TypeUtils#parameterizeWithOwner(Type, Class, Type...)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.6">JLS 4.6, Type Erasure</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.8">JLS 4.8, Raw Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.9">JLS 5.1.9, Unchecked Conversion</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-8.html#jls-8.5">JLS 8.5, Member Type Declarations</a>
     */
    static Stream<Arguments> testTypesSatisfyVariablesSyntheticDeclaringClass() {
        final Type fixedChild = TypeUtils.parameterizeWithOwner(Bridge.class, Fixed.Child.class);
        final Type fixed = TypeUtils.parameterizeWithOwner(fixedChild, Outer.Inner.class);
        final Type fixedRepeated = TypeUtils.parameterizeWithOwner(TypeUtils.parameterizeWithOwner(fixedChild, Outer.Child.class), Outer.Inner.class);
        final Type rawChild = TypeUtils.parameterize(Outer.Inner.Child.class);
        final Type raw = TypeUtils.parameterizeWithOwner(rawChild, Outer.Inner.class);
        final Type rawRepeated = TypeUtils.parameterizeWithOwner(TypeUtils.parameterizeWithOwner(rawChild, Outer.Child.class), Outer.Inner.class);
        return Stream.of(
                Arguments.of(ChainedUpperBound.class, fixed, Outer.Inner.class, false),
                Arguments.of(ChainedUpperBound.class, fixedRepeated, Outer.Inner.class, false),
                Arguments.of(ChainedUpperBound.class, raw, Outer.Inner.class, true),
                Arguments.of(ChainedUpperBound.class, rawRepeated, Outer.Inner.class, true),
                Arguments.of(ChainedLowerBound.class, Outer.Inner.class, fixed, false),
                Arguments.of(ChainedLowerBound.class, Outer.Inner.class, fixedRepeated, false),
                Arguments.of(ChainedLowerBound.class, Outer.Inner.class, raw, true),
                Arguments.of(ChainedLowerBound.class, Outer.Inner.class, rawRepeated, true));
    }

    /**
     * Supplies upper and lower wildcard bounds for members inherited from raw and parameterized superclasses.
     *
     * <p>
     * {@code RawOuterChild.Inner} and {@code GenericRawOuterChild<String>.Inner} both denote raw {@code Outer.Inner} (JLS 4.8 and 8.5).
     * Using {@code GenericOuterChild} or {@code Outer.Child} raw also erases its superclass, even when a synthetic
     * {@link ParameterizedType} represents {@code Outer.Child} with a raw enclosing {@code Outer} (JLS 4.8).
     * In {@code Outer.Child.Child.Inner}, the first {@code Child} inherits the second from raw {@code Outer},
     * so {@code Inner} remains raw. In {@code Outer<String>.Child.Child.Inner}, both occurrences of
     * {@code Child} have {@code Outer<String>} as their superclass (JLS 4.5.2, 4.8 and 8.5).
     * </p>
     *
     * <p>
     * {@code StringOuterChild.Inner} and {@code GenericOuterChild<String>.Inner} both denote {@code Outer<String>.Inner} (JLS 4.5.2).
     * Neither accepts raw {@code Outer.Inner} as a subtype. The same distinction applies to {@code Inner.Deep} (JLS 4.10.2 and 5.1.9).
     * Reflection reports the declaring class, so the tests use {@link TypeUtils#parameterizeWithOwner(Type, Class, Type...)} to retain the subclass.
     * </p>
     *
     * @return The declaration, the assignment for {@code T}, the candidate list element type, and the expected result.
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.2">JLS 4.5.2, Members and Constructors of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.8">JLS 4.8, Raw Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.9">JLS 5.1.9, Unchecked Conversion</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-8.html#jls-8.5">JLS 8.5, Member Type Declarations</a>
     */
    static Stream<Arguments> testTypesSatisfyVariablesSyntheticInheritedOwner() {
        final Type raw = TypeUtils.parameterizeWithOwner(RawOuterChild.class, Outer.Inner.class);
        final Type genericRaw = TypeUtils.parameterizeWithOwner(TypeUtils.parameterize(GenericRawOuterChild.class, String.class), Outer.Inner.class);
        final Type rawChild = TypeUtils.parameterizeWithOwner(GenericOuterChild.class, Outer.Inner.class);
        final Type rawQualifier = TypeUtils.parameterize(Outer.Child.class);
        final Type rawNested = TypeUtils.parameterizeWithOwner(rawQualifier, Outer.Inner.class);
        final Type rawRepeated = TypeUtils.parameterizeWithOwner(TypeUtils.parameterizeWithOwner(rawQualifier, Outer.Child.class), Outer.Inner.class);
        final Type deepRaw = TypeUtils.parameterizeWithOwner(raw, Outer.Inner.Deep.class);
        final Type strings = TypeUtils.parameterize(Outer.class, String.class);
        final Type declared = TypeUtils.parameterizeWithOwner(strings, Outer.Inner.class);
        final Type inherited = TypeUtils.parameterizeWithOwner(StringOuterChild.class, Outer.Inner.class);
        final Type genericInherited = TypeUtils.parameterizeWithOwner(TypeUtils.parameterize(GenericOuterChild.class, String.class), Outer.Inner.class);
        final Type qualifier = TypeUtils.parameterizeWithOwner(strings, Outer.Child.class);
        final Type nested = TypeUtils.parameterizeWithOwner(qualifier, Outer.Inner.class);
        final Type repeated = TypeUtils.parameterizeWithOwner(TypeUtils.parameterizeWithOwner(qualifier, Outer.Child.class), Outer.Inner.class);
        final Type synthetic = TypeUtils.parameterizeWithOwner(TypeUtils.parameterize(StringOuterChild.class), Outer.Inner.class);
        final Type deepDeclared = TypeUtils.parameterizeWithOwner(declared, Outer.Inner.Deep.class);
        final Type deepInherited = TypeUtils.parameterizeWithOwner(inherited, Outer.Inner.Deep.class);
        return Stream.of(
                Arguments.of(ChainedUpperBound.class, raw, Outer.Inner.class, true),
                Arguments.of(ChainedUpperBound.class, genericRaw, Outer.Inner.class, true),
                Arguments.of(ChainedUpperBound.class, rawChild, Outer.Inner.class, true),
                Arguments.of(ChainedUpperBound.class, rawNested, Outer.Inner.class, true),
                Arguments.of(ChainedUpperBound.class, rawRepeated, Outer.Inner.class, true),
                Arguments.of(ChainedUpperBound.class, deepRaw, Outer.Inner.Deep.class, true),
                Arguments.of(ChainedUpperBound.class, inherited, Outer.Inner.class, false),
                Arguments.of(ChainedUpperBound.class, genericInherited, Outer.Inner.class, false),
                Arguments.of(ChainedUpperBound.class, nested, Outer.Inner.class, false),
                Arguments.of(ChainedUpperBound.class, repeated, Outer.Inner.class, false),
                Arguments.of(ChainedUpperBound.class, deepInherited, Outer.Inner.Deep.class, false),
                Arguments.of(ChainedLowerBound.class, Outer.Inner.class, raw, true),
                Arguments.of(ChainedLowerBound.class, Outer.Inner.class, genericRaw, true),
                Arguments.of(ChainedLowerBound.class, Outer.Inner.class, rawChild, true),
                Arguments.of(ChainedLowerBound.class, Outer.Inner.class, rawNested, true),
                Arguments.of(ChainedLowerBound.class, Outer.Inner.class, rawRepeated, true),
                Arguments.of(ChainedLowerBound.class, Outer.Inner.Deep.class, deepRaw, true),
                Arguments.of(ChainedLowerBound.class, Outer.Inner.class, inherited, false),
                Arguments.of(ChainedLowerBound.class, Outer.Inner.class, genericInherited, false),
                Arguments.of(ChainedLowerBound.class, Outer.Inner.class, nested, false),
                Arguments.of(ChainedLowerBound.class, Outer.Inner.class, repeated, false),
                Arguments.of(ChainedLowerBound.class, Outer.Inner.Deep.class, deepInherited, false),
                Arguments.of(ChainedUpperBound.class, declared, inherited, true),
                Arguments.of(ChainedLowerBound.class, inherited, declared, true),
                Arguments.of(ChainedUpperBound.class, declared, synthetic, true),
                Arguments.of(ChainedLowerBound.class, synthetic, declared, true),
                Arguments.of(ChainedUpperBound.class, deepDeclared, deepInherited, true),
                Arguments.of(ChainedLowerBound.class, deepInherited, deepDeclared, true));
    }

    /**
     * Supplies mapped wildcard bounds and candidate list elements using both a class and a synthetic representation of a non-generic type.
     *
     * @return The declaration, the assignment for {@code T}, the candidate list element type, and the expected result.
     */
    static Stream<Arguments> testTypesSatisfyVariablesSyntheticNonGenericType() {
        final Type string = TypeUtils.parameterize(String.class);
        final Type chars = TypeUtils.parameterize(CharSequence.class);
        final Type serializable = TypeUtils.parameterize(Serializable.class);
        final Type charSequences = TypeUtils.genericArrayType(chars);
        return Stream.of(
                Arguments.of(ChainedUpperBound.class, string, String.class, true),
                Arguments.of(ChainedUpperBound.class, chars, String.class, true),
                Arguments.of(ChainedUpperBound.class, chars, Integer.class, false),
                Arguments.of(ChainedUpperBound.class, serializable, ArrayList.class, true),
                Arguments.of(ChainedUpperBound.class, chars, ArrayList.class, false),
                Arguments.of(ChainedLowerBound.class, String.class, string, true),
                Arguments.of(ChainedLowerBound.class, String.class, chars, true),
                Arguments.of(ChainedLowerBound.class, Integer.class, chars, false),
                Arguments.of(ChainedLowerBound.class, ArrayList.class, serializable, true),
                Arguments.of(ChainedLowerBound.class, ArrayList.class, chars, false),
                Arguments.of(ChainedLowerBound.class, String[].class, charSequences, true),
                Arguments.of(ChainedLowerBound.class, Integer[].class, charSequences, false));
    }

    /**
     * Supplies wildcard bounds and list elements for non-generic member classes with raw or parameterized owners.
     *
     * <p>
     * Both the class literal and the synthetic type with a raw owner represent {@code Outer.Inner}. Neither supplies the owner
     * argument required by {@code Outer<String>.Inner}. The same distinction applies one level deeper to {@code Inner.Deep}.
     * </p>
     *
     * <p>
     * Java source must refer to {@code GenericNumberOwner.StaticMember} without parameterizing its owner (JLS 4.5.2).
     * Commons Lang can supply a parameterized owner synthetically, but its type argument does not affect the static member (JLS 4.8).
     * </p>
     *
     * @return The declaration, the assignment for {@code T}, the candidate list element type, and the expected result.
     * @see TypeUtils#parameterizeWithOwner(Type, Class, Type...)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.2">JLS 4.5.2, Members and Constructors of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.8">JLS 4.8, Raw Types</a>
     */
    static Stream<Arguments> testTypesSatisfyVariablesSyntheticRawOwner() {
        final Type raw = TypeUtils.parameterize(Outer.Inner.class);
        final Type deep = TypeUtils.parameterizeWithOwner(raw, Outer.Inner.Deep.class);
        final Type strings = TypeUtils.parameterizeWithOwner(TypeUtils.parameterize(Outer.class, String.class), Outer.Inner.class);
        final Type deepStrings = TypeUtils.parameterizeWithOwner(strings, Outer.Inner.Deep.class);
        final Type integers = TypeUtils.parameterizeWithOwner(TypeUtils.parameterize(Outer.class, Integer.class), Outer.Inner.class);
        final Type staticMember = TypeUtils.parameterizeWithOwner(TypeUtils.parameterize(GenericNumberOwner.class, String.class),
                GenericNumberOwner.StaticMember.class);
        return Stream.of(
                Arguments.of(ChainedUpperBound.class, raw, Outer.Inner.class, true),
                Arguments.of(ChainedUpperBound.class, deep, Outer.Inner.Deep.class, true),
                Arguments.of(ChainedUpperBound.class, raw, strings, true),
                Arguments.of(ChainedUpperBound.class, staticMember, GenericNumberOwner.StaticMember.class, true),
                Arguments.of(ChainedUpperBound.class, raw, String.class, false),
                Arguments.of(ChainedUpperBound.class, strings, Outer.Inner.class, false),
                Arguments.of(ChainedUpperBound.class, deepStrings, Outer.Inner.Deep.class, false),
                Arguments.of(ChainedUpperBound.class, strings, raw, false),
                Arguments.of(ChainedUpperBound.class, deepStrings, deep, false),
                Arguments.of(ChainedUpperBound.class, strings, integers, false),
                Arguments.of(ChainedLowerBound.class, Outer.Inner.class, raw, true),
                Arguments.of(ChainedLowerBound.class, Outer.Inner.Deep.class, deep, true),
                Arguments.of(ChainedLowerBound.class, strings, raw, true),
                Arguments.of(ChainedLowerBound.class, GenericNumberOwner.StaticMember.class, staticMember, true),
                Arguments.of(ChainedLowerBound.class, String.class, raw, false),
                Arguments.of(ChainedLowerBound.class, Outer.Inner.class, strings, false),
                Arguments.of(ChainedLowerBound.class, Outer.Inner.Deep.class, deepStrings, false),
                Arguments.of(ChainedLowerBound.class, raw, strings, false),
                Arguments.of(ChainedLowerBound.class, deep, deepStrings, false),
                Arguments.of(ChainedLowerBound.class, integers, strings, false));
    }

    /**
     * Supplies both wildcard directions for inherited members qualified by type variables with resolvable bounds.
     * A type variable has the members of its bound (JLS 4.4). For {@code W extends Outer<String>} and {@code X extends W},
     * both {@code W.Child.Inner} and {@code X.Child.Inner} denote {@code Outer<String>.Inner} (JLS 4.5.2 and 8.5).
     * For {@code R extends Outer} and {@code S extends R}, {@code Child} inherits from raw {@code Outer}, so
     * {@code R.Child.Inner} and {@code S.Child.Inner} both denote raw {@code Outer.Inner} (JLS 4.8).
     *
     * @return The declaration, the assignment for {@code T}, the candidate list element type, and the expected result.
     * @see OwnerBounds
     * @see TypeUtils#parameterizeWithOwner(Type, Class, Type...)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.4">JLS 4.4, Type Variables</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.2">JLS 4.5.2, Members and Constructors of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.8">JLS 4.8, Raw Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-8.html#jls-8.5">JLS 8.5, Member Type Declarations</a>
     */
    static Stream<Arguments> testTypesSatisfyVariablesSyntheticTypeVariableOwner() {
        final Type[] members = Arrays.stream(OwnerBounds.class.getTypeParameters())
                .map(variable -> TypeUtils.parameterizeWithOwner(variable, Outer.Child.class))
                .map(child -> TypeUtils.parameterizeWithOwner(child, Outer.Inner.class))
                .toArray(Type[]::new);
        return Stream.of(
                Arguments.of(ChainedUpperBound.class, members[0], Outer.Inner.class, false),
                Arguments.of(ChainedUpperBound.class, members[1], Outer.Inner.class, false),
                Arguments.of(ChainedUpperBound.class, members[2], Outer.Inner.class, true),
                Arguments.of(ChainedUpperBound.class, members[3], Outer.Inner.class, true),
                Arguments.of(ChainedLowerBound.class, Outer.Inner.class, members[0], false),
                Arguments.of(ChainedLowerBound.class, Outer.Inner.class, members[1], false),
                Arguments.of(ChainedLowerBound.class, Outer.Inner.class, members[2], true),
                Arguments.of(ChainedLowerBound.class, Outer.Inner.class, members[3], true));
    }

    /**
     * Supplies both owner lookup failures for each wildcard direction.
     *
     * @return The declaration and the exception type thrown by the owner lookup.
     * @see ParameterizedType#getOwnerType()
     */
    static Stream<Arguments> testTypesSatisfyVariablesUnresolvedOwner() {
        return Stream.of(ChainedUpperBound.class, ChainedLowerBound.class).flatMap(declaration -> Stream.of(
                Arguments.of(declaration, TypeNotPresentException.class),
                Arguments.of(declaration, MalformedParameterizedTypeException.class)));
    }

    static Stream<Type> testTypeToString() {
        // @formatter:off
        return Stream.of(Comparator.class, Comparable.class, ArrayList.class, HashMap.class)
                .flatMap(cls -> Stream.of(cls.getDeclaredMethods()))
                .flatMap(m ->
                    Stream.concat(Stream.of(m.getGenericExceptionTypes()),
                    Stream.concat(Stream.of(m.getGenericParameterTypes()),
                    Stream.concat(Stream.of(m.getGenericReturnType()), Stream.of(m.getTypeParameters())))));
        // @formatter:on
    }

    /**
     * Reports a successful check to the parent JVM in UTF-8 regardless of the child JVM's output encoding.
     *
     * @param args The arguments passed to the child JVM.
     * @see #assertChildJvm(Class, Path, String...)
     */
    private static void writeSuccessMarker(final String[] args) {
        final byte[] marker = ("Checked " + String.join(" ", args)).getBytes(StandardCharsets.UTF_8);
        System.out.write(marker, 0, marker.length);
        System.out.flush();
    }

    public The<String, String> da;

    public That<String, String> dat;

    public TypeUtilsTest<String>.That<String, String> dat2;

    public TypeUtilsTest<Number>.That<String, String> dat3;

    public Thing ding;

    public This<String, String> dis;

    public Comparable<? extends Integer>[] intWildcardComparable;

    public Iterable<? extends Map<Integer, ? extends Collection<?>>> iterable;

    public TypeUtilsTest<String>.Tester tester;

    public Tester tester2;

    public Other<String> uhder;

    /** The inner class is used as a return type from a method. */
    private <U> MyInnerClass<U> aMethod() {
        return null;
    }

    @Test
    void test_LANG_1114() throws NoSuchFieldException {
        final Type nonWildcardType = getClass().getDeclaredField("wildcardComparable").getGenericType();
        final Type wildcardType = ((ParameterizedType) nonWildcardType).getActualTypeArguments()[0];

        assertFalse(TypeUtils.equals(wildcardType, nonWildcardType));
        assertFalse(TypeUtils.equals(nonWildcardType, wildcardType));
    }

    @Test
    void test_LANG_1190() throws NoSuchMethodException {
        final Type fromType = ClassWithSuperClassWithGenericType.class.getDeclaredMethod("methodWithGenericReturnType").getGenericReturnType();
        final Type failingToType = TypeUtils.wildcardType().withLowerBounds(ClassWithSuperClassWithGenericType.class).build();

        assertTrue(TypeUtils.isAssignable(fromType, failingToType));
    }

    @Test
    void test_LANG_1348() throws NoSuchMethodException {
        final Method method = Enum.class.getMethod("valueOf", Class.class, String.class);
        assertEquals("T extends java.lang.Enum<T>", TypeUtils.toString(method.getGenericReturnType()));
    }

    @Test
    void test_LANG_1524() {
        assertEquals("AAAAClass(cycle).BBBBClass.CCCClass", TypeUtils.toString(AAAAClass.BBBBClass.CCCClass.class));
        assertEquals("AAAAClass(cycle).BBBBClass", TypeUtils.toString(AAAAClass.BBBBClass.class));
        assertEquals("AAAAClass(cycle)", TypeUtils.toString(AAAAClass.class));
    }

    /**
     * Tests https://issues.apache.org/jira/projects/LANG/issues/LANG-1698
     *
     * <pre>{@code
     * java.lang.StackOverflowError
    at org.apache.commons.lang3.reflect.TypeUtils.typeVariableToString(TypeUtils.java:1785)
    at org.apache.commons.lang3.reflect.TypeUtils.toString(TypeUtils.java:1737)
    at org.apache.commons.lang3.reflect.TypeUtils.toString(TypeUtils.java:1714)
    at org.apache.commons.lang3.reflect.TypeUtils.appendAllTo(TypeUtils.java:302)
    at org.apache.commons.lang3.reflect.TypeUtils.wildcardTypeToString(TypeUtils.java:1902)
    at org.apache.commons.lang3.reflect.TypeUtils.toString(TypeUtils.java:1734)
    at org.apache.commons.lang3.reflect.TypeUtils.toString(TypeUtils.java:1714)
    at org.apache.commons.lang3.reflect.TypeUtils.appendAllTo(TypeUtils.java:302)
    at org.apache.commons.lang3.reflect.TypeUtils.parameterizedTypeToString(TypeUtils.java:1604)
    at org.apache.commons.lang3.reflect.TypeUtils.toString(TypeUtils.java:1731)
    at org.apache.commons.lang3.reflect.TypeUtils.toString(TypeUtils.java:1714)
    at org.apache.commons.lang3.reflect.TypeUtils.appendAllTo(TypeUtils.java:302)
    at org.apache.commons.lang3.reflect.TypeUtils.typeVariableToString(TypeUtils.java:1789)
     * }
     * </pre>
     */
    @Test
    void test_LANG_1698() {
        final ParameterizedType comparing = (ParameterizedType) Arrays.stream(Comparator.class.getDeclaredMethods())
                .filter(k -> k.getName().equals("comparing")).findFirst()
                .orElse(Comparator.class.getDeclaredMethods()[0]).getGenericParameterTypes()[0];
        final String typeName = TypeUtils
                .parameterize((Class<?>) comparing.getRawType(), comparing.getActualTypeArguments()).getTypeName();
        assertEquals("java.util.function.Function<? super T, ? extends U>", typeName);
    }

    /**
     * Tests that a parameterized type with a nested generic argument is correctly
     * evaluated for assignability to a wildcard lower-bounded type.
     *
     * @see <a href="https://issues.apache.org/jira/browse/LANG-1700">LANG-1700</a>
     */
    @Test
    public void test_LANG_1700() {
        final ParameterizedType from = TypeUtils.parameterize(LexOrdering.class, MyNonTransientException.class);
        // MyComparator<? super MyNonTransientException>
        final ParameterizedType to = TypeUtils.parameterize(MyComparator.class,
                TypeUtils.wildcardType().withLowerBounds(MyNonTransientException.class).build());
        // This is MyComparator<Iterable<MyNonTransientException>>
        // It should NOT be assignable to MyComparator<? super MyNonTransientException>
        // because Iterable<MyNonTransientException> is NOT a supertype of MyNonTransientException
        assertFalse(TypeUtils.isAssignable(from, to),
                () -> String.format("Type %s should not be assignable to %s", TypeUtils.toString(from), TypeUtils.toString(to)));
    }

    @Test
    void test_LANG_1702() throws NoSuchMethodException, SecurityException {
        final Type type = TypeUtilsTest.class.getDeclaredMethod("aMethod").getGenericReturnType();

        // any map will do
        final Map<TypeVariable<?>, Type> typeArguments = Collections.emptyMap();

        // this fails with a stack overflow
        final Type unrolledType = TypeUtils.unrollVariables(typeArguments, type);
    }

    @Test
    void testBoundedGenericArrayTypeToString() {
        final TypeVariable<?> t = DependentBounds.class.getTypeParameters()[0];
        final GenericArrayType gat = TypeUtils.genericArrayType(t);
        assertEquals("T[]", TypeUtils.toString(gat));
    }

    @Test
    void testBoundedParameterizedTypeArgumentToString() {
        final TypeVariable<?> t = DependentBounds.class.getTypeParameters()[0];
        final ParameterizedType pt = TypeUtils.parameterize(List.class, t);
        assertEquals("java.util.List<T>", TypeUtils.toString(pt));
    }

    @Test
    void testContainsTypeVariables() throws NoSuchMethodException {
        assertFalse(TypeUtils.containsTypeVariables(Test1.class.getMethod("m0").getGenericReturnType()));
        assertFalse(TypeUtils.containsTypeVariables(Test1.class.getMethod("m1").getGenericReturnType()));
        assertTrue(TypeUtils.containsTypeVariables(Test1.class.getMethod("m2").getGenericReturnType()));
        assertTrue(TypeUtils.containsTypeVariables(Test1.class.getMethod("m3").getGenericReturnType()));
        assertTrue(TypeUtils.containsTypeVariables(Test1.class.getMethod("m4").getGenericReturnType()));
        assertFalse(TypeUtils.containsTypeVariables(Test1.class.getMethod("m5").getGenericReturnType()));
        assertFalse(TypeUtils.containsTypeVariables(Test1.class.getMethod("m6").getGenericReturnType()));
        assertFalse(TypeUtils.containsTypeVariables(Test1.class.getMethod("m7").getGenericReturnType()));
        assertFalse(TypeUtils.containsTypeVariables(Test1.class.getMethod("m8").getGenericReturnType()));
        assertTrue(TypeUtils.containsTypeVariables(Test1.class.getMethod("m9").getGenericReturnType()));
        assertTrue(TypeUtils.containsTypeVariables(Test1.class.getMethod("m10").getGenericReturnType()));
        assertTrue(TypeUtils.containsTypeVariables(Test1.class.getMethod("m11").getGenericReturnType()));
        assertTrue(TypeUtils.containsTypeVariables(Test1.class.getMethod("m12").getGenericReturnType()));
        assertTrue(TypeUtils.containsTypeVariables(Test1.class.getMethod("m13").getGenericReturnType()));
        assertFalse(TypeUtils.containsTypeVariables(Test1.class.getMethod("m14").getGenericReturnType()));
        assertTrue(TypeUtils.containsTypeVariables(Test1.class.getMethod("m15").getGenericReturnType()));
        assertTrue(TypeUtils.containsTypeVariables(Test1.class.getMethod("m16").getGenericReturnType()));
        assertTrue(TypeUtils.containsTypeVariables(Test1.class.getMethod("m17").getGenericReturnType()));
    }

    @Test
    void testContainsTypeVariablesCyclicOwnerType() {
        // LANG-1836: a (custom) ParameterizedType that is its own owner must not cause a StackOverflowError.
        final ParameterizedType[] self = new ParameterizedType[1];
        self[0] = new ParameterizedType() {

            @Override
            public Type[] getActualTypeArguments() {
                return new Type[0];
            }

            @Override
            public Type getOwnerType() {
                return self[0];
            }

            @Override
            public Type getRawType() {
                return Outer.Inner.class;
            }
        };
        assertFalse(TypeUtils.containsTypeVariables(self[0]));
    }

    @Test
    void testContainsTypeVariablesMultiBoundWildcard() {
        final TypeVariable<?> t = getClass().getTypeParameters()[0];
        final WildcardType wtUpper = TypeUtils.wildcardType().withUpperBounds(Integer.class, t).build();
        assertTrue(TypeUtils.containsTypeVariables(wtUpper));
        final WildcardType wtLower = TypeUtils.wildcardType().withLowerBounds(Integer.class, t).build();
        assertTrue(TypeUtils.containsTypeVariables(wtLower));
        final WildcardType wtNone = TypeUtils.wildcardType().withUpperBounds(Integer.class, String.class).build();
        assertFalse(TypeUtils.containsTypeVariables(wtNone));
    }

    @Test
    void testContainsTypeVariablesMultiLevelOwnerType() throws NoSuchFieldException {
        final Type type = Outer.InnerU.class.getDeclaredField("deep").getGenericType();
        assertTrue(TypeUtils.containsTypeVariables(type));
        final Type outer = TypeUtils.parameterize(Outer.class, String.class);
        final Type inner = TypeUtils.parameterizeWithOwner(outer, Outer.InnerU.class, Integer.class);
        assertFalse(TypeUtils.containsTypeVariables(TypeUtils.parameterizeWithOwner(inner, Outer.InnerU.Deep.class, String.class)));
        final TypeVariable<?> t = Outer.class.getTypeParameters()[0];
        final TypeVariable<?> u = Outer.InnerU.class.getTypeParameters()[0];
        final Type variableOuter = TypeUtils.parameterize(Outer.class, t);
        final Type outerOnly = TypeUtils.parameterizeWithOwner(variableOuter, Outer.InnerU.class, Integer.class);
        assertTrue(TypeUtils.containsTypeVariables(TypeUtils.parameterizeWithOwner(outerOnly, Outer.InnerU.Deep.class, String.class)));
        final Type innerOnly = TypeUtils.parameterizeWithOwner(outer, Outer.InnerU.class, u);
        assertTrue(TypeUtils.containsTypeVariables(TypeUtils.parameterizeWithOwner(innerOnly, Outer.InnerU.Deep.class, String.class)));
    }

    @Test
    void testContainsTypeVariablesMutuallyReferencingTypeArguments() {
        // LANG-1836
        final CyclicParameterizedType a = new CyclicParameterizedType(List.class);
        final CyclicParameterizedType b = new CyclicParameterizedType(List.class);
        a.setTypeArguments(b);
        b.setTypeArguments(a);
        assertFalse(TypeUtils.containsTypeVariables(a));
        assertFalse(TypeUtils.containsTypeVariables(b));
    }

    @Test
    void testContainsTypeVariablesOwnerType() throws NoSuchFieldException {
        // LANG-1836: Outer<T>.Inner
        assertTrue(TypeUtils.containsTypeVariables(Outer.class.getDeclaredField("inner").getGenericType()));
        // Outer<T>.InnerU<Integer>
        assertTrue(TypeUtils.containsTypeVariables(Outer.class.getDeclaredField("innerUInteger").getGenericType()));
        // Outer<String>.Inner
        assertFalse(TypeUtils.containsTypeVariables(TypeUtils.parameterizeWithOwner(TypeUtils.parameterize(Outer.class, String.class), Outer.Inner.class)));
        // Map.Entry<String, Integer>: the owner is the raw Map.class, which declares type parameters but binds none.
        assertFalse(TypeUtils.containsTypeVariables(TypeUtils.parameterizeWithOwner(Map.class, Map.Entry.class, String.class, Integer.class)));
    }

    @Test
    void testContainsTypeVariablesPr437() throws Exception {
        abstract class Test2<G> {
            public abstract Object m0();
            public abstract String[] m1();
            public abstract <K, V> Map<? extends K, V[]> m10();
            public abstract <K, V> Map<? extends K, List<V[]>> m11();
            public abstract List m12();
            public abstract Map m13();
            public abstract Properties m14();
            public abstract G m15();
            public abstract List<G> m16();
            public abstract Enum m17();
            public abstract <E> E[] m2();
            public abstract <E> List<? extends E> m3();
            public abstract <E extends Enum<E>> List<? extends Enum<E>> m4();
            public abstract List<? extends Enum<?>> m5();
            public abstract List<? super Enum<?>> m6();
            public abstract List<?> m7();
            public abstract Map<? extends Enum<?>, ? super Enum<?>> m8();
            public abstract <K, V> Map<? extends K, ? super V[]> m9();
        }

        assertFalse(TypeUtils.containsTypeVariables(Test2.class.getMethod("m0").getGenericReturnType()));
        assertFalse(TypeUtils.containsTypeVariables(Test2.class.getMethod("m1").getGenericReturnType()));
        assertTrue(TypeUtils.containsTypeVariables(Test2.class.getMethod("m2").getGenericReturnType()));
        assertTrue(TypeUtils.containsTypeVariables(Test2.class.getMethod("m3").getGenericReturnType()));
        assertTrue(TypeUtils.containsTypeVariables(Test2.class.getMethod("m4").getGenericReturnType()));
        assertFalse(TypeUtils.containsTypeVariables(Test2.class.getMethod("m5").getGenericReturnType()));
        assertFalse(TypeUtils.containsTypeVariables(Test2.class.getMethod("m6").getGenericReturnType()));
        assertFalse(TypeUtils.containsTypeVariables(Test2.class.getMethod("m7").getGenericReturnType()));
        assertFalse(TypeUtils.containsTypeVariables(Test2.class.getMethod("m8").getGenericReturnType()));
        assertTrue(TypeUtils.containsTypeVariables(Test2.class.getMethod("m9").getGenericReturnType()));
        assertTrue(TypeUtils.containsTypeVariables(Test2.class.getMethod("m10").getGenericReturnType()));
        assertTrue(TypeUtils.containsTypeVariables(Test2.class.getMethod("m11").getGenericReturnType()));
        assertTrue(TypeUtils.containsTypeVariables(Test2.class.getMethod("m12").getGenericReturnType()));
        assertTrue(TypeUtils.containsTypeVariables(Test2.class.getMethod("m13").getGenericReturnType()));
        assertFalse(TypeUtils.containsTypeVariables(Test2.class.getMethod("m14").getGenericReturnType()));
        assertTrue(TypeUtils.containsTypeVariables(Test2.class.getMethod("m15").getGenericReturnType()));
        assertTrue(TypeUtils.containsTypeVariables(Test2.class.getMethod("m16").getGenericReturnType()));
        assertTrue(TypeUtils.containsTypeVariables(Test2.class.getMethod("m17").getGenericReturnType()));
    }

    @Test
    void testContainsTypeVariablesSelfOwnedTypeWithStructuralHashCode() {
        // LANG-1836: detecting the cycle must not call hashCode(), which would follow the owner again.
        final CyclicParameterizedType self = new CyclicParameterizedType(Outer.Inner.class);
        self.setOwnerType(self);
        assertFalse(TypeUtils.containsTypeVariables(self));
    }

    @Test
    void testContainsTypeVariablesSelfReferencingTypeArgument() {
        // LANG-1836: a (custom) ParameterizedType that is its own type argument must not cause a StackOverflowError.
        final CyclicParameterizedType self = new CyclicParameterizedType(List.class);
        self.setTypeArguments(self);
        assertFalse(TypeUtils.containsTypeVariables(self));
    }

    @Test
    void testContainsTypeVariablesSelfReferencingTypeArgumentBesideVariable() {
        // LANG-1836: cutting the cycle must not hide a variable that is found elsewhere.
        final TypeVariable<?> t = Outer.class.getTypeParameters()[0];
        final CyclicParameterizedType self = new CyclicParameterizedType(Map.class);
        self.setTypeArguments(self, t);
        assertTrue(TypeUtils.containsTypeVariables(self));
    }

    @Test
    void testCyclicGenericArrayTypeToString() {
        final GenericArrayType[] holder = new GenericArrayType[1];
        final GenericArrayType cyclicType = () -> holder[0];
        holder[0] = cyclicType;
        assertEquals("(cycle)[]", TypeUtils.toString(cyclicType));
    }

    @Test
    void testCyclicOwnerParameterizedTypeToString() {
        final ParameterizedType[] holder = new ParameterizedType[1];
        final ParameterizedType cyclicOwnerType = new ParameterizedType() {
            @Override
            public Type[] getActualTypeArguments() {
                return ArrayUtils.EMPTY_TYPE_ARRAY;
            }

            @Override
            public Type getOwnerType() {
                return holder[0];
            }

            @Override
            public Type getRawType() {
                return List.class;
            }
        };
        holder[0] = cyclicOwnerType;
        assertEquals("List(cycle).List", TypeUtils.toString(cyclicOwnerType));

        final ParameterizedType[] holderA = new ParameterizedType[1];
        final ParameterizedType[] holderB = new ParameterizedType[1];
        final ParameterizedType typeA = new ParameterizedType() {
            @Override
            public Type[] getActualTypeArguments() {
                return ArrayUtils.EMPTY_TYPE_ARRAY;
            }

            @Override
            public Type getOwnerType() {
                return holderB[0];
            }

            @Override
            public Type getRawType() {
                return Map.class;
            }
        };
        final ParameterizedType typeB = new ParameterizedType() {
            @Override
            public Type[] getActualTypeArguments() {
                return ArrayUtils.EMPTY_TYPE_ARRAY;
            }

            @Override
            public Type getOwnerType() {
                return holderA[0];
            }

            @Override
            public Type getRawType() {
                return Set.class;
            }
        };
        holderA[0] = typeA;
        holderB[0] = typeB;
        assertEquals("Map(cycle).Set.Map", TypeUtils.toString(typeA));
    }

    @Test
    void testCyclicParameterizedTypeToString() {
        final ParameterizedType[] holder = new ParameterizedType[1];
        final ParameterizedType cyclicType = new ParameterizedType() {
            @Override
            public Type[] getActualTypeArguments() {
                return new Type[] { holder[0] };
            }

            @Override
            public Type getOwnerType() {
                return null;
            }

            @Override
            public Type getRawType() {
                return List.class;
            }
        };
        holder[0] = cyclicType;
        assertEquals("java.util.List<List(cycle)>", TypeUtils.toString(cyclicType));
    }

    @Test
    void testCyclicWildcardTypeToString() {
        final WildcardType[] holder = new WildcardType[1];
        final WildcardType cyclicWildcard = new WildcardType() {
            @Override
            public Type[] getLowerBounds() {
                return ArrayUtils.EMPTY_TYPE_ARRAY;
            }

            @Override
            public Type[] getUpperBounds() {
                return new Type[] { holder[0] };
            }
        };
        holder[0] = cyclicWildcard;
        assertEquals("? extends ? (cycle)", TypeUtils.toString(cyclicWildcard));
    }

    @Test
    void testDependentBoundsClassAndTypeParametersToString() {
        assertEquals("org.apache.commons.lang3.reflect.DependentBounds<T extends java.lang.Number, S extends T>",
                TypeUtils.toString(DependentBounds.class));
        assertEquals("T extends java.lang.Number",
                TypeUtils.toString(DependentBounds.class.getTypeParameters()[0]));
        assertEquals("S extends T",
                TypeUtils.toString(DependentBounds.class.getTypeParameters()[1]));
    }

    @Test
    void testDeprecatedConstructor() {
        assertNotNull(new TypeUtils().toString());
    }

    @Test
    void testDetermineTypeArguments() throws NoSuchFieldException {
        final ParameterizedType iterableType = (ParameterizedType) getClass().getField("iterable").getGenericType();
        assertNull(TypeUtils.determineTypeArguments(Object.class, iterableType));
        final Map<TypeVariable<?>, Type> typeVarAssigns = TypeUtils.determineTypeArguments(TreeSet.class, iterableType);
        final TypeVariable<?> treeSetTypeVar = TreeSet.class.getTypeParameters()[0];
        assertTrue(typeVarAssigns.containsKey(treeSetTypeVar));
        assertEquals(iterableType.getActualTypeArguments()[0], typeVarAssigns.get(treeSetTypeVar));
        assertNullPointerException(() -> TypeUtils.determineTypeArguments(TreeSet.class, null));
        assertNullPointerException(() -> TypeUtils.determineTypeArguments(null, iterableType));
    }

    @Test
    void testEquals() throws NoSuchFieldException {
        final Type expected = getClass().getField("intWildcardComparable").getGenericType();
        final GenericArrayType gat1 = TypeUtils
                .genericArrayType(TypeUtils.parameterize(Comparable.class, TypeUtils.wildcardType().withUpperBounds(Integer.class).build()));
        final GenericArrayType gat2 = TypeUtils
                .genericArrayType(TypeUtils.parameterize(Comparable.class, TypeUtils.wildcardType().withUpperBounds(Integer.class).build()));
        assertTrue(TypeUtils.equals(gat1, gat1));
        assertTrue(TypeUtils.equals(gat1, gat2));
        assertFalse(TypeUtils.equals(gat1, null));
        assertFalse(TypeUtils.equals(null, gat1));
    }

    @Test
    void testGClassToString() {
        assertEquals("org.apache.commons.lang3.reflect.AClass.GClass<T extends org.apache.commons.lang3.reflect.AClass.BClass<? extends T> "
                + "& org.apache.commons.lang3.reflect.AClass.AInterface<org.apache.commons.lang3.reflect.AClass.AInterface<? super T>>>",
                TypeUtils.toString(AClass.GClass.class));
    }

    @SuppressWarnings("unlikely-arg-type")
    @Test
    void testGenericArrayType() throws NoSuchFieldException {
        final Type expected = getClass().getField("intWildcardComparable").getGenericType();
        final GenericArrayType actual = TypeUtils
                .genericArrayType(TypeUtils.parameterize(Comparable.class, TypeUtils.wildcardType().withUpperBounds(Integer.class).build()));
        assertTrue(TypeUtils.equals(expected, actual));
        assertEquals("java.lang.Comparable<? extends java.lang.Integer>[]", actual.toString());
        assertEquals(expected.hashCode(), actual.hashCode());
        assertEquals(actual, actual);
        assertFalse(actual.equals(null));
        assertFalse(actual.equals(TypeUtils.wildcardType().build()));
    }

    @Test
    void testGetArrayComponentType() throws NoSuchFieldException {
        final Type rawListType = GenericTypeHolder.class.getDeclaredField("rawList").getGenericType();
        final Type objectListType = GenericTypeHolder.class.getDeclaredField("objectList").getGenericType();
        final Type unboundListType = GenericTypeHolder.class.getDeclaredField("unboundList").getGenericType();
        final Type superObjectListType = GenericTypeHolder.class.getDeclaredField("superObjectList").getGenericType();
        final Type stringListType = GenericTypeHolder.class.getDeclaredField("stringList").getGenericType();
        final Type subStringListType = GenericTypeHolder.class.getDeclaredField("subStringList").getGenericType();
        final Type superStringListType = GenericTypeHolder.class.getDeclaredField("superStringList").getGenericType();

        assertNull(TypeUtils.getArrayComponentType(rawListType));
        assertNull(TypeUtils.getArrayComponentType(objectListType));
        assertNull(TypeUtils.getArrayComponentType(unboundListType));
        assertNull(TypeUtils.getArrayComponentType(superObjectListType));
        assertNull(TypeUtils.getArrayComponentType(stringListType));
        assertNull(TypeUtils.getArrayComponentType(subStringListType));
        assertNull(TypeUtils.getArrayComponentType(superStringListType));

        final Type rawListTypeArray = GenericTypeHolder.class.getDeclaredField("rawListArray").getGenericType();
        final Type objectListTypeArray = GenericTypeHolder.class.getDeclaredField("objectListArray").getGenericType();
        final Type unboundListTypeArray = GenericTypeHolder.class.getDeclaredField("unboundListArray").getGenericType();
        final Type superObjectListTypeArray = GenericTypeHolder.class.getDeclaredField("superObjectListArray").getGenericType();
        final Type stringListTypeArray = GenericTypeHolder.class.getDeclaredField("stringListArray").getGenericType();
        final Type subStringListTypeArray = GenericTypeHolder.class.getDeclaredField("subStringListArray").getGenericType();
        final Type superStringListTypeArray = GenericTypeHolder.class.getDeclaredField("superStringListArray").getGenericType();

        assertEquals(rawListType, TypeUtils.getArrayComponentType(rawListTypeArray));
        assertEquals(objectListType, TypeUtils.getArrayComponentType(objectListTypeArray));
        assertEquals(unboundListType, TypeUtils.getArrayComponentType(unboundListTypeArray));
        assertEquals(superObjectListType, TypeUtils.getArrayComponentType(superObjectListTypeArray));
        assertEquals(stringListType, TypeUtils.getArrayComponentType(stringListTypeArray));
        assertEquals(subStringListType, TypeUtils.getArrayComponentType(subStringListTypeArray));
        assertEquals(superStringListType, TypeUtils.getArrayComponentType(superStringListTypeArray));
    }

    @Test
    void testGetPrimitiveArrayComponentType() {
        assertEquals(boolean.class, TypeUtils.getArrayComponentType(boolean[].class));
        assertEquals(byte.class, TypeUtils.getArrayComponentType(byte[].class));
        assertEquals(short.class, TypeUtils.getArrayComponentType(short[].class));
        assertEquals(int.class, TypeUtils.getArrayComponentType(int[].class));
        assertEquals(char.class, TypeUtils.getArrayComponentType(char[].class));
        assertEquals(long.class, TypeUtils.getArrayComponentType(long[].class));
        assertEquals(float.class, TypeUtils.getArrayComponentType(float[].class));
        assertEquals(double.class, TypeUtils.getArrayComponentType(double[].class));

        assertNull(TypeUtils.getArrayComponentType(boolean.class));
        assertNull(TypeUtils.getArrayComponentType(byte.class));
        assertNull(TypeUtils.getArrayComponentType(short.class));
        assertNull(TypeUtils.getArrayComponentType(int.class));
        assertNull(TypeUtils.getArrayComponentType(char.class));
        assertNull(TypeUtils.getArrayComponentType(long.class));
        assertNull(TypeUtils.getArrayComponentType(float.class));
        assertNull(TypeUtils.getArrayComponentType(double.class));
    }

    @Test
    void testGetRawType() throws NoSuchFieldException {
        final Type stringParentFieldType = GenericTypeHolder.class.getDeclaredField("stringParent").getGenericType();
        final Type integerParentFieldType = GenericTypeHolder.class.getDeclaredField("integerParent").getGenericType();
        final Type foosFieldType = GenericTypeHolder.class.getDeclaredField("foos").getGenericType();
        final Type genericParentT = GenericParent.class.getTypeParameters()[0];
        assertEquals(GenericParent.class, TypeUtils.getRawType(stringParentFieldType, null));
        assertEquals(GenericParent.class, TypeUtils.getRawType(integerParentFieldType, null));
        assertEquals(List.class, TypeUtils.getRawType(foosFieldType, null));
        assertEquals(String.class, TypeUtils.getRawType(genericParentT, StringParameterizedChild.class));
        assertEquals(String.class, TypeUtils.getRawType(genericParentT, stringParentFieldType));
        assertEquals(Foo.class, TypeUtils.getRawType(Iterable.class.getTypeParameters()[0], foosFieldType));
        assertEquals(Foo.class, TypeUtils.getRawType(List.class.getTypeParameters()[0], foosFieldType));
        assertNull(TypeUtils.getRawType(genericParentT, GenericParent.class));
        assertEquals(GenericParent[].class, TypeUtils.getRawType(GenericTypeHolder.class.getDeclaredField("barParents").getGenericType(), null));
    }

    /**
     * Tests https://issues.apache.org/jira/browse/LANG-1697
     */
    @Test
    void testGetRawType_LANG_1697() {
        assertEquals(int[].class, TypeUtils.getRawType(TypeUtils.genericArrayType(Integer.TYPE), Integer.TYPE));
        // LANG-1697:
        assertNull(TypeUtils.getRawType(TypeUtils.genericArrayType(TypeUtils.WILDCARD_ALL), null));
        // TODO: Is this correct?
        assertNull(TypeUtils.getRawType(TypeUtils.genericArrayType(TypeUtils.WILDCARD_ALL), TypeUtils.WILDCARD_ALL));
        // TODO: Is this correct?
        assertNull(TypeUtils.getRawType(TypeUtils.genericArrayType(TypeUtils.WILDCARD_ALL), Integer.TYPE));
    }

    @Test
    void testGetTypeArguments() {
        Map<TypeVariable<?>, Type> typeVarAssigns;
        TypeVariable<?> treeSetTypeVar;
        Type typeArg;

        typeVarAssigns = TypeUtils.getTypeArguments(Integer.class, Comparable.class);
        treeSetTypeVar = Comparable.class.getTypeParameters()[0];
        assertTrue(typeVarAssigns.containsKey(treeSetTypeVar),
                "Type var assigns for Comparable from Integer: " + typeVarAssigns);
        typeArg = typeVarAssigns.get(treeSetTypeVar);
        assertEquals(Integer.class, typeVarAssigns.get(treeSetTypeVar),
                "Type argument of Comparable from Integer: " + typeArg);

        typeVarAssigns = TypeUtils.getTypeArguments(int.class, Comparable.class);
        treeSetTypeVar = Comparable.class.getTypeParameters()[0];
        assertTrue(typeVarAssigns.containsKey(treeSetTypeVar),
                "Type var assigns for Comparable from int: " + typeVarAssigns);
        typeArg = typeVarAssigns.get(treeSetTypeVar);
        assertEquals(Integer.class, typeVarAssigns.get(treeSetTypeVar),
                "Type argument of Comparable from int: " + typeArg);

        final Collection<Integer> col = Collections.emptyList();
        typeVarAssigns = TypeUtils.getTypeArguments(List.class, Collection.class);
        treeSetTypeVar = Comparable.class.getTypeParameters()[0];
        assertFalse(typeVarAssigns.containsKey(treeSetTypeVar),
                "Type var assigns for Collection from List: " + typeVarAssigns);

        typeVarAssigns = TypeUtils.getTypeArguments(AAAClass.BBBClass.class, AAClass.BBClass.class);
        assertEquals(2, typeVarAssigns.size());
        assertEquals(String.class, typeVarAssigns.get(AAClass.class.getTypeParameters()[0]));
        assertEquals(String.class, typeVarAssigns.get(AAClass.BBClass.class.getTypeParameters()[0]));

        typeVarAssigns = TypeUtils.getTypeArguments(Other.class, This.class);
        assertEquals(2, typeVarAssigns.size());
        assertEquals(String.class, typeVarAssigns.get(This.class.getTypeParameters()[0]));
        assertEquals(Other.class.getTypeParameters()[0], typeVarAssigns.get(This.class.getTypeParameters()[1]));

        typeVarAssigns = TypeUtils.getTypeArguments(And.class, This.class);
        assertEquals(2, typeVarAssigns.size());
        assertEquals(Number.class, typeVarAssigns.get(This.class.getTypeParameters()[0]));
        assertEquals(Number.class, typeVarAssigns.get(This.class.getTypeParameters()[1]));

        typeVarAssigns = TypeUtils.getTypeArguments(Thing.class, Other.class);
        assertEquals(2, typeVarAssigns.size());
        assertEquals(getClass().getTypeParameters()[0], typeVarAssigns.get(getClass().getTypeParameters()[0]));
        assertEquals(getClass().getTypeParameters()[0], typeVarAssigns.get(Other.class.getTypeParameters()[0]));
    }

    @Test
    void testGetTypeArgumentsInheritedGenericArray() {
        final TypeVariable<?> variable = ClassWildcardTypes.class.getTypeParameters()[1];
        final TypeVariable<?> listVariable = List.class.getTypeParameters()[0];
        final Type source = TypeUtils.parameterize(ArrayValues.class, variable);
        final Map<TypeVariable<?>, Type> arguments = TypeUtils.getTypeArguments(source, List.class);
        final GenericArrayType array = (GenericArrayType) arguments.get(listVariable);
        assertSame(variable, array.getGenericComponentType());
        assertEquals(String[].class,
                TypeUtils.getTypeArguments(TypeUtils.parameterize(ArrayValues.class, String.class), List.class).get(listVariable));
    }

    @Test
    void testGetTypeArgumentsInheritedWildcardBounds() {
        final TypeVariable<?> variable = ClassWildcardTypes.class.getTypeParameters()[1];
        final TypeVariable<?> listVariable = List.class.getTypeParameters()[0];
        final WildcardType upper = TypeUtils.wildcardType().withUpperBounds(variable).build();
        final WildcardType lower = TypeUtils.wildcardType().withLowerBounds(variable).build();
        final WildcardType inheritedUpper = (WildcardType) TypeUtils.getTypeArguments(TypeUtils.parameterize(ArrayList.class, upper), List.class)
                .get(listVariable);
        final WildcardType inheritedLower = (WildcardType) TypeUtils.getTypeArguments(TypeUtils.parameterize(ArrayList.class, lower), List.class)
                .get(listVariable);
        assertArrayEquals(new Type[] { variable }, inheritedUpper.getUpperBounds());
        assertArrayEquals(new Type[0], inheritedUpper.getLowerBounds());
        assertArrayEquals(new Type[] { Object.class }, inheritedLower.getUpperBounds());
        assertArrayEquals(new Type[] { variable }, inheritedLower.getLowerBounds());
    }

    @ParameterizedTest
    @MethodSource
    void testHashCodeMatchesJdk(final String fieldName, final Type built) throws NoSuchFieldException {
        final Type jdk = HashCodeTypes.class.getDeclaredField(fieldName).getGenericType();
        assertEquals(jdk, built);
        assertEquals(built, jdk);

        final Map<Type, String> jdkMap = new HashMap<>();
        jdkMap.put(jdk, "value");
        final Map<Type, String> builtMap = new HashMap<>();
        builtMap.put(built, "value");
        final Set<Type> jdkSet = new HashSet<>();
        jdkSet.add(jdk);
        final Set<Type> builtSet = new HashSet<>();
        builtSet.add(built);
        assertEquals(jdk.hashCode(), built.hashCode());
        assertEquals("value", jdkMap.get(built));
        assertEquals("value", builtMap.get(jdk));
        assertTrue(jdkSet.contains(built));
        assertTrue(builtSet.contains(jdk));
    }

    @Test
    void testInterfaceBoundPreserved() {
        assertEquals("T extends java.util.List<java.lang.String>",
                TypeUtils.toString(InterfaceBound.class.getTypeParameters()[0]));
    }

    @Test
    void testIsArrayGenericTypes() throws NoSuchFieldException {
        final Type rawListType = GenericTypeHolder.class.getDeclaredField("rawList").getGenericType();
        final Type objectListType = GenericTypeHolder.class.getDeclaredField("objectList").getGenericType();
        final Type unboundListType = GenericTypeHolder.class.getDeclaredField("unboundList").getGenericType();
        final Type superObjectListType = GenericTypeHolder.class.getDeclaredField("superObjectList").getGenericType();
        final Type stringListType = GenericTypeHolder.class.getDeclaredField("stringList").getGenericType();
        final Type subStringListType = GenericTypeHolder.class.getDeclaredField("subStringList").getGenericType();
        final Type superStringListType = GenericTypeHolder.class.getDeclaredField("superStringList").getGenericType();

        assertFalse(TypeUtils.isArrayType(rawListType));
        assertFalse(TypeUtils.isArrayType(objectListType));
        assertFalse(TypeUtils.isArrayType(unboundListType));
        assertFalse(TypeUtils.isArrayType(superObjectListType));
        assertFalse(TypeUtils.isArrayType(stringListType));
        assertFalse(TypeUtils.isArrayType(subStringListType));
        assertFalse(TypeUtils.isArrayType(superStringListType));

        final Type rawListTypeArray = GenericTypeHolder.class.getDeclaredField("rawListArray").getGenericType();
        final Type objectListTypeArray = GenericTypeHolder.class.getDeclaredField("objectListArray").getGenericType();
        final Type unboundListTypeArray = GenericTypeHolder.class.getDeclaredField("unboundListArray").getGenericType();
        final Type superObjectListTypeArray = GenericTypeHolder.class.getDeclaredField("superObjectListArray").getGenericType();
        final Type stringListTypeArray = GenericTypeHolder.class.getDeclaredField("stringListArray").getGenericType();
        final Type subStringListTypeArray = GenericTypeHolder.class.getDeclaredField("subStringListArray").getGenericType();
        final Type superStringListTypeArray = GenericTypeHolder.class.getDeclaredField("superStringListArray").getGenericType();

        assertTrue(TypeUtils.isArrayType(rawListTypeArray));
        assertTrue(TypeUtils.isArrayType(objectListTypeArray));
        assertTrue(TypeUtils.isArrayType(unboundListTypeArray));
        assertTrue(TypeUtils.isArrayType(superObjectListTypeArray));
        assertTrue(TypeUtils.isArrayType(stringListTypeArray));
        assertTrue(TypeUtils.isArrayType(subStringListTypeArray));
        assertTrue(TypeUtils.isArrayType(superStringListTypeArray));
    }

    @Test
    void testIsArrayTypeClasses() {
        assertTrue(TypeUtils.isArrayType(boolean[].class));
        assertTrue(TypeUtils.isArrayType(byte[].class));
        assertTrue(TypeUtils.isArrayType(short[].class));
        assertTrue(TypeUtils.isArrayType(int[].class));
        assertTrue(TypeUtils.isArrayType(char[].class));
        assertTrue(TypeUtils.isArrayType(long[].class));
        assertTrue(TypeUtils.isArrayType(float[].class));
        assertTrue(TypeUtils.isArrayType(double[].class));
        assertTrue(TypeUtils.isArrayType(Object[].class));
        assertTrue(TypeUtils.isArrayType(String[].class));

        assertFalse(TypeUtils.isArrayType(boolean.class));
        assertFalse(TypeUtils.isArrayType(byte.class));
        assertFalse(TypeUtils.isArrayType(short.class));
        assertFalse(TypeUtils.isArrayType(int.class));
        assertFalse(TypeUtils.isArrayType(char.class));
        assertFalse(TypeUtils.isArrayType(long.class));
        assertFalse(TypeUtils.isArrayType(float.class));
        assertFalse(TypeUtils.isArrayType(double.class));
        assertFalse(TypeUtils.isArrayType(Object.class));
        assertFalse(TypeUtils.isArrayType(String.class));
    }

    @ParameterizedTest(name = "{0} -> {1}: {2}")
    @MethodSource
    void testIsAssignable_ClassWildcardBounds(final String fromField, final String toField, final boolean expected) throws NoSuchFieldException {
        final Type from = ClassWildcardTypes.class.getDeclaredField(fromField).getGenericType();
        final Type to = ClassWildcardTypes.class.getDeclaredField(toField).getGenericType();
        assertEquals(expected, TypeUtils.isAssignable(from, to), () -> from + " -> " + to);
    }

    /**
     * Tests assignment of generic arrays to {@link Cloneable} and {@link Serializable} as specified by
     * <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-10.html#jls-10.8">JLS 10.8</a>.
     *
     * @param fromField The field declaring the source type.
     * @param toField The field declaring the target type.
     * @param expected Whether the source type is assignable to the target type.
     * @throws NoSuchFieldException If a named field does not exist.
     */
    @ParameterizedTest(name = "{0} -> {1}: {2}")
    @MethodSource
    void testIsAssignable_GenericArrayToArrayInterfaces(final String fromField, final String toField, final boolean expected) throws NoSuchFieldException {
        assertJavacAssignability(fromField, toField, expected);
    }

    /**
     * Tests that unchecked conversion does not apply when checking whether a wildcard contains a type argument.
     *
     * <p>
     * A raw {@code List} can be assigned to {@code List<String>} by unchecked conversion (JLS 5.1.9 and 5.2).
     * Assigning {@code List<List>} to {@code List<? extends List<String>>} would require the raw {@code List} to be a subtype of
     * {@code List<String>} (JLS 4.5.1 and 4.10.2).
     * </p>
     *
     * @param fromField The field declaring the source type.
     * @param toField The field declaring the target type.
     * @param expected Whether the source type is assignable to the target type.
     * @throws NoSuchFieldException If a named field does not exist.
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.9">JLS 5.1.9, Unchecked Conversion</a>
     */
    @ParameterizedTest(name = "{0} -> {1}: {2}")
    @MethodSource
    void testIsAssignable_RawTypeArguments(final String fromField, final String toField, final boolean expected) throws NoSuchFieldException {
        assertJavacAssignability(fromField, toField, expected);
    }

    @Test
    void testIsAssignable_ClassWithBoundedWildcardObject() {
        final Type to = TypeUtils.parameterize(Class.class, TypeUtils.wildcardType().withUpperBounds(Object.class).build());
        assertTrue(TypeUtils.isAssignable(TypeUtils.parameterize(Class.class, String.class), to),
                "Class<String> should be assignable to Class<? extends Object>");
    }

    @Test
    void testIsAssignable_ClassWithLowerBoundedWildcard() {
        final Type to = TypeUtils.parameterize(Class.class, TypeUtils.wildcardType().withLowerBounds(Integer.class).build());
        assertTrue(TypeUtils.isAssignable(TypeUtils.parameterize(Class.class, Number.class), to),
                "Class<Number> should be assignable to Class<? super Integer>");
        assertTrue(TypeUtils.isAssignable(TypeUtils.parameterize(Class.class, TypeUtils.wildcardType().withLowerBounds(Number.class).build()), to),
                "Class<? super Number> should be assignable to Class<? super Integer>");
        assertFalse(TypeUtils.isAssignable(TypeUtils.parameterize(Class.class, String.class), to),
                "Class<String> should not be assignable to Class<? super Integer>");
        assertTrue(TypeUtils.isAssignable(TypeUtils.parameterize(Class.class, List.class),
                TypeUtils.parameterize(Class.class, TypeUtils.wildcardType().withLowerBounds(TypeUtils.parameterize(List.class, String.class)).build())),
                "Class<List> should be assignable to Class<? super List<String>>");
    }

    @Test
    void testIsAssignable_ClassWithParameterizedType1() {
        final ParameterizedType topre1 = TypeUtils.parameterize(TestIF.class, TypeUtils.wildcardType().build());
        final Type to1 = TypeUtils.parameterize(Class.class, TypeUtils.wildcardType().withUpperBounds(topre1).build());
        final Type from1 = TypeUtils.parameterize(Class.class, TestIF.class);
        assertFalse(TypeUtils.isAssignable(from1, to1), "Class<TestIF> should not be assignable to Class<? extends TestIF<?>>");
    }

    @Test
    void testIsAssignable_ClassWithParameterizedType2() {
        final ParameterizedType topre2 = TypeUtils.parameterize(TestIF.class, TypeUtils.wildcardType().build());
        final Type to2 = TypeUtils.parameterize(Class.class, TypeUtils.wildcardType().withUpperBounds(topre2).build());
        final Type from2 = TypeUtils.parameterize(Class.class, TestImpl.class);
        assertFalse(TypeUtils.isAssignable(from2, to2), "Class<TestImpl> should not be assignable to Class<? extends TestIF<?>>");
    }

    @Test
    void testIsAssignable_ClassWithParameterizedType3() {
        final ParameterizedType topre3 = TypeUtils.parameterize(TestIF.class, Number.class);
        final Type to3 = TypeUtils.parameterize(Class.class, TypeUtils.wildcardType().withUpperBounds(topre3).build());
        final Type from3 = TypeUtils.parameterize(Class.class, TestImpl2.class);
        assertFalse(TypeUtils.isAssignable(from3, to3), "Class<TestImpl2> should not be assignable to Class<? extends TestIF<Number>>");
    }

    @Test
    void testIsAssignable_ClassWithParameterizedWildcardBound() {
        final Type to = TypeUtils.parameterize(Class.class,
                TypeUtils.wildcardType().withUpperBounds(TypeUtils.parameterize(Collection.class, TypeUtils.wildcardType().build())).build());
        assertTrue(TypeUtils.isAssignable(TypeUtils.parameterize(Class.class, TypeUtils.parameterize(List.class, String.class)), to),
                "Class<List<String>> should be assignable to Class<? extends Collection<?>>");
        assertFalse(TypeUtils.isAssignable(TypeUtils.parameterize(Class.class, TypeUtils.parameterize(List.class, String.class)),
                TypeUtils.parameterize(Class.class, TypeUtils.wildcardType()
                        .withUpperBounds(TypeUtils.parameterize(Collection.class, Integer.class)).build())),
                "Class<List<String>> should not be assignable to Class<? extends Collection<Integer>>");
    }

    @Test
    void testIsAssignable_ClassWithUnboundedWildcard() {
        final Type to = TypeUtils.parameterize(Class.class, TypeUtils.wildcardType().build());
        assertTrue(TypeUtils.isAssignable(TypeUtils.parameterize(Class.class, Integer.class), to),
                "Class<Integer> should be assignable to Class<?>");
        assertTrue(TypeUtils.isAssignable(TypeUtils.parameterize(Class.class, Class.class.getTypeParameters()[0]), to),
                "Class<T> should be assignable to Class<?>");
        assertTrue(TypeUtils.isAssignable(TypeUtils.parameterize(Class.class, List.class.getTypeParameters()[0]), to),
                "Class<E> should be assignable to Class<?> when E is declared by another class");
        assertTrue(TypeUtils.isAssignable(TypeUtils.parameterize(Class.class, TypeUtils.wildcardType().withUpperBounds(Number.class).build()), to),
                "Class<? extends Number> should be assignable to Class<?>");
        assertTrue(TypeUtils.isAssignable(Class.class, to), "raw Class should be assignable to Class<?>");
        assertFalse(TypeUtils.isAssignable(to, TypeUtils.parameterize(Class.class, Integer.class)),
                "Class<?> should not be assignable to Class<Integer>");
    }

    @Test
    void testIsAssignable_ClassWithUpperBoundedWildcard() {
        final Type to = TypeUtils.parameterize(Class.class, TypeUtils.wildcardType().withUpperBounds(Number.class).build());
        assertTrue(TypeUtils.isAssignable(TypeUtils.parameterize(Class.class, Integer.class), to),
                "Class<Integer> should be assignable to Class<? extends Number>");
        assertTrue(TypeUtils.isAssignable(TypeUtils.parameterize(Class.class, TypeUtils.wildcardType().withUpperBounds(Integer.class).build()), to),
                "Class<? extends Integer> should be assignable to Class<? extends Number>");
        assertFalse(TypeUtils.isAssignable(TypeUtils.parameterize(Class.class, String.class), to),
                "Class<String> should not be assignable to Class<? extends Number>");
    }

    @Test
    public void testIsAssignable_HiddenMapLogic() {
        class Container<T> {
        }
        class StringContainer extends Container<String> {
        }
        final Type stringContainerType = StringContainer.class.getGenericSuperclass();
        assertTrue(TypeUtils.isAssignable(StringContainer.class, Container.class));
    }

    @Test
    public void testIsAssignable_Type_TypeVariable_Map_Public() throws Exception {
        class Container<T> {
        }
        final TypeVariable<?> typeVarT = Container.class.getTypeParameters()[0];
        final boolean result = TypeUtils.isAssignable(Integer.class, typeVarT);
        assertFalse(result);
    }

    @Test
    void testIsAssignable_UnrelatedTypeVariables() {
        final TypeVariable<?>[] variables = ClassWildcardTypes.class.getTypeParameters();
        assertFalse(TypeUtils.isAssignable(variables[0], variables[1]));
        assertFalse(TypeUtils.isAssignable(variables[1], variables[0]));
        assertFalse(TypeUtils.isAssignable(variables[1], variables[3]));
        assertTrue(TypeUtils.isAssignable(variables[3], variables[1]));
    }

    @Test
    void testIsAssignableClasses() {
        assertTrue(TypeUtils.isAssignable(char.class, double.class));
        assertTrue(TypeUtils.isAssignable(byte.class, double.class));
        assertTrue(TypeUtils.isAssignable(short.class, double.class));
        assertTrue(TypeUtils.isAssignable(int.class, double.class));
        assertTrue(TypeUtils.isAssignable(long.class, double.class));
        assertTrue(TypeUtils.isAssignable(float.class, double.class));

        assertTrue(TypeUtils.isAssignable(int.class, long.class));
        assertTrue(TypeUtils.isAssignable(Integer.class, long.class));
        assertFalse(TypeUtils.isAssignable(int.class, Long.class));
        assertFalse(TypeUtils.isAssignable(Integer.class, Long.class));
        assertTrue(TypeUtils.isAssignable(Integer.class, int.class));
        assertTrue(TypeUtils.isAssignable(int.class, Integer.class));
        assertTrue(TypeUtils.isAssignable(int.class, Number.class));
        assertTrue(TypeUtils.isAssignable(int.class, Object.class));
        assertTrue(TypeUtils.isAssignable(int.class, Comparable.class));
        assertTrue(TypeUtils.isAssignable(int.class, Serializable.class));

        assertFalse(TypeUtils.isAssignable(int[].class, long[].class));
        assertFalse(TypeUtils.isAssignable(Integer[].class, int[].class));
        assertFalse(TypeUtils.isAssignable(int[].class, Object[].class));
        assertTrue(TypeUtils.isAssignable(Integer[].class, Object[].class));
    }

    /**
     * Tests that assignability through nested wildcard upper bounds depends on the innermost element type.
     *
     * <p>
     * At each level, {@code List<S>} is a subtype of {@code List<? extends T>} if {@code S} is a subtype of {@code T}
     * (JLS 4.5.1 and 4.10.2). The innermost {@code Integer} satisfies the {@code Number} bound, while {@code String} fails it.
     * </p>
     *
     * @param assignable Whether to use {@code Integer} as the innermost element type.
     * @see #listExtending(Type)
     * @see TypeUtils#isAssignable(Type, Type)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     */
    @ParameterizedTest(name = "[{index}] assignable = {0}")
    @ValueSource(booleans = { false, true })
    void testIsAssignableDeeplyNestedWildcardBounds(final boolean assignable) {
        Type source = assignable ? Integer.class : String.class;
        Type target = Number.class;
        // Exercise recursion without assuming a particular JVM stack size.
        for (int i = 0; i < 64; i++) {
            source = TypeUtils.parameterize(List.class, source);
            target = listExtending(target);
        }
        assertEquals(assignable, TypeUtils.isAssignable(source, target));
    }

    @Test
    void testIsAssignableDirectClassHierarchy() throws NoSuchFieldException {
        final Type bClassType = AClass.class.getField("bClass").getGenericType(); // B is superclass
        final Type cClassType = AClass.class.getField("cClass").getGenericType(); // C subclass of B
        final Type dClassType = AClass.class.getField("dClass").getGenericType(); // D subclass of C
        final Type eClassType = AClass.class.getField("eClass").getGenericType(); // E subclass of D
        final Type fClassType = AClass.class.getField("fClass").getGenericType(); // F subclass of E

        assertTrue(TypeUtils.isAssignable(cClassType, bClassType));
        assertTrue(TypeUtils.isAssignable(dClassType, bClassType));
        assertTrue(TypeUtils.isAssignable(eClassType, bClassType));
        assertTrue(TypeUtils.isAssignable(fClassType, bClassType));

        assertTrue(TypeUtils.isAssignable(dClassType, cClassType));
        assertTrue(TypeUtils.isAssignable(eClassType, cClassType));
        assertTrue(TypeUtils.isAssignable(fClassType, cClassType));

        assertTrue(TypeUtils.isAssignable(eClassType, dClassType));
        assertTrue(TypeUtils.isAssignable(fClassType, dClassType));

        assertTrue(TypeUtils.isAssignable(fClassType, eClassType));
    }

    @Test
    void testIsAssignableGenericArrayTypeToObject() {
        final Class<Constructor> rawClass = Constructor.class;
        final Class<Insets> typeArgClass = Insets.class;
        // Builds a ParameterizedType for Constructor<Insets>
        final ParameterizedType paramType = TypeUtils.parameterize(rawClass, typeArgClass);
        assertEquals(rawClass, paramType.getRawType());
        assertEquals(typeArgClass, paramType.getActualTypeArguments()[0]);

        assertTrue(Object.class.isAssignableFrom(paramType.getClass()));
        assertFalse(paramType.getClass().isAssignableFrom(Object.class));

        final Type testType = Object.class;
        assertTrue(TypeUtils.isAssignable(paramType, testType),
                () -> String.format("TypeUtils.isAssignable(%s, %s)", paramType, testType));
        assertFalse(TypeUtils.isAssignable(testType, paramType),
                () -> String.format("TypeUtils.isAssignable(%s, %s)", testType, paramType));
    }

    @Test
    void testIsAssignableGenericArrayTypeToParameterizedType() {
        final Class<Constructor> rawClass = Constructor.class;
        final Class<Insets> typeArgClass = Insets.class;
        // Builds a ParameterizedType for Constructor<Insets>
        final ParameterizedType paramType = TypeUtils.parameterize(rawClass, typeArgClass);
        assertEquals(rawClass, paramType.getRawType());
        assertEquals(typeArgClass, paramType.getActualTypeArguments()[0]);

        assertFalse(GenericArrayType.class.isAssignableFrom(paramType.getClass()));
        assertFalse(paramType.getClass().isAssignableFrom(GenericArrayType.class));

        final GenericArrayType testType = TypeUtils.genericArrayType(paramType);
        assertFalse(TypeUtils.isAssignable(paramType, testType),
                () -> String.format("TypeUtils.isAssignable(%s, %s)", paramType, testType));
        assertFalse(TypeUtils.isAssignable(testType, paramType),
                () -> String.format("TypeUtils.isAssignable(%s, %s)", testType, paramType));
    }

    @Test
    @Disabled("TODO")
    void testIsAssignableGenericArrayTypeToWildcardType() {
        final Class<Constructor> rawClass = Constructor.class;
        final Class<Insets> typeArgClass = Insets.class;
        // Builds a ParameterizedType for Constructor<Insets>
        final ParameterizedType paramType = TypeUtils.parameterize(rawClass, typeArgClass);
        assertEquals(rawClass, paramType.getRawType());
        assertEquals(typeArgClass, paramType.getActualTypeArguments()[0]);

        assertFalse(WildcardType.class.isAssignableFrom(paramType.getClass()));
        assertFalse(paramType.getClass().isAssignableFrom(WildcardType.class));

        final WildcardType testType = TypeUtils.WILDCARD_ALL;
        // TODO This test returns true unlike the test above.
        // Is this a bug in this test or in the main code?
        assertFalse(TypeUtils.isAssignable(paramType, testType),
                () -> String.format("TypeUtils.isAssignable(%s, %s)", paramType, testType));
        assertFalse(TypeUtils.isAssignable(testType, paramType),
                () -> String.format("TypeUtils.isAssignable(%s, %s)", testType, paramType));
    }

    @Test
    void testIsAssignableGenericClassHierarchy() throws NoSuchFieldException {
        /*
         *            <<This>>
         *      /      /     \     \
         * <<And>>   That   Other   Tester
         *      \   /         |
         *       The        Thing
         */
        final Type disType = getClass().getField("dis").getGenericType();       // This is superinterface
        final Type datType = getClass().getField("dat").getGenericType();       // That implements This
        final Type dat2Type = getClass().getField("dat2").getGenericType();
        final Type dat3Type = getClass().getField("dat3").getGenericType();
        final Type daType = getClass().getField("da").getGenericType();         // The extends That and implements And
        final Type uhderType = getClass().getField("uhder").getGenericType();   // Other implements This
        final Type dingType = getClass().getField("ding").getGenericType();     // Thing extends Other
        final Type testerType = getClass().getField("tester").getGenericType(); // Tester implements This
        final Type tester2Type = getClass().getField("tester2").getGenericType();

        assertTrue(TypeUtils.isAssignable(datType, disType));
        assertFalse(TypeUtils.isAssignable(daType, disType));
        assertTrue(TypeUtils.isAssignable(uhderType, disType));
        assertFalse(TypeUtils.isAssignable(dingType, disType));
        assertTrue(TypeUtils.isAssignable(testerType, disType));
        assertFalse(TypeUtils.isAssignable(tester2Type, disType));

        assertFalse(TypeUtils.isAssignable(dat2Type, datType));
        assertFalse(TypeUtils.isAssignable(datType, dat2Type));
        assertFalse(TypeUtils.isAssignable(dat3Type, datType));
    }

    @Test
    void testIsAssignableGenericComparableTypes() throws NoSuchFieldException {
        final Type intComparableType = getClass().getField("intComparable").getGenericType();
        assertTrue(TypeUtils.isAssignable(int.class, intComparableType));

        final Type longComparableType = getClass().getField("longComparable").getGenericType();
        assertFalse(TypeUtils.isAssignable(int.class, longComparableType));
        assertFalse(TypeUtils.isAssignable(Integer.class, longComparableType));

        final Type intComparableArrayType = getClass().getField("intWildcardComparable").getGenericType();
        assertTrue(TypeUtils.isAssignable(Integer[].class, intComparableArrayType));
    }

    @Test
    void testIsAssignableGenericListArrays() throws NoSuchFieldException {
        final Type rawListTypeArray = GenericTypeHolder.class.getDeclaredField("rawListArray").getGenericType();
        final Type objectListTypeArray = GenericTypeHolder.class.getDeclaredField("objectListArray").getGenericType();
        final Type unboundListTypeArray = GenericTypeHolder.class.getDeclaredField("unboundListArray").getGenericType();
        final Type superObjectListTypeArray = GenericTypeHolder.class.getDeclaredField("superObjectListArray").getGenericType();
        final Type stringListTypeArray = GenericTypeHolder.class.getDeclaredField("stringListArray").getGenericType();
        final Type subStringListTypeArray = GenericTypeHolder.class.getDeclaredField("subStringListArray").getGenericType();
        final Type superStringListTypeArray = GenericTypeHolder.class.getDeclaredField("superStringListArray").getGenericType();

        assertTrue(TypeUtils.isAssignable(rawListTypeArray, rawListTypeArray));
        assertTrue(TypeUtils.isAssignable(rawListTypeArray, objectListTypeArray));
        assertTrue(TypeUtils.isAssignable(objectListTypeArray, rawListTypeArray));
        assertTrue(TypeUtils.isAssignable(rawListTypeArray, unboundListTypeArray));
        assertTrue(TypeUtils.isAssignable(unboundListTypeArray, rawListTypeArray));
        assertTrue(TypeUtils.isAssignable(rawListTypeArray, superObjectListTypeArray));
        assertTrue(TypeUtils.isAssignable(superObjectListTypeArray, rawListTypeArray));
        assertTrue(TypeUtils.isAssignable(rawListTypeArray, stringListTypeArray));
        assertTrue(TypeUtils.isAssignable(stringListTypeArray, rawListTypeArray));
        assertTrue(TypeUtils.isAssignable(rawListTypeArray, subStringListTypeArray));
        assertTrue(TypeUtils.isAssignable(subStringListTypeArray, rawListTypeArray));
        assertTrue(TypeUtils.isAssignable(rawListTypeArray, superStringListTypeArray));
        assertTrue(TypeUtils.isAssignable(superStringListTypeArray, rawListTypeArray));

        assertTrue(TypeUtils.isAssignable(objectListTypeArray, objectListTypeArray));
        assertTrue(TypeUtils.isAssignable(objectListTypeArray, unboundListTypeArray));
        assertFalse(TypeUtils.isAssignable(unboundListTypeArray, objectListTypeArray));
        assertTrue(TypeUtils.isAssignable(objectListTypeArray, superObjectListTypeArray));
        assertFalse(TypeUtils.isAssignable(superObjectListTypeArray, objectListTypeArray));
        assertFalse(TypeUtils.isAssignable(objectListTypeArray, stringListTypeArray));
        assertFalse(TypeUtils.isAssignable(stringListTypeArray, objectListTypeArray));
        assertFalse(TypeUtils.isAssignable(objectListTypeArray, subStringListTypeArray));
        assertFalse(TypeUtils.isAssignable(subStringListTypeArray, objectListTypeArray));
        assertTrue(TypeUtils.isAssignable(objectListTypeArray, superStringListTypeArray));
        assertFalse(TypeUtils.isAssignable(superStringListTypeArray, objectListTypeArray));

        assertTrue(TypeUtils.isAssignable(unboundListTypeArray, unboundListTypeArray));
        assertFalse(TypeUtils.isAssignable(unboundListTypeArray, superObjectListTypeArray));
        assertTrue(TypeUtils.isAssignable(superObjectListTypeArray, unboundListTypeArray));
        assertFalse(TypeUtils.isAssignable(unboundListTypeArray, stringListTypeArray));
        assertTrue(TypeUtils.isAssignable(stringListTypeArray, unboundListTypeArray));
        assertFalse(TypeUtils.isAssignable(unboundListTypeArray, subStringListTypeArray));
        assertTrue(TypeUtils.isAssignable(subStringListTypeArray, unboundListTypeArray));
        assertFalse(TypeUtils.isAssignable(unboundListTypeArray, superStringListTypeArray));
        assertTrue(TypeUtils.isAssignable(superStringListTypeArray, unboundListTypeArray));

        assertTrue(TypeUtils.isAssignable(superObjectListTypeArray, superObjectListTypeArray));
        assertFalse(TypeUtils.isAssignable(superObjectListTypeArray, stringListTypeArray));
        assertFalse(TypeUtils.isAssignable(stringListTypeArray, superObjectListTypeArray));
        assertFalse(TypeUtils.isAssignable(superObjectListTypeArray, subStringListTypeArray));
        assertFalse(TypeUtils.isAssignable(subStringListTypeArray, superObjectListTypeArray));
        assertTrue(TypeUtils.isAssignable(superObjectListTypeArray, superStringListTypeArray));
        assertFalse(TypeUtils.isAssignable(superStringListTypeArray, superObjectListTypeArray));

        assertTrue(TypeUtils.isAssignable(stringListTypeArray, stringListTypeArray));
        assertTrue(TypeUtils.isAssignable(stringListTypeArray, subStringListTypeArray));
        assertFalse(TypeUtils.isAssignable(subStringListTypeArray, stringListTypeArray));
        assertTrue(TypeUtils.isAssignable(stringListTypeArray, superStringListTypeArray));
        assertFalse(TypeUtils.isAssignable(superStringListTypeArray, stringListTypeArray));

        assertTrue(TypeUtils.isAssignable(subStringListTypeArray, subStringListTypeArray));
        assertFalse(TypeUtils.isAssignable(subStringListTypeArray, superStringListTypeArray));
        assertFalse(TypeUtils.isAssignable(superStringListTypeArray, subStringListTypeArray));
        assertTrue(TypeUtils.isAssignable(superStringListTypeArray, superStringListTypeArray));
    }

    @Test
    void testIsAssignableGenericListTypes() throws NoSuchFieldException {
        final Type rawListType = GenericTypeHolder.class.getDeclaredField("rawList").getGenericType();
        final Type objectListType = GenericTypeHolder.class.getDeclaredField("objectList").getGenericType();
        final Type unboundListType = GenericTypeHolder.class.getDeclaredField("unboundList").getGenericType();
        final Type superObjectListType = GenericTypeHolder.class.getDeclaredField("superObjectList").getGenericType();
        final Type stringListType = GenericTypeHolder.class.getDeclaredField("stringList").getGenericType();
        final Type subStringListType = GenericTypeHolder.class.getDeclaredField("subStringList").getGenericType();
        final Type superStringListType = GenericTypeHolder.class.getDeclaredField("superStringList").getGenericType();

        assertTrue(TypeUtils.isAssignable(rawListType, rawListType));
        assertTrue(TypeUtils.isAssignable(rawListType, objectListType));
        assertTrue(TypeUtils.isAssignable(objectListType, rawListType));
        assertTrue(TypeUtils.isAssignable(rawListType, unboundListType));
        assertTrue(TypeUtils.isAssignable(unboundListType, rawListType));
        assertTrue(TypeUtils.isAssignable(rawListType, superObjectListType));
        assertTrue(TypeUtils.isAssignable(superObjectListType, rawListType));
        assertTrue(TypeUtils.isAssignable(rawListType, stringListType));
        assertTrue(TypeUtils.isAssignable(stringListType, rawListType));
        assertTrue(TypeUtils.isAssignable(rawListType, subStringListType));
        assertTrue(TypeUtils.isAssignable(subStringListType, rawListType));
        assertTrue(TypeUtils.isAssignable(rawListType, superStringListType));
        assertTrue(TypeUtils.isAssignable(superStringListType, rawListType));

        assertTrue(TypeUtils.isAssignable(objectListType, objectListType));
        assertTrue(TypeUtils.isAssignable(objectListType, unboundListType));
        assertFalse(TypeUtils.isAssignable(unboundListType, objectListType));
        assertTrue(TypeUtils.isAssignable(objectListType, superObjectListType));
        assertFalse(TypeUtils.isAssignable(superObjectListType, objectListType));
        assertFalse(TypeUtils.isAssignable(objectListType, stringListType));
        assertFalse(TypeUtils.isAssignable(stringListType, objectListType));
        assertFalse(TypeUtils.isAssignable(objectListType, subStringListType));
        assertFalse(TypeUtils.isAssignable(subStringListType, objectListType));
        assertTrue(TypeUtils.isAssignable(objectListType, superStringListType));
        assertFalse(TypeUtils.isAssignable(superStringListType, objectListType));

        assertTrue(TypeUtils.isAssignable(unboundListType, unboundListType));
        assertFalse(TypeUtils.isAssignable(unboundListType, superObjectListType));
        assertTrue(TypeUtils.isAssignable(superObjectListType, unboundListType));
        assertFalse(TypeUtils.isAssignable(unboundListType, stringListType));
        assertTrue(TypeUtils.isAssignable(stringListType, unboundListType));
        assertFalse(TypeUtils.isAssignable(unboundListType, subStringListType));
        assertTrue(TypeUtils.isAssignable(subStringListType, unboundListType));
        assertFalse(TypeUtils.isAssignable(unboundListType, superStringListType));
        assertTrue(TypeUtils.isAssignable(superStringListType, unboundListType));

        assertTrue(TypeUtils.isAssignable(superObjectListType, superObjectListType));
        assertFalse(TypeUtils.isAssignable(superObjectListType, stringListType));
        assertFalse(TypeUtils.isAssignable(stringListType, superObjectListType));
        assertFalse(TypeUtils.isAssignable(superObjectListType, subStringListType));
        assertFalse(TypeUtils.isAssignable(subStringListType, superObjectListType));
        assertTrue(TypeUtils.isAssignable(superObjectListType, superStringListType));
        assertFalse(TypeUtils.isAssignable(superStringListType, superObjectListType));

        assertTrue(TypeUtils.isAssignable(stringListType, stringListType));
        assertTrue(TypeUtils.isAssignable(stringListType, subStringListType));
        assertFalse(TypeUtils.isAssignable(subStringListType, stringListType));
        assertTrue(TypeUtils.isAssignable(stringListType, superStringListType));
        assertFalse(TypeUtils.isAssignable(superStringListType, stringListType));

        assertTrue(TypeUtils.isAssignable(subStringListType, subStringListType));
        assertFalse(TypeUtils.isAssignable(subStringListType, superStringListType));
        assertFalse(TypeUtils.isAssignable(superStringListType, subStringListType));
        assertTrue(TypeUtils.isAssignable(superStringListType, superStringListType));
    }

    /**
     * Tests wildcard assignability when a member's generic superclass signature refers back to itself or forms a cycle with another class.
     *
     * <p>
     * These signatures cannot be declared in Java source. The generated classes actually extend {@code ArrayList},
     * and reflection exposes the cyclic signatures independently of that superclass. The signatures do not establish
     * the subtype relationship required by either wildcard bound.
     * </p>
     *
     * @param error The declaring-class lookup failure.
     * @param mutual Whether the signatures involve two classes.
     * @param upper Whether to test the upper wildcard bound.
     * @throws ClassNotFoundException If the generated member cannot be loaded.
     * @see Class#getSuperclass()
     * @see Class#getGenericSuperclass()
     * @see Class#getDeclaringClass()
     * @see #cyclicMemberBytes(String, String)
     * @see TypeUtils#isAssignable(Type, Type)
     */
    @ParameterizedTest(name = "[{index}] error = {0}, mutual = {1}, upper = {2}")
    @MethodSource
    void testIsAssignableNestedWildcardCyclicSuperclass(final Class<? extends LinkageError> error, final boolean mutual, final boolean upper)
            throws ClassNotFoundException {
        final String first = "CyclicOwner$First";
        final String second = "CyclicOwner$Second";
        final FixtureClassLoader loader = new FixtureClassLoader() {
            @Override
            protected Class<?> findClass(final String name) throws ClassNotFoundException {
                if (name.equals(first) || name.equals(second)) {
                    final String parent = mutual && name.equals(first) ? second : first;
                    return define(cyclicMemberBytes(name, parent));
                }
                if (name.equals("CyclicOwner")) {
                    if (error == IncompatibleClassChangeError.class) {
                        throw new IncompatibleClassChangeError(name);
                    }
                    if (error == UnsupportedClassVersionError.class) {
                        throw new UnsupportedClassVersionError(name);
                    }
                }
                return super.findClass(name);
            }
        };
        final Class<?> member = loader.loadClass(first);
        final Class<?> parent = mutual ? loader.loadClass(second) : member;
        assertSame(ArrayList.class, member.getSuperclass());
        assertSame(parent, member.getGenericSuperclass());
        assertSame(member, parent.getGenericSuperclass());
        final Type integers = TypeUtils.parameterize(List.class, Integer.class);
        final Type source = TypeUtils.parameterize(List.class, upper ? member : integers);
        final Type target = upper ? listExtending(integers) : TypeUtils.parameterize(List.class, TypeUtils.wildcardType().withLowerBounds(member).build());
        assertFalse(TypeUtils.isAssignable(source, target));
        assertThrowsExactly(error, member::getDeclaringClass);
    }

    /**
     * Tests nested wildcard bounds when looking up a hidden member's declaring class throws {@link IncompatibleClassChangeError}.
     *
     * @param element The element type of the nested list.
     * @param upper Whether to test the upper-bounded wildcard.
     * @throws IOException If reading the member class fails.
     * @throws ReflectiveOperationException If defining the hidden class fails.
     * @see Class#getDeclaringClass()
     * @see #hiddenIntegerList()
     * @see #assertNestedWildcardAssignment(Class, Class, boolean)
     */
    @EnabledForJreRange(min = JRE.JAVA_15)
    @ParameterizedTest(name = "[{index}] element = {0}, upper = {1}")
    @MethodSource("testIsAssignableNestedWildcardBounds")
    void testIsAssignableNestedWildcardHiddenMember(final Class<?> element, final boolean upper) throws IOException, ReflectiveOperationException {
        assertNestedWildcardAssignment(hiddenIntegerList(), element, upper);
    }

    /**
     * Tests both wildcard directions when comparing a non-generic interface with a synthetic parameterized {@code Object}.
     * The interface has no reflective superclass and remains a subtype of {@code Object}.
     *
     * @param upper Whether to test the upper wildcard bound.
     * @see Class#getGenericSuperclass()
     * @see TypeUtils#parameterize(Class, Type...)
     * @see TypeUtils#isAssignable(Type, Type)
     */
    @ParameterizedTest(name = "[{index}] upper = {0}")
    @ValueSource(booleans = { false, true })
    void testIsAssignableNestedWildcardInterfaceToParameterizedObject(final boolean upper) {
        final Type object = TypeUtils.parameterize(Object.class);
        final Type source = TypeUtils.parameterize(List.class, upper ? Serializable.class : object);
        final Type target = upper ? listExtending(object)
                : TypeUtils.parameterize(List.class, TypeUtils.wildcardType().withLowerBounds(Serializable.class).build());
        assertNull(Serializable.class.getGenericSuperclass());
        assertTrue(TypeUtils.isAssignable(source, target));
    }

    /**
     * Tests nested wildcard bounds when looking up a member's missing declaring class throws {@link NoClassDefFoundError}.
     *
     * @param element The element type of the nested list.
     * @param upper Whether to test the upper-bounded wildcard.
     * @throws IOException If reading the member class fails.
     * @see Class#getDeclaringClass()
     * @see WildcardUpperBounds.ListOwner.IntegerList
     * @see #assertNestedWildcardAssignment(Class, Class, boolean)
     */
    @ParameterizedTest(name = "[{index}] element = {0}, upper = {1}")
    @MethodSource("testIsAssignableNestedWildcardBounds")
    void testIsAssignableNestedWildcardMissingOwner(final Class<?> element, final boolean upper) throws IOException {
        final Class<?> member = new FixtureClassLoader().define(classBytes(WildcardUpperBounds.ListOwner.IntegerList.class));
        assertNestedWildcardAssignment(member, element, upper);
    }

    /**
     * Tests that an unavailable declaring class does not allow unchecked conversion inside a wildcard bound.
     * The member extends raw {@code ArrayList}, which is not a subtype of {@code List<Integer>}.
     *
     * @param error The declaring-class lookup failure.
     * @param upper Whether to test the upper wildcard bound.
     * @throws IOException If reading the member fixture fails.
     * @see Class#getDeclaringClass()
     * @see TypeUtils#isAssignable(Type, Type)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.9">JLS 5.1.9, Unchecked Conversion</a>
     */
    @ParameterizedTest(name = "[{index}] error = {0}, upper = {1}")
    @MethodSource
    void testIsAssignableNestedWildcardRawSuperclassUnavailableOwner(final Class<? extends LinkageError> error, final boolean upper) throws IOException {
        final FixtureClassLoader loader = newUnavailableDependencyLoader(WildcardUpperBounds.ListOwner.class, error);
        final Class<?> member = loader.define(classBytes(WildcardUpperBounds.ListOwner.RawList.class));
        final Type integers = TypeUtils.parameterize(List.class, Integer.class);
        final Type source = TypeUtils.parameterize(List.class, upper ? member : integers);
        final Type target = upper ? listExtending(integers) : TypeUtils.parameterize(List.class, TypeUtils.wildcardType().withLowerBounds(member).build());
        assertFalse(TypeUtils.isAssignable(source, target));
        assertThrowsExactly(error, member::getDeclaringClass);
    }

    /**
     * Tests nested wildcard bounds through an intermediate declaring class whose outer class has an unsupported version.
     *
     * @param element The element type of the nested list.
     * @param upper Whether to test the upper wildcard bound.
     * @throws IOException If reading a fixture class fails.
     * @see Class#getDeclaringClass()
     * @see UnsupportedClassVersionError
     * @see #memberWithUnsupportedOuterVersion()
     * @see #assertNestedWildcardAssignment(Class, Class, boolean)
     */
    @ParameterizedTest(name = "[{index}] element = {0}, upper = {1}")
    @MethodSource("testIsAssignableNestedWildcardBounds")
    void testIsAssignableNestedWildcardUnsupportedOutermostOwnerVersion(final Class<?> element, final boolean upper) throws IOException {
        assertNestedWildcardAssignment(memberWithUnsupportedOuterVersion(), element, upper);
    }

    /**
     * Tests nested wildcard bounds when the member's declaring class has an unsupported class file version.
     *
     * @param element The element type of the nested list.
     * @param upper Whether to test the upper-bounded wildcard.
     * @throws IOException If reading the member class fails.
     * @see Class#getDeclaringClass()
     * @see UnsupportedClassVersionError
     * @see #loadWithUnsupportedDependency(Class, Class)
     * @see #assertNestedWildcardAssignment(Class, Class, boolean)
     */
    @ParameterizedTest(name = "[{index}] element = {0}, upper = {1}")
    @MethodSource("testIsAssignableNestedWildcardBounds")
    void testIsAssignableNestedWildcardUnsupportedOwnerVersion(final Class<?> element, final boolean upper) throws IOException {
        final Class<?> member = loadWithUnsupportedDependency(WildcardUpperBounds.ListOwner.IntegerList.class, WildcardUpperBounds.ListOwner.class);
        assertNestedWildcardAssignment(member, element, upper);
        assertThrows(UnsupportedClassVersionError.class, member::getDeclaringClass);
    }

    /**
     * Tests that checking an array type against a wildcard upper bound does not box primitive array components.
     *
     * <p>
     * For {@code List<int[]>} to be assignable to {@code List<? extends B>}, the array type {@code int[]} must be a subtype of {@code B}
     * (JLS 4.5.1 and 4.10.2). Boxing converts {@code int} to {@link Integer} (JLS 5.1.7), but {@code int[]} is a subtype of neither
     * {@code Comparable<String>[]} nor {@code Comparable<Integer>[]} (JLS 4.10.3).
     * </p>
     *
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.3">JLS 4.10.3, Subtyping among Array Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.7">JLS 5.1.7, Boxing Conversion</a>
     */
    @Test
    void testIsAssignablePrimitiveArrayArgumentToGenericArrayWildcard() {
        final Type ints = TypeUtils.parameterize(List.class, int[].class);
        final Type stringComparables = TypeUtils.genericArrayType(TypeUtils.parameterize(Comparable.class, String.class));
        assertFalse(TypeUtils.isAssignable(ints, TypeUtils.parameterize(List.class, TypeUtils.wildcardType().withUpperBounds(stringComparables).build())));
        final Type integerComparables = TypeUtils.genericArrayType(TypeUtils.parameterize(Comparable.class, Integer.class));
        final Type to = TypeUtils.parameterize(List.class, TypeUtils.wildcardType().withUpperBounds(integerComparables).build());
        assertFalse(TypeUtils.isAssignable(ints, to));
        // Integer implements Comparable<Integer>, so Integer[] is a subtype of Comparable<Integer>[] (JLS 4.10.3).
        assertTrue(TypeUtils.isAssignable(TypeUtils.parameterize(List.class, Integer[].class), to));
    }

    /**
     * Tests that primitive array component types must match exactly (JLS 4.10.3).
     *
     * <p>
     * The same rule applies whether the array type is represented by a {@link Class} or by a synthetic {@link GenericArrayType} created by
     * {@link TypeUtils#genericArrayType(Type)}. For example, assigning an {@code int[]} reference cannot box its elements to produce an
     * {@code Integer[]} or widen them to produce a {@code long[]}.
     * </p>
     *
     * @param componentType The primitive component type.
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.3">JLS 4.10.3, Subtyping among Array Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.2">JLS 5.2, Assignment Contexts</a>
     */
    @ParameterizedTest
    @ValueSource(classes = { boolean.class, byte.class, char.class, short.class, int.class, long.class, float.class, double.class })
    void testIsAssignablePrimitiveArrayToOtherGenericArrayType(final Class<?> componentType) {
        final Class<?> arrayClass = Array.newInstance(componentType, 0).getClass();
        final Class<?> wrapperType = ClassUtils.primitiveToWrapper(componentType);
        final Class<?> wrapperArrayClass = Array.newInstance(wrapperType, 0).getClass();
        final Class<?> otherType = componentType == long.class ? int.class : long.class;
        final GenericArrayType primitives = TypeUtils.genericArrayType(componentType);
        final GenericArrayType wrappers = TypeUtils.genericArrayType(wrapperType);
        // Array assignment does not widen (JLS 5.1.2), box (JLS 5.1.7), or unbox (JLS 5.1.8) individual elements.
        assertFalse(TypeUtils.isAssignable(arrayClass, wrappers));
        assertFalse(TypeUtils.isAssignable(arrayClass, TypeUtils.genericArrayType(otherType)));
        assertFalse(TypeUtils.isAssignable(wrapperArrayClass, primitives));
        assertFalse(TypeUtils.isAssignable(primitives, wrappers));
        assertFalse(TypeUtils.isAssignable(wrappers, primitives));
        assertFalse(TypeUtils.isAssignable(primitives, wrapperArrayClass));
        assertFalse(TypeUtils.isAssignable(primitives, Array.newInstance(otherType, 0).getClass()));
        assertTrue(TypeUtils.isAssignable(primitives, arrayClass));
        assertTrue(TypeUtils.isAssignable(primitives, TypeUtils.genericArrayType(componentType)));
        // The wildcard upper bound applies to the entire array type, so List<Integer[]> cannot satisfy List<? extends int[]> (JLS 4.5.1 and 4.10.2).
        final Type to = TypeUtils.parameterize(List.class, TypeUtils.wildcardType().withUpperBounds(primitives).build());
        assertTrue(TypeUtils.isAssignable(TypeUtils.parameterize(List.class, arrayClass), to));
        assertFalse(TypeUtils.isAssignable(TypeUtils.parameterize(List.class, wrapperArrayClass), to));
    }

    /**
     * Tests that a primitive array matches the synthetic array type built from its component type.
     *
     * <p>
     * The Java reflection API represents primitive array types as {@link Class} instances. Commons Lang also supports the synthetic {@link GenericArrayType}
     * created by {@link TypeUtils#genericArrayType(Type)} from a primitive component type.
     * </p>
     *
     * @param componentType The primitive component type.
     */
    @ParameterizedTest
    @ValueSource(classes = { boolean.class, byte.class, char.class, short.class, int.class, long.class, float.class, double.class })
    void testIsAssignablePrimitiveArrayToSameGenericArrayType(final Class<?> componentType) {
        final Object array = Array.newInstance(componentType, 0);
        final GenericArrayType type = TypeUtils.genericArrayType(componentType);
        assertTrue(TypeUtils.isAssignable(array.getClass(), type));
        assertTrue(TypeUtils.isInstance(array, type));
    }

    /**
     * Tests unchecked conversion to a parameterized supertype with a wildcard argument.
     *
     * <p>
     * The supertypes of raw {@code RawElements} are erased (JLS 4.8). Both {@code RawElements} and {@code RawElementsChild} can therefore
     * widen to raw {@code List} before unchecked conversion (JLS 5.2).
     * </p>
     *
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.8">JLS 4.8, Raw Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.2">JLS 5.2, Assignment Contexts</a>
     */
    @Test
    void testIsAssignableRawTypeToNestedWildcard() {
        final Type strings = TypeUtils.parameterize(List.class, String.class);
        final Type extendsStrings = TypeUtils.parameterize(List.class, TypeUtils.wildcardType().withUpperBounds(strings).build());
        final Type superStrings = TypeUtils.parameterize(List.class, TypeUtils.wildcardType().withLowerBounds(strings).build());
        for (final Type to : new Type[] { extendsStrings, superStrings }) {
            assertTrue(TypeUtils.isAssignable(RawElements.class, to), () -> "RawElements to " + to);
            assertTrue(TypeUtils.isAssignable(RawElementsChild.class, to), () -> "RawElementsChild to " + to);
            assertTrue(TypeUtils.isAssignable(TypeUtils.wildcardType().withUpperBounds(RawElements.class).build(), to),
                    () -> "? extends RawElements to " + to);
            assertTrue(TypeUtils.isAssignable(RawElements[].class, TypeUtils.genericArrayType(to)), () -> "RawElements[] to " + to + "[]");
            assertTrue(TypeUtils.isInstance(new RawElements<String>(), to), () -> "RawElements instance of " + to);
        }
        // A parameterized source retains its type arguments (JLS 4.10.2).
        assertFalse(TypeUtils.isAssignable(TypeUtils.parameterize(RawElements.class, Integer.class), extendsStrings));
        assertTrue(TypeUtils.isAssignable(TypeUtils.parameterize(RawElements.class, String.class), extendsStrings));
    }

    /**
     * Tests wildcard assignability when looking up a hidden member's declaring class throws {@link IncompatibleClassChangeError}.
     *
     * @param target The target list type.
     * @param expected Whether the target accepts {@code List<Integer>}.
     * @throws IOException If reading the member class fails.
     * @throws ReflectiveOperationException If defining the hidden class fails.
     * @see Class#getDeclaringClass()
     * @see #hiddenIntegerList()
     * @see TypeUtils#isAssignable(Type, Type)
     */
    @EnabledForJreRange(min = JRE.JAVA_15)
    @ParameterizedTest
    @MethodSource("testIsAssignableWildcardListTargets")
    void testIsAssignableWildcardHiddenMember(final Type target, final boolean expected) throws IOException, ReflectiveOperationException {
        assertEquals(expected, TypeUtils.isAssignable(hiddenIntegerList(), target));
    }

    /**
     * Tests wildcard assignability when looking up a member's missing declaring class throws {@link NoClassDefFoundError}.
     *
     * @param target The target list type.
     * @param expected Whether the target accepts {@code List<Integer>}.
     * @throws IOException If reading the member class fails.
     * @see Class#getDeclaringClass()
     * @see WildcardUpperBounds.ListOwner.IntegerList
     * @see TypeUtils#isAssignable(Type, Type)
     */
    @ParameterizedTest
    @MethodSource("testIsAssignableWildcardListTargets")
    void testIsAssignableWildcardMissingOwner(final Type target, final boolean expected) throws IOException {
        final Class<?> member = new FixtureClassLoader().define(classBytes(WildcardUpperBounds.ListOwner.IntegerList.class));
        assertEquals(expected, TypeUtils.isAssignable(member, target));
    }

    /**
     * Tests that raw-supertype detection continues after a declaring-class lookup failure.
     *
     * <p>
     * {@code ArrayList<List>} retains a fixed raw element type, which does not satisfy {@code List<? extends List<String>>}.
     * A raw {@code RawElements} superclass erases its inherited element type, allowing unchecked conversion to the target.
     * </p>
     *
     * @param error The declaring-class lookup failure.
     * @param declaration The class inheriting a raw element type or a raw superclass.
     * @param expected Whether the candidate satisfies the wildcard target.
     * @throws IOException If reading a fixture class fails.
     * @see Class#getDeclaringClass()
     * @see RawElements
     * @see TypeUtils#isAssignable(Type, Type)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.8">JLS 4.8, Raw Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.9">JLS 5.1.9, Unchecked Conversion</a>
     */
    @ParameterizedTest(name = "[{index}] error = {0}, declaration = {1}, expected = {2}")
    @MethodSource
    void testIsAssignableWildcardRawSuperclassUnavailableOwner(final Class<? extends LinkageError> error, final Class<?> declaration,
            final boolean expected) throws IOException {
        final FixtureClassLoader loader = newUnavailableDependencyLoader(WildcardUpperBounds.ListOwner.class, error);
        loader.define(classBytes(RawElements.class));
        final Class<?> member = loader.define(classBytes(declaration));
        final Type strings = TypeUtils.parameterize(List.class, String.class);
        assertEquals(expected, TypeUtils.isAssignable(member, listExtending(strings)));
        assertThrowsExactly(error, member::getDeclaringClass);
    }

    /**
     * Tests wildcard assignability through an intermediate declaring class whose outer class has an unsupported version.
     *
     * @param target The target list type.
     * @param expected Whether the target accepts {@code List<Integer>}.
     * @throws IOException If reading a fixture class fails.
     * @see Class#getDeclaringClass()
     * @see UnsupportedClassVersionError
     * @see #memberWithUnsupportedOuterVersion()
     * @see TypeUtils#isAssignable(Type, Type)
     */
    @ParameterizedTest
    @MethodSource("testIsAssignableWildcardListTargets")
    void testIsAssignableWildcardUnsupportedOutermostOwnerVersion(final Type target, final boolean expected) throws IOException {
        assertEquals(expected, TypeUtils.isAssignable(memberWithUnsupportedOuterVersion(), target));
    }

    /**
     * Tests wildcard assignability when the member's declaring class has an unsupported class file version.
     *
     * @param target The target list type.
     * @param expected Whether the target accepts {@code List<Integer>}.
     * @throws IOException If reading the member class fails.
     * @see Class#getDeclaringClass()
     * @see UnsupportedClassVersionError
     * @see #loadWithUnsupportedDependency(Class, Class)
     * @see TypeUtils#isAssignable(Type, Type)
     */
    @ParameterizedTest
    @MethodSource("testIsAssignableWildcardListTargets")
    void testIsAssignableWildcardUnsupportedOwnerVersion(final Type target, final boolean expected) throws IOException {
        final Class<?> member = loadWithUnsupportedDependency(WildcardUpperBounds.ListOwner.IntegerList.class, WildcardUpperBounds.ListOwner.class);
        assertEquals(expected, TypeUtils.isAssignable(member, target));
        assertThrows(UnsupportedClassVersionError.class, member::getDeclaringClass);
    }

    @Test
    void testIsAssignableWildcardWithEquivalentUpperBounds() {
        final Type first = TypeUtils.parameterize(List.class, String.class);
        final Type second = TypeUtils.parameterize(List.class, String.class);
        final WildcardType wildcard = TypeUtils.wildcardType().withUpperBounds(first, second).build();
        assertFalse(TypeUtils.isAssignable(String.class, wildcard));
        assertFalse(TypeUtils.isAssignable(TypeUtils.parameterize(ArrayList.class, Integer.class), wildcard));
        assertTrue(TypeUtils.isAssignable(TypeUtils.parameterize(ArrayList.class, String.class), wildcard));
        assertArrayEquals(new Type[] { first }, TypeUtils.getImplicitUpperBounds(wildcard));
    }

    @Test
    void testIsAssignableWildcardWithMultipleUpperBounds() {
        // ? extends Serializable & Cloneable
        final WildcardType subject = TypeUtils.wildcardType()
                .withUpperBounds(Serializable.class, Cloneable.class)
                .build();

        // ? extends Serializable
        final WildcardType targetSerializable = TypeUtils.wildcardType()
                .withUpperBounds(Serializable.class)
                .build();

        // ? extends Cloneable
        final WildcardType targetCloneable = TypeUtils.wildcardType()
                .withUpperBounds(Cloneable.class)
                .build();

        // ? extends CharSequence
        final WildcardType targetCharSequence = TypeUtils.wildcardType()
                .withUpperBounds(CharSequence.class)
                .build();

        // ? extends Serializable & Cloneable
        final WildcardType targetSerializableAndCloneable = TypeUtils.wildcardType()
                .withUpperBounds(Serializable.class, Cloneable.class)
                .build();

        // ? extends Serializable & CharSequence
        final WildcardType targetSerializableAndCharSequence = TypeUtils.wildcardType()
                .withUpperBounds(Serializable.class, CharSequence.class)
                .build();

        // Single target bound satisfied
        assertTrue(TypeUtils.isAssignable(subject, targetSerializable));
        assertTrue(TypeUtils.isAssignable(subject, targetCloneable));
        assertTrue(TypeUtils.isAssignable(subject, TypeUtils.wildcardType().withUpperBounds(Object.class).build()));
        assertFalse(TypeUtils.isAssignable(subject, targetCharSequence));

        // Multiple target bounds where all are satisfied
        assertTrue(TypeUtils.isAssignable(subject, targetSerializableAndCloneable));
        assertTrue(TypeUtils.isAssignable(subject, TypeUtils.wildcardType().withUpperBounds(Object.class, Serializable.class).build()));

        // Multiple target bounds where only one is satisfied
        assertFalse(TypeUtils.isAssignable(subject, targetSerializableAndCharSequence));

        // Reverse direction: single bound cannot satisfy multiple bounds
        assertFalse(TypeUtils.isAssignable(targetSerializable, subject));
        assertFalse(TypeUtils.isAssignable(targetCloneable, subject));
    }

    @SuppressWarnings("boxing") // boxing is deliberate here
    @Test
    void testIsInstance() throws NoSuchFieldException {
        assertFalse(TypeUtils.isInstance(1, null));
        final Type intComparableType = getClass().getField("intComparable").getGenericType();
        final Type uriComparableType = getClass().getField("uriComparable").getGenericType();
        assertTrue(TypeUtils.isInstance(1, intComparableType));
        assertFalse(TypeUtils.isInstance(1, uriComparableType));
    }

    @Test
    void testLowerBoundedWildcardType() {
       final WildcardType lowerBounded = TypeUtils.wildcardType().withLowerBounds(java.sql.Date.class).build();
       assertEquals(String.format("? super %s", java.sql.Date.class.getName()), TypeUtils.toString(lowerBounded));
       assertEquals(String.format("? super %s", java.sql.Date.class.getName()), lowerBounded.toString());

       final TypeVariable<Class<Iterable>> iterableT0 = Iterable.class.getTypeParameters()[0];
       final WildcardType lowerTypeVariable = TypeUtils.wildcardType().withLowerBounds(iterableT0).build();
       assertEquals(String.format("? super %s", iterableT0.getName()), TypeUtils.toString(lowerTypeVariable));
       assertEquals(String.format("? super %s", iterableT0.getName()), lowerTypeVariable.toString());
    }

    @Test
    void testMultiBoundRecursiveType() {
        assertEquals("org.apache.commons.lang3.reflect.MultiBoundClass<U extends java.lang.Number & java.lang.Comparable<? super U>>",
                TypeUtils.toString(MultiBoundClass.class));
        assertEquals("U extends java.lang.Number & java.lang.Comparable<? super U>",
                TypeUtils.toString(MultiBoundClass.class.getTypeParameters()[0]));
    }

    @Test
    void testMultiParamRecursiveType() {
        final ParameterizedType parameterizedType = TypeUtils.parameterize(TwoParams.class, TwoParams.class.getTypeParameters());
        assertEquals("org.apache.commons.lang3.reflect.TwoParams<T, U>",
                TypeUtils.toString(parameterizedType));
    }

    @Test
    void testNormalizeUpperBounds() {
        final Type[] typeArray = { Collection.class, List.class };
        final Type[] expectedArray = { List.class };
        assertArrayEquals(expectedArray, TypeUtils.normalizeUpperBounds(typeArray));
    }

    @Test
    void testNormalizeUpperBounds_LANG_820() {
        final Type[] typeArray = { String.class, String.class };
        final Type[] expectedArray = { String.class };
        assertArrayEquals(expectedArray, TypeUtils.normalizeUpperBounds(typeArray));
    }

    @Test
    void testNormalizeUpperBoundsEquivalentSupertypes() {
        final Type first = TypeUtils.parameterize(Collection.class, String.class);
        final Type second = TypeUtils.parameterize(Collection.class, String.class);
        final Type subtype = TypeUtils.parameterize(List.class, String.class);
        assertArrayEquals(new Type[] { subtype }, TypeUtils.normalizeUpperBounds(new Type[] { first, second, subtype }));
    }

    @ParameterizedTest
    @MethodSource
    void testNormalizeUpperBoundsEquivalentTypes(final Type first, final Type second) {
        assertNotSame(first, second);
        assertEquals(first, second);
        assertArrayEquals(new Type[] { first }, TypeUtils.normalizeUpperBounds(new Type[] { first, second }));
        assertArrayEquals(new Type[] { first }, TypeUtils.normalizeUpperBounds(new Type[] { Object.class, first, second }));
    }

    @Test
    void testParameterizedOwnerWithNonGenericInnerClassToString() throws NoSuchMethodException {
        final ParameterizedType owner = TypeUtils.parameterize(ParameterizedOwner.class, String.class);
        final ParameterizedType nonGenericInner = TypeUtils.parameterizeWithOwner(owner, ParameterizedOwner.NonGenericInner.class);
        assertEquals("org.apache.commons.lang3.reflect.ParameterizedOwner<java.lang.String>.NonGenericInner",
                TypeUtils.toString(nonGenericInner));

        final Type methodReturnType = ParameterizedOwner.class.getMethod("getInner").getGenericReturnType();
        assertEquals("org.apache.commons.lang3.reflect.ParameterizedOwner<T>.NonGenericInner",
                TypeUtils.toString(methodReturnType));
    }

    @Test
    void testParameterizeMapArg() throws NoSuchFieldException {
        final Map<TypeVariable<?>, Type> typeVariableMap = new HashMap<>();
        typeVariableMap.put(Comparable.class.getTypeParameters()[0], String.class);
        final ParameterizedType stringComparableType = TypeUtils.parameterize(Comparable.class, typeVariableMap);
        assertTrue(TypeUtils.equals(getClass().getField("stringComparable").getGenericType(), stringComparableType));
        assertEquals("java.lang.Comparable<java.lang.String>", stringComparableType.toString());
    }

    @Test
    void testParameterizeNarrowerTypeArray() {
        final TypeVariable<?>[] variables = ArrayList.class.getTypeParameters();
        final ParameterizedType parameterizedType = TypeUtils.parameterize(ArrayList.class, variables);
        final Map<TypeVariable<?>, Type> mapping = Collections.<TypeVariable<?>, Type>singletonMap(variables[0], String.class);
        final Type unrolled = TypeUtils.unrollVariables(mapping, parameterizedType);
        assertEquals(TypeUtils.parameterize(ArrayList.class, String.class), unrolled);
    }

    @Test
    void testParameterizeNullPointerException() {
        assertNullPointerException(() -> TypeUtils.parameterize(null, Collections.emptyMap()));
        final Map<TypeVariable<?>, Type> nullTypeVariableMap = null;
        assertNullPointerException(() -> TypeUtils.parameterize(String.class, nullTypeVariableMap));
    }

    @Test
    void testParameterizeVarArgs() throws NoSuchFieldException {
        final ParameterizedType stringComparableType = TypeUtils.parameterize(Comparable.class, String.class);
        assertTrue(TypeUtils.equals(getClass().getField("stringComparable").getGenericType(), stringComparableType));
        assertEquals("java.lang.Comparable<java.lang.String>", stringComparableType.toString());
    }

    @Test
    void testParameterizeVarArgsNullPointerException() {
        assertNullPointerException(() -> TypeUtils.parameterize(null));
    }

    @SuppressWarnings("unlikely-arg-type")
    @Test
    void testParameterizeWithOwner() throws NoSuchFieldException {
        final Type owner = TypeUtils.parameterize(TypeUtilsTest.class, String.class);
        final ParameterizedType dat2Type1 = TypeUtils.parameterizeWithOwner(owner, That.class, String.class, String.class);
        assertTrue(TypeUtils.equals(getClass().getField("dat2").getGenericType(), dat2Type1));
        assertNotEquals(0, dat2Type1.hashCode());
        assertEquals(dat2Type1, dat2Type1);
        final ParameterizedType dat2Type2 = TypeUtils.parameterizeWithOwner(null, That.class, String.class, String.class);
        assertEquals(That.class, dat2Type2.getRawType());
        assertNotEquals(0, dat2Type2.hashCode());
        assertEquals(dat2Type2, dat2Type2);
        assertNotEquals(dat2Type2, dat2Type1);
        assertFalse(dat2Type1.equals(null));
        assertFalse(dat2Type1.equals(TypeUtils.genericArrayType(String.class)));
    }

    @Test
    void testParameterizeWithOwner3ArgsNullPointerException() {
        final Type owner = TypeUtils.parameterize(TypeUtilsTest.class, String.class);
        assertNullPointerException(() -> TypeUtils.parameterizeWithOwner(owner, null, String.class));
        final Map<TypeVariable<?>, Type> nullTypeVariableMap = null;
        assertNullPointerException(() -> TypeUtils.parameterizeWithOwner(owner, That.class, nullTypeVariableMap));
        final Map<TypeVariable<?>, Type> typeVariableMap1 = new HashMap<>();
        typeVariableMap1.put(Comparable.class.getTypeParameters()[0], String.class);
        assertEquals(Comparable.class, TypeUtils.parameterizeWithOwner(null, Comparable.class, typeVariableMap1).getRawType());
        final Map<TypeVariable<?>, Type> typeVariableMap2 = new HashMap<>();
        typeVariableMap2.put(MyInnerClass.class.getTypeParameters()[0], String.class);
        assertEquals(MyInnerClass.class, TypeUtils.parameterizeWithOwner(null, MyInnerClass.class, typeVariableMap2).getRawType());
        assertEquals(MyInnerClass.class, TypeUtils.parameterizeWithOwner(owner, MyInnerClass.class, typeVariableMap2).getRawType());
    }

    @Test
    void testParameterizeWithOwnerVarArgsNullPointerException() {
        final Type owner = TypeUtils.parameterize(TypeUtilsTest.class, String.class);
        assertNullPointerException(() -> TypeUtils.parameterizeWithOwner(owner, null));
    }

    @Test
    void testRecursiveTypeWildcardBoundClass() {
        assertEquals("org.apache.commons.lang3.reflect.MyClass<U extends org.apache.commons.lang3.reflect.MySuperClass<? super U>>",
                TypeUtils.toString(MyClass.class));
        assertEquals("U extends org.apache.commons.lang3.reflect.MySuperClass<? super U>",
                TypeUtils.toString(MyClass.class.getTypeParameters()[0]));
    }

    @Test
    void testRepeatedSiblingReferencesToString() {
        final ParameterizedType listString = TypeUtils.parameterize(List.class, String.class);
        final ParameterizedType mapType = TypeUtils.parameterize(Map.class, listString, listString);
        assertEquals("java.util.Map<java.util.List<java.lang.String>, java.util.List<java.lang.String>>",
                TypeUtils.toString(mapType));

        final TypeVariable<?> t = DependentBounds.class.getTypeParameters()[0];
        final ParameterizedType biFunctionType = TypeUtils.parameterize(BiFunction.class, t, t, t);
        assertEquals("java.util.function.BiFunction<T, T, T>", TypeUtils.toString(biFunctionType));

        final WildcardType wildcard = TypeUtils.wildcardType().withUpperBounds(listString).build();
        final ParameterizedType mapWildcards = TypeUtils.parameterize(Map.class, wildcard, wildcard);
        assertEquals("java.util.Map<? extends java.util.List<java.lang.String>, ? extends java.util.List<java.lang.String>>",
                TypeUtils.toString(mapWildcards));
    }

    @Test
    void testThreadLocalCleanupAfterException() {
        final Type unsupportedType = new Type() {
            @Override
            public String getTypeName() {
                return "Unsupported";
            }
        };
        assertThrows(IllegalArgumentException.class, () -> TypeUtils.toString(unsupportedType));
        assertEquals("java.lang.String", TypeUtils.toString(String.class));

        final Type faultyType = new ParameterizedType() {
            @Override
            public Type[] getActualTypeArguments() {
                throw new IllegalStateException("Simulated failure in getActualTypeArguments");
            }

            @Override
            public Type getOwnerType() {
                return null;
            }

            @Override
            public Type getRawType() {
                return List.class;
            }
        };
        assertThrows(IllegalStateException.class, () -> TypeUtils.toString(faultyType));
        assertEquals("java.lang.String", TypeUtils.toString(String.class));

        final ParameterizedType wrapper = new ParameterizedType() {
            @Override
            public Type[] getActualTypeArguments() {
                return new Type[] { faultyType };
            }

            @Override
            public Type getOwnerType() {
                return null;
            }

            @Override
            public Type getRawType() {
                return Set.class;
            }
        };
        assertThrows(IllegalStateException.class, () -> TypeUtils.toString(wrapper));
        assertEquals("java.util.List<java.lang.String>",
                TypeUtils.toString(TypeUtils.parameterize(List.class, String.class)));
    }

    @Test
    void testToLongString() {
        assertNullPointerException(() -> TypeUtils.toLongString(null));
        assertEquals(getClass().getName() + ":B", TypeUtils.toLongString(getClass().getTypeParameters()[0]));
        assertEquals(getClass().getName() + ".MyInnerClass:T", TypeUtils.toLongString(MyInnerClass.class.getTypeParameters()[0]));
        assertEquals(getClass().getName() + ".That:K", TypeUtils.toLongString(That.class.getTypeParameters()[0]));
        assertEquals(getClass().getName() + ".The:K", TypeUtils.toLongString(The.class.getTypeParameters()[0]));
        assertEquals(getClass().getName() + ".MyInnerClass.MyInnerClass2:X", TypeUtils.toLongString(MyInnerClass.MyInnerClass2.class.getTypeParameters()[0]));
    }

    @Test
    void testToLongStringBoundedTypeVariable() {
        assertEquals("org.apache.commons.lang3.reflect.DependentBounds:T extends java.lang.Number",
                TypeUtils.toLongString(DependentBounds.class.getTypeParameters()[0]));
        assertEquals("org.apache.commons.lang3.reflect.DependentBounds:S extends T",
                TypeUtils.toLongString(DependentBounds.class.getTypeParameters()[1]));
        assertEquals("org.apache.commons.lang3.reflect.MultiBoundClass:U extends java.lang.Number & java.lang.Comparable<? super U>",
                TypeUtils.toLongString(MultiBoundClass.class.getTypeParameters()[0]));
        assertEquals("org.apache.commons.lang3.reflect.InterfaceBound:T extends java.util.List<java.lang.String>",
                TypeUtils.toLongString(InterfaceBound.class.getTypeParameters()[0]));
        assertEquals("org.apache.commons.lang3.reflect.MyClass:U extends org.apache.commons.lang3.reflect.MySuperClass<? super U>",
                TypeUtils.toLongString(MyClass.class.getTypeParameters()[0]));
    }

    @Test
    void testToString() {
        assertNullPointerException(() -> TypeUtils.toString(null));
        assertIllegalArgumentException(() -> TypeUtils.toString(new Type() {
            // empty
        }));
    }

    @Test
    void testToString_LANG_1311() {
        assertEquals("int[]", TypeUtils.toString(int[].class));
        assertEquals("java.lang.Integer[]", TypeUtils.toString(Integer[].class));
        final Field stringListField = FieldUtils.getDeclaredField(getClass(), "stringListArray");
        assertEquals("java.util.List<java.lang.String>[]", TypeUtils.toString(stringListField.getGenericType()));
    }

    @Test
    void testTypesSatisfyVariables() throws NoSuchMethodException {
        final Map<TypeVariable<?>, Type> typeVarAssigns = new HashMap<>();
        final Integer max = TypeUtilsTest.<Integer>stub();
        typeVarAssigns.put(getClass().getMethod("stub").getTypeParameters()[0], Integer.class);
        assertTrue(TypeUtils.typesSatisfyVariables(typeVarAssigns));
        typeVarAssigns.clear();
        typeVarAssigns.put(getClass().getMethod("stub2").getTypeParameters()[0], Integer.class);
        assertTrue(TypeUtils.typesSatisfyVariables(typeVarAssigns));
        typeVarAssigns.clear();
        typeVarAssigns.put(getClass().getMethod("stub3").getTypeParameters()[0], Integer.class);
        assertTrue(TypeUtils.typesSatisfyVariables(typeVarAssigns));
        assertNullPointerException(() -> TypeUtils.typesSatisfyVariables(null));
    }

    /**
     * Tests wildcard containment within parameterized bounds.
     *
     * <p>
     * For {@code V extends Map<?, ? extends List<Integer>>}, the key and value types of a {@code HashMap} must each satisfy
     * their corresponding wildcard (JLS 4.5.1 and 4.10.2). The unbounded key wildcard accepts raw {@code List}, but the value
     * wildcard requires a subtype of {@code List<Integer>}.
     * </p>
     *
     * <p>
     * Since {@code ArrayList<E>} implements {@code List<E>} (JLS 4.10.2), the bound check for {@code ArrayList<List<Integer>>}
     * uses {@code List<List<Integer>>}. For {@code ArrayList<List>}, the corresponding supertype is {@code List<List>}.
     * </p>
     *
     * <p>
     * For {@code L extends List<? extends List<? extends Number>>}, the element type must be a subtype of {@code List<? extends Number>}
     * (JLS 4.5, 4.5.1, and 4.10.2). Both {@code List<Integer>} and {@code ArrayList<Integer>} qualify.
     * Raw {@code List} and the upper bound of {@code ? extends ArrayList} would require unchecked conversion (JLS 4.8 and 5.1.9).
     * </p>
     *
     * <p>
     * In {@code List<? extends ArrayList>}, capture leaves raw {@code ArrayList} as the upper bound because the element parameter
     * of {@code List} is unbounded. In {@code IntegerLists<? extends List>}, capture also includes the declared bound
     * {@code List<Integer>}, which satisfies {@code List<? extends Number>} (JLS 5.1.10).
     * </p>
     *
     * <p>
     * Both {@code X} and {@code Y} require each argument to be a subtype of {@code List<Integer>} after capture.
     * Capture uses the bound of the corresponding type parameter (JLS 4.4 and 5.1.10).
     * In {@code First<? extends List, ? extends List>}, only the first capture gains the declared bound {@code List<Integer>}.
     * The second retains raw {@code List}, so the assignment fails. In {@code Second<? extends ArrayList<Integer>, ? extends List>},
     * the first capture is bounded by {@code ArrayList<Integer>} and the second gains the declared bound {@code List<Integer>}, so both qualify.
     * </p>
     *
     * @param variableName The type parameter whose bound is checked.
     * @param field The field declaring the candidate type.
     * @param expected Whether the candidate satisfies the bound.
     * @throws NoSuchFieldException If the named field does not exist.
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.4">JLS 4.4, Type Variables</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.8">JLS 4.8, Raw Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.9">JLS 5.1.9, Unchecked Conversion</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.10">JLS 5.1.10, Capture Conversion</a>
     */
    @ParameterizedTest(name = "{0} = {1}: {2}")
    @MethodSource
    void testTypesSatisfyVariables_NestedWildcardBounds(final String variableName, final String field, final boolean expected)
            throws NoSuchFieldException {
        final TypeVariable<?> variable = Stream.of(NestedWildcardBounds.class.getTypeParameters())
                .filter(typeParameter -> typeParameter.getName().equals(variableName)).findFirst().orElseThrow(IllegalArgumentException::new);
        final Type type = NestedWildcardBounds.class.getDeclaredField(field).getGenericType();
        assertEquals(expected, TypeUtils.typesSatisfyVariables(Collections.singletonMap(variable, type)), () -> variable + " = " + type);
    }

    /**
     * Tests the type arguments of array components when checking {@code List<? super T[]>}.
     * For both {@code List<S[]>} and {@code List<? super S[]>}, {@code T} must be a subtype of {@code S} (JLS 4.5.1 and 4.10.3).
     *
     * <p>
     * For {@code T = Swap<String, Integer>}, the second argument satisfies {@code ? extends Number}.
     * A fixed second argument of {@code Number} requires an exact match (JLS 4.5.1 and 4.10.2).
     * </p>
     *
     * <p>
     * {@code ArrayValues<String>} inherits {@code List<String[]>} through {@code ArrayList<String[]>} (JLS 4.10.2).
     * Comparing {@code String} directly with {@code String[]} across these different declarations would reject a valid assignment.
     * </p>
     *
     * <p>
     * {@code Integer} satisfies the declared bound {@code E extends Number} (JLS 4.4). {@code BoundedArrayValues<Integer>} inherits
     * {@code List<Integer[]>}, which is not a subtype of {@code List<String>} (JLS 4.5.1 and 4.10.2). Both candidate forms fail.
     * {@code FixedStringListChild<Integer>} inherits {@code List<String>} through {@code FixedStringList<Integer[]>} because
     * {@code FixedStringList} always uses {@code String} as its element type. Both candidate forms therefore pass (JLS 4.10.3).
     * </p>
     *
     * @param declaration The class declaring the array lower bound.
     * @param assignment The assignment for {@code T}.
     * @param element The fixed or lower-bounded wildcard argument of the candidate list.
     * @param expected Whether the candidate satisfies the substituted bound.
     * @see BoundedArrayValues
     * @see FixedStringListChild
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.4">JLS 4.4, Type Variables</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.3">JLS 4.10.3, Subtyping among Array Types</a>
     */
    @ParameterizedTest(name = "T = {1}, candidate = List<{2}>: {3}")
    @MethodSource
    void testTypesSatisfyVariablesArrayComponentArguments(final Class<?> declaration, final Type assignment, final Type element, final boolean expected) {
        final TypeVariable<?>[] variables = declaration.getTypeParameters();
        final Map<TypeVariable<?>, Type> assignments = new HashMap<>();
        assignments.put(variables[0], assignment);
        assignments.put(variables[1], TypeUtils.parameterize(List.class, element));
        assertEquals(expected, TypeUtils.typesSatisfyVariables(assignments));
    }

    /**
     * Tests a lower bound of {@code K[]} when {@code K} has the maximum number of array dimensions.
     *
     * <p>
     * A 255-dimensional array is a valid type argument, but the JVM cannot represent the substituted {@code K[]} as a 256-dimensional
     * array class (JVMS 4.3.2). Wildcard containment still depends on array subtyping (JLS 4.5.1 and 4.10.3).
     * </p>
     *
     * @param elementType The element type of the candidate list.
     * @param expected Whether the candidate satisfies the substituted bound.
     * @see <a href="https://docs.oracle.com/javase/specs/jvms/se8/html/jvms-4.html#jvms-4.3.2">JVMS 4.3.2, Field Descriptors</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.3">JLS 4.10.3, Subtyping among Array Types</a>
     */
    @ParameterizedTest(name = "A = List<{0}>: {1}")
    @MethodSource
    void testTypesSatisfyVariablesArrayLowerBoundMaximumDimensions(final Type elementType, final boolean expected) {
        final Class<?> componentType = Array.newInstance(String.class, new int[255]).getClass();
        final ParameterizedType candidate = TypeUtils.parameterize(List.class, elementType);
        final ParameterizedType type = TypeUtils.parameterize(ArrayLowerBound.class, componentType, candidate);
        assertEquals(expected, TypeUtils.typesSatisfyVariables(TypeUtils.getTypeArguments(type)));
    }

    /**
     * Tests that an externally declared type variable retains its identity when substituted into a bound.
     *
     * <p>
     * Let {@code X} denote the first type variable of {@link DependentBounds}, bounded by {@link Number}. The assignment map binds {@code T} to {@code X}
     * without a separate entry for {@code X}. Under <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5</a>,
     * the type argument for {@code V} must be a subtype of its substituted bound, either {@code Map<X[], X>} or {@code Map<List<X>, X>}.
     * </p>
     *
     * <p>
     * For these parameterizations of {@link Map}, <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2</a>
     * requires each type argument of the bound to contain the corresponding argument of the candidate. The key types match, but under
     * <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1</a>, {@code X} does not contain {@code String}.
     * Both candidates therefore fail the bound check.
     * </p>
     *
     * <p>
     * In the equivalent Java example below, the compiler accepts the first two field declarations and rejects the last two, which this test checks.
     * </p>
     *
     * <pre>{@code
     * import java.util.List;
     * import java.util.Map;
     *
     * class Example<X extends Number> {
     *     static class MapListKeyBound<T, V extends Map<List<T>, T>> {}
     *     static class MapArrayKeyBound<T, V extends Map<T[], T>> {}
     *
     *     MapListKeyBound<X, Map<List<X>, X>> validList;
     *     MapArrayKeyBound<X, Map<X[], X>> validArray;
     *
     *     MapListKeyBound<X, Map<List<X>, String>> invalidList;
     *     MapArrayKeyBound<X, Map<X[], String>> invalidArray;
     * }
     * }</pre>
     *
     * @param type The parameterized type whose arguments are checked.
     */
    @ParameterizedTest
    @MethodSource
    void testTypesSatisfyVariablesBoundWithExternalTypeVariable(final ParameterizedType type) {
        assertFalse(TypeUtils.typesSatisfyVariables(TypeUtils.getTypeArguments(type)));
    }

    /**
     * Tests that a type variable in a mapped type retains its identity during simultaneous substitution (JLS Section 4.5).
     *
     * <p>
     * Substituting {@code String} for {@code T} in the bound of {@code V} requires a map with {@code String} values.
     * The candidate map has the required key type, but its value type remains the unbounded variable {@code T}.
     * </p>
     *
     * @param declaration The class declaring the map bound.
     * @param keyType The key type required by the substituted bound.
     */
    @ParameterizedTest
    @MethodSource
    void testTypesSatisfyVariablesBoundWithMappedTypeVariable(final Class<?> declaration, final Type keyType) {
        final TypeVariable<?>[] variables = declaration.getTypeParameters();
        final Map<TypeVariable<?>, Type> typeVarAssigns = new HashMap<>();
        typeVarAssigns.put(variables[0], String.class);
        typeVarAssigns.put(variables[1], TypeUtils.parameterize(Map.class, keyType, variables[0]));
        assertFalse(TypeUtils.typesSatisfyVariables(typeVarAssigns));
    }

    /**
     * Tests that resolving a map's key type preserves {@code K} as the required value type.
     *
     * <p>
     * Here {@code K} is the key type variable declared by {@link Map}. Under
     * <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5</a>, the candidate for {@code V} must be a subtype of
     * the bound obtained by substituting {@code K} for {@code T}, either {@code Map<K[], K>} or {@code Map<List<K>, K>}.
     * </p>
     *
     * <p>
     * For these parameterizations of {@link Map}, <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2</a>
     * requires each type argument of the bound to contain the corresponding argument of the candidate. Both candidates repeat the key type as the
     * value type. Under <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1</a>, {@code K} contains neither
     * {@code K[]} nor {@code List<K>}, so both candidates fail the bound check.
     * </p>
     *
     * @param type The parameterized type whose arguments are checked.
     */
    @ParameterizedTest
    @MethodSource
    void testTypesSatisfyVariablesBoundWithMapTypeVariable(final ParameterizedType type) {
        assertFalse(TypeUtils.typesSatisfyVariables(TypeUtils.getTypeArguments(type)));
    }

    /**
     * Tests that {@code Box<String>} satisfies {@code Box<?>} independently of the enclosing class's type parameter.
     */
    @Test
    void testTypesSatisfyVariablesBoundWithStaticNestedClass() {
        final TypeVariable<?> variable = StaticBound.class.getTypeParameters()[0];
        final Type box = TypeUtils.parameterize(StaticBound.Box.class, String.class);
        final Type boxes = TypeUtils.parameterize(List.class, box);
        assertTrue(TypeUtils.typesSatisfyVariables(Collections.singletonMap(variable, boxes)));
    }

    /**
     * Tests that substituting {@code F} in {@code List<F>} stops at {@code G} even when {@code G} maps to {@code H}.
     *
     * <p>
     * The compiler checks both field declarations against the same substituted bound, {@code List<G>} (JLS 4.5).
     * The second declaration also relies on {@code ArrayList<G>} implementing {@code List<G>} (JLS 4.10.2).
     * </p>
     *
     * @param field The field declaring the direct or inherited list type.
     * @throws NoSuchFieldException If the field does not exist.
     * @see ChainedListBound
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     */
    @ParameterizedTest
    @ValueSource(strings = { "direct", "inherited" })
    void testTypesSatisfyVariablesChainedListBound(final String field) throws NoSuchFieldException {
        final ParameterizedType type = (ParameterizedType) ChainedListBound.class.getDeclaredField(field).getGenericType();
        assertTrue(TypeUtils.typesSatisfyVariables(TypeUtils.getTypeArguments(type)), type::toString);
    }

    /**
     * Tests that a chained assignment still requires the correct list element type.
     *
     * <p>
     * In {@code ChainedListBound<G, H, H, P>}, simultaneous substitution gives {@code P} the bound {@code List<G>} (JLS 4.5).
     * The fixed argument {@code G} contains only itself, so {@code List<String>} fails this bound (JLS 4.5.1).
     * The same applies to {@code ArrayList<String>} because it implements {@code List<String>} (JLS 4.10.2).
     * </p>
     *
     * @param listType The raw type of the candidate list.
     * @see ChainedListBound
     * @see #testTypesSatisfyVariablesChainedListBound(String)
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     */
    @ParameterizedTest
    @ValueSource(classes = { List.class, ArrayList.class })
    void testTypesSatisfyVariablesChainedListBoundMismatch(final Class<?> listType) {
        final TypeVariable<?>[] variables = ChainedListBound.class.getTypeParameters();
        final Type candidate = TypeUtils.parameterize(listType, String.class);
        final ParameterizedType type = TypeUtils.parameterize(ChainedListBound.class, variables[1], variables[2], variables[2], candidate);
        assertFalse(TypeUtils.typesSatisfyVariables(TypeUtils.getTypeArguments(type)), type::toString);
    }

    /**
     * Tests that type variable assignments are substituted simultaneously in a wildcard bound, as specified by JLS Section 4.5.
     *
     * <p>
     * When {@code T} maps to {@code U} and {@code U} maps to {@code String}, substituting {@code T} yields {@code U}.
     * The substituted {@code U} remains an unbounded type variable because substitutions are simultaneous.
     * Therefore, {@code List<String>} satisfies neither {@code List<? extends U>} nor {@code List<? super U>}.
     * </p>
     *
     * @param declaration The class declaring the wildcard bound.
     */
    @ParameterizedTest
    @ValueSource(classes = { ChainedLowerBound.class, ChainedUpperBound.class })
    void testTypesSatisfyVariablesChainedWildcardBound(final Class<?> declaration) {
        final TypeVariable<?>[] variables = declaration.getTypeParameters();
        final Map<TypeVariable<?>, Type> typeVarAssigns = new HashMap<>();
        typeVarAssigns.put(variables[0], variables[1]);
        typeVarAssigns.put(variables[1], String.class);
        typeVarAssigns.put(variables[2], TypeUtils.parameterize(List.class, String.class));
        assertFalse(TypeUtils.typesSatisfyVariables(typeVarAssigns));
    }

    /**
     * Tests both wildcard directions when the member loads but its declaring class has a circular superclass chain.
     *
     * <p>
     * Each version compiles independently. Combining the first version of {@code Parent} with the second version of {@code Outer}
     * makes each a superclass of the other (JLS 13.4.4). Loading {@code Outer} then throws {@link ClassCircularityError} (JVMS 5.3.5).
     * </p>
     *
     * @param declaration The class declaring the upper or lower wildcard bound.
     * @param tempDir The directory for compiling the two versions.
     * @throws IOException If creating the fixture or closing the class loader fails.
     * @throws ClassNotFoundException If the member class cannot be loaded.
     * @see Class#getDeclaringClass()
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-13.html#jls-13.4.4">JLS 13.4.4, Superclasses and Superinterfaces</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jvms/se8/html/jvms-5.html#jvms-5.3.5">JVMS 5.3.5, Deriving a Class from a Class File</a>
     */
    @ParameterizedTest
    @ValueSource(classes = { ChainedUpperBound.class, ChainedLowerBound.class })
    void testTypesSatisfyVariablesCircularOwnerHierarchy(final Class<?> declaration, @TempDir final Path tempDir) throws IOException, ClassNotFoundException {
        final JavaCompiler compiler = ToolProvider.getSystemJavaCompiler();
        assertNotNull(compiler, "A JDK compiler is required to create the circular superclass chain");
        final Path source = tempDir.resolve("Outer.java");
        final Path parent = tempDir.resolve("Parent.class");
        final String[] options = { "-proc:none", "-encoding", "UTF-8", "-d", tempDir.toString(), source.toString() };
        Files.write(source, "class Outer<T> {} class Parent extends Outer<String> {}".getBytes(StandardCharsets.UTF_8));
        assertEquals(0, compiler.run(null, null, null, options));
        final byte[] firstParent = Files.readAllBytes(parent);
        Files.write(source, "class Parent {} class Outer<T> extends Parent { class Inner {} }".getBytes(StandardCharsets.UTF_8));
        assertEquals(0, compiler.run(null, null, null, options));
        Files.write(parent, firstParent);
        try (URLClassLoader loader = new URLClassLoader(new URL[] { tempDir.toUri().toURL() }, null)) {
            final Class<?> member = loader.loadClass("Outer$Inner");
            assertInaccessibleOwner(declaration, member, member::getDeclaringClass, ClassCircularityError.class);
        }
    }

    /**
     * Tests that checking a dependent lower bound terminates when a custom type reports itself as its owner.
     *
     * <p>
     * This malformed owner chain cannot occur in Java source. Only termination without an exception or stack overflow is required.
     * </p>
     *
     * @param variable The variable whose bound is checked.
     * @param element The candidate list element type.
     */
    @ParameterizedTest(name = "{0} = List<{1}>")
    @MethodSource
    void testTypesSatisfyVariablesCyclicOwner(final TypeVariable<?> variable, final Type element) {
        final CyclicParameterizedType cyclic = new CyclicParameterizedType(List.class, String.class);
        cyclic.setOwnerType(cyclic);
        final Map<TypeVariable<?>, Type> assignments = new HashMap<>();
        assignments.put(DependentListBounds.class.getTypeParameters()[0], cyclic);
        assignments.put(variable, TypeUtils.parameterize(List.class, element));
        assertDoesNotThrow(() -> TypeUtils.typesSatisfyVariables(assignments));
    }

    /**
     * Tests that checking a variable against its own bound terminates even when the bound reports itself as its owner.
     * This synthetic owner cycle cannot occur in Java source.
     *
     * @see ParameterizedType#getOwnerType()
     * @see TypeVariable#getBounds()
     * @see TypeUtils#typesSatisfyVariables(Map)
     */
    @Test
    void testTypesSatisfyVariablesCyclicOwnerIdenticalBound() {
        final CyclicParameterizedType bound = new CyclicParameterizedType(List.class, Map.class.getTypeParameters()[0]);
        bound.setOwnerType(bound);
        final TypeVariable<?> variable = newTypeVariable("N", bound, false);
        assertTrue(TypeUtils.typesSatisfyVariables(Collections.singletonMap(variable, bound)));
    }

    /**
     * Tests both wildcard directions when the generic superclass chain contains a cycle.
     * The classes extend {@link LoaderParent} in the erased hierarchy. Only their synthetic {@code Signature}
     * attributes form a cycle. The lookup must terminate and treat the unresolved owner as raw.
     *
     * <p>
     * Starting at {@code A}, the lookup remembers {@code B} through {@code E} in local variables and records {@code F}
     * in an identity set. The longer chains then revisit either {@code E} or {@code F} to exercise both checks after
     * the set has been allocated.
     * </p>
     *
     * @param chain The class names in traversal order, ending with the first repeated class.
     * @param upper Whether to check an upper wildcard bound or a lower one.
     * @param tempDir The directory for generated classes and the child JVM log.
     * @throws Exception If generating the classes or running the child JVM fails.
     * @see Class#getGenericSuperclass()
     * @see CyclicSuperclass#main(String[])
     * @see #subclassBytes(String, String, String)
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jvms/se8/html/jvms-4.html#jvms-4.7.9">JVMS 4.7.9, The Signature Attribute</a>
     */
    @ParameterizedTest(name = "[{index}] {0}, upper = {1}")
    @CsvSource({ "A -> A, false", "A -> A, true", "A -> B -> A, false", "A -> B -> A, true",
            "A -> B -> C -> D -> E -> F -> E, false", "A -> B -> C -> D -> E -> F -> E, true",
            "A -> B -> C -> D -> E -> F -> F, false", "A -> B -> C -> D -> E -> F -> F, true" })
    void testTypesSatisfyVariablesCyclicSuperclassSignature(final String chain, final boolean upper, @TempDir final Path tempDir) throws Exception {
        final String parent = LoaderParent.class.getName().replace('.', '/');
        final String[] names = chain.split(" -> ");
        for (int i = 0; i < names.length - 1; i++) {
            Files.write(tempDir.resolve(names[i] + ".class"), subclassBytes(names[i], parent, "L" + names[i + 1] + ";"));
        }
        // Pass the directory separately because its path may contain the classpath separator.
        assertChildJvm(CyclicSuperclass.class, tempDir, ArrayUtils.insert(0, names, tempDir.toUri().toASCIIString(), Boolean.toString(upper)));
    }

    /**
     * Tests both wildcard directions when a long chain of type variable bounds qualifies an inherited member.
     * Each variable has the members of its bound (JLS 4.4). If the chain ends at raw {@code Outer}, the inherited
     * member denotes raw {@code Outer.Inner}. If it ends at {@code Outer<String>}, raw {@code Outer.Inner} is
     * not a subtype of the inherited {@code Outer<String>.Inner} (JLS 4.8 and 4.10.2).
     *
     * @param upper Whether to check an upper wildcard bound or a lower one.
     * @param raw Whether the last bound is raw and the candidate satisfies the wildcard.
     * @see #testTypesSatisfyVariablesSyntheticTypeVariableOwner()
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.4">JLS 4.4, Type Variables</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.8">JLS 4.8, Raw Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     */
    @ParameterizedTest(name = "[{index}] upper = {0}, raw = {1}")
    @CsvSource({ "false, false", "false, true", "true, false", "true, true" })
    void testTypesSatisfyVariablesDeeplyChainedOwnerBounds(final boolean upper, final boolean raw) {
        Type qualifier = raw ? Outer.class : TypeUtils.parameterize(Outer.class, String.class);
        // This depth reproduced the stack overflow in the recursive traversal on HotSpot 21, 25 and 27 with -Xss256k -Xbatch -XX:TieredStopAtLevel=1.
        for (int i = 0; i < 600; i++) {
            qualifier = newTypeVariable("X" + i, qualifier, false);
        }
        assertEquals(raw, satisfiesInheritedOwner(qualifier, upper));
    }

    /**
     * Tests inherited members after warming up the superclass and type variable traversal paths.
     * Both paths preserve the distinction between raw {@code Outer.Inner} and {@code Outer<String>.Inner}
     * regardless of the length of the chain (JLS 4.4, 4.8 and 8.5).
     *
     * @param warmup A shorter chain with the same kind of owner.
     * @param qualifier The deep qualifier of {@code Outer.Child}.
     * @param upper Whether to check an upper wildcard bound or a lower one.
     * @param raw Whether the inherited member is raw.
     * @see #satisfiesInheritedOwner(Type, boolean)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.4">JLS 4.4, Type Variables</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.8">JLS 4.8, Raw Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-8.html#jls-8.5">JLS 8.5, Member Type Declarations</a>
     */
    @ParameterizedTest(name = "[{index}] qualifier = {1}, upper = {2}, raw = {3}")
    @MethodSource
    void testTypesSatisfyVariablesDeeplyInheritedOwner(final Type warmup, final Type qualifier, final boolean upper, final boolean raw) {
        for (int i = 0; i < 50; i++) {
            assertEquals(raw, satisfiesInheritedOwner(warmup, upper));
        }
        assertEquals(raw, satisfiesInheritedOwner(qualifier, upper));
    }

    /**
     * Tests both wildcard directions when the declaring class is accessible but a lazy {@link ParameterizedType} denies access to its owner.
     *
     * @param declaration The class declaring the upper or lower wildcard bound.
     * @see Class#getDeclaringClass()
     * @see ParameterizedType#getOwnerType()
     * @see SecurityException
     */
    @ParameterizedTest
    @ValueSource(classes = { ChainedUpperBound.class, ChainedLowerBound.class })
    void testTypesSatisfyVariablesDeniedLazyOwnerAccess(final Class<?> declaration) {
        assertSame(Outer.class, Outer.Inner.class.getDeclaringClass());
        assertInaccessibleOwner(declaration, Outer.Inner.class, () -> {
            throw new SecurityException(Outer.class.getName());
        }, SecurityException.class);
    }

    /**
     * Tests both wildcard directions when the member's class loader denies access to the declaring class's package.
     *
     * @param declaration The class declaring the upper or lower wildcard bound.
     * @throws IOException If reading the member class fails.
     * @see Class#getDeclaringClass()
     * @see SecurityException
     */
    @ParameterizedTest
    @ValueSource(classes = { ChainedUpperBound.class, ChainedLowerBound.class })
    void testTypesSatisfyVariablesDeniedOwnerAccess(final Class<?> declaration) throws IOException {
        final String packagePrefix = Outer.class.getPackage().getName() + ".";
        final Class<?> member = new FixtureClassLoader() {
            @Override
            protected Class<?> findClass(final String name) throws ClassNotFoundException {
                if (name.startsWith(packagePrefix)) {
                    throw new SecurityException(name);
                }
                return super.findClass(name);
            }
        }.define(classBytes(Outer.Inner.class));
        assertInaccessibleOwner(declaration, member, member::getDeclaringClass, SecurityException.class);
    }

    /**
     * Tests that matching {@code U[]} at one position does not satisfy an independent bound (JLS 4.5 and 4.5.1).
     * After substituting {@code T = U}, the other map argument or the owner's argument still contains the original
     * {@code T[]}, which need not be a supertype of {@code U[]}. For {@code S = U}, the raw bound on {@code U}
     * does not establish that {@code U} is a subtype of {@code List<String>} (JLS 4.8 and 5.1.9).
     *
     * @param component The component variable assigned to {@code U}.
     * @param variable The variable whose bound is checked.
     * @param candidate The proposed assignment.
     * @see DependentArrayBounds
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.8">JLS 4.8, Raw Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.9">JLS 5.1.9, Unchecked Conversion</a>
     */
    @ParameterizedTest
    @MethodSource
    void testTypesSatisfyVariablesDependentArrayBounds(final TypeVariable<?> component, final TypeVariable<?> variable, final Type candidate) {
        final Map<TypeVariable<?>, Type> assignments = new HashMap<>();
        assignments.put(component, ListVariableBounds.class.getTypeParameters()[1]);
        assignments.put(variable, candidate);
        assertFalse(TypeUtils.typesSatisfyVariables(assignments));
    }

    /**
     * Tests substitution of {@code T extends List} in a generic array or nested wildcard before checking the lower bound.
     *
     * <p>
     * With {@code T = List<String>}, the lower bounds become {@code List<String>[]} and {@code List<? extends List<String>>} (JLS 4.5).
     * For {@code ? super T[]} to contain {@code List<String>[]} or {@code ? super List<String>[]}, {@code T[]} must be a subtype
     * of {@code List<String>[]} (JLS 4.5.1 and 4.10.3). Both candidates fail for {@code T = List<Integer>} because
     * {@code List<Integer>} is not a subtype of {@code List<String>} (JLS 4.10.2). They also fail for raw {@code List}
     * because converting {@code List[]} to {@code List<String>[]} requires unchecked conversion (JLS 4.8 and 5.1.9).
     * </p>
     *
     * <p>
     * For {@code N}, mapping {@code T} to {@code List<Integer>} gives the lower bound {@code List<? extends List<Integer>>}.
     * Both {@code List<? extends List<String>>} and {@code ? super List<? extends List<String>>} fail because
     * {@code ? extends List<String>} does not contain {@code ? extends List<Integer>} (JLS 4.5.1 and 4.10.2).
     * </p>
     *
     * <p>
     * Mapping {@code T} to raw {@code List} gives the lower bound {@code List<? extends List>}.
     * Both a fixed argument and a lower-bounded wildcard can use this type. Using {@code List<? extends List<String>>}
     * instead would require raw {@code List} to be a subtype of {@code List<String>} (JLS 4.5.1 and 4.10.2).
     * </p>
     *
     * @param variable The variable whose bound is checked.
     * @param assignment The assignment for {@code T}.
     * @param element The candidate list element type.
     * @param expected Whether the candidate satisfies the substituted bound.
     * @see #testTypesSatisfyVariablesInheritedArrayWildcardBounds()
     * @see #testTypesSatisfyVariablesInheritedDependentListBounds()
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.8">JLS 4.8, Raw Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.3">JLS 4.10.3, Subtyping among Array Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.9">JLS 5.1.9, Unchecked Conversion</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.10">JLS 5.1.10, Capture Conversion</a>
     */
    @ParameterizedTest(name = "[{index}] {0} = List<{2}>, T = {1}: {3}")
    @MethodSource({ "testTypesSatisfyVariablesDependentListBounds", "testTypesSatisfyVariablesInheritedDependentListBounds",
            "testTypesSatisfyVariablesDependentListBoundsMixedArrays", "testTypesSatisfyVariablesInheritedArrayWildcardBounds" })
    void testTypesSatisfyVariablesDependentListBounds(final TypeVariable<?> variable, final Type assignment, final Type element, final boolean expected) {
        final Map<TypeVariable<?>, Type> assignments = new HashMap<>();
        assignments.put(DependentListBounds.class.getTypeParameters()[0], assignment);
        assignments.put(variable, TypeUtils.parameterize(List.class, element));
        assertEquals(expected, TypeUtils.typesSatisfyVariables(assignments));
    }

    /**
     * Tests that checking {@code A extends List<? super T[]>} preserves the iteration order of an access-ordered map.
     * Calling {@link LinkedHashMap#get(Object)} for {@code T} moves it to the end and invalidates the iterator before it reaches {@code N}.
     * Both array arguments satisfy the bound on {@code A}, so the result depends on {@code N}.
     *
     * @param element The fixed or lower-bounded wildcard argument of {@code A}.
     * @param nestedElement The element type of {@code N}.
     * @param expected Whether {@code N} satisfies its bound.
     * @see LinkedHashMap#LinkedHashMap(int, float, boolean)
     * @see TypeUtils#typesSatisfyVariables(Map)
     */
    @ParameterizedTest(name = "A = List<{0}>, N = List<{1}>: {2}")
    @MethodSource
    void testTypesSatisfyVariablesDependentListBoundsAccessOrder(final Type element, final Class<?> nestedElement, final boolean expected) {
        final TypeVariable<?>[] variables = DependentListBounds.class.getTypeParameters();
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>(16, 0.75f, true);
        assignments.put(variables[0], TypeUtils.parameterize(List.class, String.class));
        assignments.put(variables[1], TypeUtils.parameterize(List.class, element));
        assignments.put(variables[2], TypeUtils.parameterize(List.class, nestedElement));
        assertEquals(expected, TypeUtils.typesSatisfyVariables(assignments));
        assertArrayEquals(variables, assignments.keySet().toArray());
    }

    /**
     * Tests a mapped array lower bound when an inherited type argument exceeds the JVM array dimension limit.
     *
     * <p>
     * With {@code T = ArrayValues<K>}, {@code T} inherits {@code List<K[]>} (JLS 4.10.2). The wildcard {@code ?} contains
     * {@code K[]}, while the fixed argument {@code String} contains only itself (JLS 4.5.1). Thus {@code ? super T[]} contains
     * {@code List<?>[]} and excludes {@code List<String>[]} (JLS 4.10.3). When {@code K} has 255 dimensions, the comparison
     * must avoid constructing an array class for {@code K[]} (JVMS 4.3.2).
     * </p>
     *
     * @see DependentListBounds
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.3">JLS 4.10.3, Subtyping among Array Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jvms/se8/html/jvms-4.html#jvms-4.3.2">JVMS 4.3.2, Field Descriptors</a>
     */
    @Test
    void testTypesSatisfyVariablesDependentListBoundsMaximumDimensions() {
        final TypeVariable<?>[] variables = DependentListBounds.class.getTypeParameters();
        final Type component = Array.newInstance(String.class, new int[255]).getClass();
        final Type anyList = TypeUtils.parameterize(List.class, TypeUtils.WILDCARD_ALL);
        final Type strings = TypeUtils.parameterize(List.class, String.class);
        final Map<TypeVariable<?>, Type> assignments = new HashMap<>();
        assignments.put(variables[0], TypeUtils.parameterize(ArrayValues.class, component));
        assignments.put(variables[1], TypeUtils.parameterize(List.class, TypeUtils.genericArrayType(anyList)));
        assertTrue(TypeUtils.typesSatisfyVariables(assignments));
        assignments.put(variables[1], TypeUtils.parameterize(List.class, TypeUtils.genericArrayType(strings)));
        assertFalse(TypeUtils.typesSatisfyVariables(assignments));
    }

    /**
     * Tests {@code A extends List<? super T[]>} with {@code A} first in the map so the lookup must reach the second entry to find {@code T}.
     * With {@code T} mapped to raw {@code List}, the wildcard {@code ? super T[]} contains both {@code List[]} and {@code ? super List[]}.
     * It excludes both forms with {@code List<String>[]} because converting {@code List[]} to {@code List<String>[]} requires unchecked conversion
     * (JLS 4.5.1 and 5.1.9).
     *
     * @param element The fixed or lower-bounded wildcard argument of {@code A}.
     * @param expected Whether {@code A} satisfies its bound.
     * @see LinkedHashMap
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.9">JLS 5.1.9, Unchecked Conversion</a>
     */
    @ParameterizedTest(name = "A = List<{0}>, T = List: {1}")
    @MethodSource
    void testTypesSatisfyVariablesDependentListBoundsRawArray(final Type element, final boolean expected) {
        final TypeVariable<?>[] variables = DependentListBounds.class.getTypeParameters();
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
        assignments.put(variables[1], TypeUtils.parameterize(List.class, element));
        assignments.put(variables[0], List.class);
        assertEquals(expected, TypeUtils.typesSatisfyVariables(assignments));
    }

    /**
     * Tests that substituting a nested wildcard bound preserves the order of an access-ordered map.
     * Calling {@link LinkedHashMap#get(Object)} for {@code U} while checking {@code N}
     * would move {@code U} to the end and invalidate the iterator before it reaches {@code T}.
     *
     * @see DependentListBounds
     * @see LinkedHashMap#LinkedHashMap(int, float, boolean)
     * @see TypeUtils#typesSatisfyVariables(Map)
     */
    @Test
    void testTypesSatisfyVariablesDependentListBoundsVariableAccessOrder() {
        final TypeVariable<?>[] variables = DependentListBounds.class.getTypeParameters();
        final TypeVariable<?> u = ListVariableBounds.class.getTypeParameters()[1];
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>(16, 0.75f, true);
        assignments.put(u, TypeUtils.parameterize(List.class, String.class));
        assignments.put(variables[2], TypeUtils.parameterize(List.class, listExtending(u)));
        assignments.put(variables[0], u);
        final Object[] order = assignments.keySet().toArray();
        assertTrue(TypeUtils.typesSatisfyVariables(assignments));
        assertArrayEquals(order, assignments.keySet().toArray());
    }

    /**
     * Tests that an array lower bound substitutes its component without substituting the candidate's original variable.
     *
     * <p>
     * Mapping {@code T} to an independent {@code U} changes {@code List<? super T[]>} to {@code List<? super U[]>} (JLS 4.5).
     * It does not replace {@code T} in {@code List<T[]>} or {@code List<? super T[]>}. Both candidates require {@code U[]}
     * to be a subtype of {@code T[]} (JLS 4.5.1 and 4.10.3), which does not follow from their shared {@code List} upper bound (JLS 4.10.2).
     * Both forms remain valid for self-mapping or a declared {@code U extends T}, and {@code Object[]} remains a supertype of {@code U[]}.
     * </p>
     *
     * @param assignment The type variable assigned to {@code T}.
     * @param element The fixed array or lower-bounded wildcard argument.
     * @param expected Whether the candidate satisfies the substituted lower bound.
     * @see DependentListBounds
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.3">JLS 4.10.3, Subtyping among Array Types</a>
     */
    @ParameterizedTest(name = "T = {0}, A = List<{1}>: {2}")
    @MethodSource
    void testTypesSatisfyVariablesDependentListBoundsCompanionArray(final Type assignment, final Type element, final boolean expected) {
        final TypeVariable<?>[] variables = DependentListBounds.class.getTypeParameters();
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
        assignments.put(variables[0], assignment);
        assignments.put(variables[1], TypeUtils.parameterize(List.class, element));
        assertEquals(expected, TypeUtils.typesSatisfyVariables(assignments));
    }

    /**
     * Tests that unresolved mapped-variable bounds preserve a later companion's rejection.
     *
     * <p>
     * The candidate array initially passes assignability. An invalid {@code Number} assignment must still reject the map
     * if the mapped variable's bounds cannot be inspected.
     * </p>
     *
     * @param failure The failure to simulate when reading the mapped variable's bounds.
     * @throws ReflectiveOperationException If the failure cannot be constructed.
     * @see TypeVariable#getBounds()
     * @see InternalError
     * @see TypeUtils#typesSatisfyVariables(Map)
     */
    @ParameterizedTest
    @ValueSource(classes = { IllegalArgumentException.class, UnsupportedOperationException.class, InternalError.class })
    void testTypesSatisfyVariablesDependentListBoundsCompanionArrayUnresolved(final Class<? extends Throwable> failure)
            throws ReflectiveOperationException {
        final Throwable error = failure.getDeclaredConstructor().newInstance();
        final TypeVariable<?> mapped = (TypeVariable<?>) Proxy.newProxyInstance(getClass().getClassLoader(), new Class<?>[] { TypeVariable.class },
                (proxy, method, args) -> {
                    switch (method.getName()) {
                    case "getBounds":
                        throw error;
                    case "getName":
                    case "toString":
                        return "U";
                    case "hashCode":
                        return "U".hashCode();
                    case "equals":
                        return proxy == args[0];
                    case "getGenericDeclaration":
                        return TypeUtilsTest.class;
                    default:
                        throw new AssertionError(method);
                    }
                });
        final TypeVariable<?>[] variables = DependentListBounds.class.getTypeParameters();
        final Type array = TypeUtils.genericArrayType(variables[0]);
        for (final Type element : Arrays.asList(array, TypeUtils.wildcardType().withLowerBounds(array).build())) {
            final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
            assignments.put(variables[1], TypeUtils.parameterize(List.class, element));
            assignments.put(DependentBounds.class.getTypeParameters()[0], String.class);
            assignments.put(variables[0], mapped);
            assertFalse(TypeUtils.typesSatisfyVariables(assignments));
        }
    }

    /**
     * Tests that a nested lower bound substitutes its upper-bound variable without substituting the candidate's original variable.
     *
     * <p>
     * Mapping {@code T} to an independent {@code U} changes the lower bound {@code List<? extends T>} to {@code List<? extends U>} (JLS 4.5).
     * A candidate {@code List<List<? extends T>>} or {@code List<? super List<? extends T>>} still contains the original {@code T}.
     * Both candidates require {@code U} to be a subtype of {@code T} (JLS 4.5.1 and 4.10.2), which does not follow from a shared {@code List} bound.
     * Self-mapping, a declared {@code U extends T}, and candidates with a nested {@code ? extends Object} remain valid.
     * The same rules apply when a candidate reuses the reflected lower-bound object, its enclosing wildcard, or the entire bound.
     * </p>
     *
     * @param assignment The type variable assigned to {@code T}.
     * @param candidate The proposed assignment for {@code N}.
     * @param expected Whether the candidate satisfies the substituted lower bound.
     * @see DependentListBounds
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     */
    @ParameterizedTest(name = "[{index}] T = {0}, N = {1}: {2}")
    @MethodSource
    void testTypesSatisfyVariablesDependentListBoundsCompanionNested(final Type assignment, final Type candidate, final boolean expected) {
        final TypeVariable<?>[] variables = DependentListBounds.class.getTypeParameters();
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
        assignments.put(variables[0], assignment);
        assignments.put(variables[2], candidate);
        assertEquals(expected, TypeUtils.typesSatisfyVariables(assignments));
    }

    /**
     * Tests sorted-map lookup of an external variable when checking a nested lower bound.
     * An identical nested type preserves the initial result, while a separately constructed type retains the native lookup exception.
     *
     * @param <T> The method variable absent from the map.
     * @param wildcard Whether the candidate uses a lower-bounded wildcard.
     * @param valid Whether the companion satisfies its {@code Number} bound.
     * @param identical Whether the candidate reuses the reflected nested lower bound.
     * @see TypeVariable#getGenericDeclaration()
     * @see TreeMap#get(Object)
     * @see ClassCastException
     */
    @ParameterizedTest(name = "[{index}] wildcard = {0}, valid = {1}, identical = {2}")
    @CsvSource({ "false, false, true", "false, true, true", "true, false, true", "true, true, true",
            "false, false, false", "false, true, false", "true, false, false", "true, true, false" })
    <T extends List> void testTypesSatisfyVariablesDependentListBoundsCompanionNestedIdenticalSortedMap(final boolean wildcard, final boolean valid,
            final boolean identical) {
        /**
         * Declares class variables whose nested lower bound refers to the enclosing method's variable.
         *
         * @param <N> The list with the nested lower bound.
         * @param <Z> The companion checked after {@code N}.
         */
        class Bounds<N extends List<? super List<? extends T>>, Z extends Number> {
        }
        final TypeVariable<?>[] variables = Bounds.class.getTypeParameters();
        final ParameterizedType bound = (ParameterizedType) variables[0].getBounds()[0];
        final ParameterizedType lower = (ParameterizedType) ((WildcardType) bound.getActualTypeArguments()[0]).getLowerBounds()[0];
        final Type original = ((WildcardType) lower.getActualTypeArguments()[0]).getUpperBounds()[0];
        final Comparator<TypeVariable<?>> comparator = Comparator.comparing((TypeVariable<?> variable) ->
                ((Class<?>) variable.getGenericDeclaration()).getName()).thenComparing(TypeVariable::getName);
        final Map<TypeVariable<?>, Type> assignments = new TreeMap<>(comparator);
        final Type nested = identical ? lower : listExtending(original);
        final Type element = wildcard ? TypeUtils.wildcardType().withLowerBounds(nested).build() : nested;
        assignments.put(variables[0], TypeUtils.parameterize(List.class, element));
        assignments.put(variables[1], valid ? Integer.class : String.class);
        assertThrows(ClassCastException.class, () -> assignments.get(original));
        if (identical) {
            assertEquals(valid, TypeUtils.typesSatisfyVariables(assignments));
        } else {
            assertThrows(ClassCastException.class, () -> TypeUtils.typesSatisfyVariables(assignments));
        }
    }

    /**
     * Tests that unavailable arguments of an identical nested lower bound preserve the initial assignability result.
     *
     * @param failure The failure to simulate when inspecting the nested type.
     * @throws ReflectiveOperationException If the failure cannot be constructed.
     * @see ParameterizedType#getActualTypeArguments()
     * @see TypeUtils#typesSatisfyVariables(Map)
     */
    @ParameterizedTest
    @ValueSource(classes = { IllegalArgumentException.class, UnsupportedOperationException.class })
    void testTypesSatisfyVariablesDependentListBoundsCompanionNestedIdenticalUnresolved(final Class<? extends RuntimeException> failure)
            throws ReflectiveOperationException {
        final RuntimeException error = failure.getDeclaredConstructor().newInstance();
        final ParameterizedType lower = new ParameterizedType() {
            @Override
            public Type[] getActualTypeArguments() {
                throw error;
            }

            @Override
            public Type getOwnerType() {
                return null;
            }

            @Override
            public Type getRawType() {
                return List.class;
            }
        };
        final Type bound = TypeUtils.parameterize(List.class, TypeUtils.wildcardType().withLowerBounds(lower).build());
        final TypeVariable<?> variable = newTypeVariable("N", bound, false);
        for (final Type element : Arrays.asList(lower, TypeUtils.wildcardType().withLowerBounds(lower).build())) {
            final Type candidate = TypeUtils.parameterize(List.class, element);
            assertTrue(TypeUtils.typesSatisfyVariables(Collections.singletonMap(variable, candidate)));
        }
    }

    /**
     * Tests that an identical wildcard leaves unavailable lower-bound metadata and unrelated upper bounds unresolved.
     *
     * @param failure The failure to simulate when reading the lower bounds.
     * @throws ReflectiveOperationException If the failure cannot be constructed.
     * @see WildcardType#getLowerBounds()
     * @see WildcardType#getUpperBounds()
     * @see TypeUtils#typesSatisfyVariables(Map)
     */
    @ParameterizedTest
    @ValueSource(classes = { IllegalArgumentException.class, UnsupportedOperationException.class })
    void testTypesSatisfyVariablesDependentListBoundsCompanionNestedIdenticalWildcardUnresolved(final Class<? extends RuntimeException> failure)
            throws ReflectiveOperationException {
        final RuntimeException error = failure.getDeclaredConstructor().newInstance();
        final WildcardType wildcard = new WildcardType() {
            @Override
            public Type[] getLowerBounds() {
                throw error;
            }

            @Override
            public Type[] getUpperBounds() {
                throw new AssertionError("The identical wildcard's upper bounds must remain unresolved");
            }
        };
        final ParameterizedType bound = TypeUtils.parameterize(List.class, wildcard);
        final TypeVariable<?> variable = newTypeVariable("N", bound, false);
        assertTrue(TypeUtils.typesSatisfyVariables(Collections.singletonMap(variable, bound)));
    }

    /**
     * Tests that unresolved mapped-variable bounds preserve a later companion's rejection for a nested lower bound.
     *
     * @param failure The failure to simulate when reading the mapped variable's bounds.
     * @throws ReflectiveOperationException If the failure cannot be constructed.
     * @see TypeVariable#getBounds()
     * @see InternalError
     * @see TypeUtils#typesSatisfyVariables(Map)
     */
    @ParameterizedTest
    @ValueSource(classes = { IllegalArgumentException.class, UnsupportedOperationException.class, InternalError.class })
    void testTypesSatisfyVariablesDependentListBoundsCompanionNestedUnresolved(final Class<? extends Throwable> failure)
            throws ReflectiveOperationException {
        final Throwable error = failure.getDeclaredConstructor().newInstance();
        final TypeVariable<?> mapped = (TypeVariable<?>) Proxy.newProxyInstance(getClass().getClassLoader(), new Class<?>[] { TypeVariable.class },
                (proxy, method, args) -> {
                    switch (method.getName()) {
                    case "getBounds":
                        throw error;
                    case "getName":
                    case "toString":
                        return "U";
                    case "hashCode":
                        return "U".hashCode();
                    case "equals":
                        return proxy == args[0];
                    case "getGenericDeclaration":
                        return TypeUtilsTest.class;
                    default:
                        throw new AssertionError(method);
                    }
                });
        final TypeVariable<?>[] variables = DependentListBounds.class.getTypeParameters();
        final ParameterizedType bound = (ParameterizedType) variables[2].getBounds()[0];
        final Type reflected = ((WildcardType) bound.getActualTypeArguments()[0]).getLowerBounds()[0];
        for (final Type nested : Arrays.asList(listExtending(variables[0]), reflected)) {
            for (final Type element : Arrays.asList(nested, TypeUtils.wildcardType().withLowerBounds(nested).build())) {
                final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
                assignments.put(variables[2], TypeUtils.parameterize(List.class, element));
                assignments.put(DependentBounds.class.getTypeParameters()[0], String.class);
                assignments.put(variables[0], mapped);
                assertFalse(TypeUtils.typesSatisfyVariables(assignments));
            }
        }
    }

    /**
     * Tests that a denied lookup of the candidate's external variable propagates the original exception without retrying.
     *
     * <p>
     * For an inherited {@code List<Y>}, the lookup can fail whether the variable in {@code Y} matches the one assigned to {@code X}
     * or is independent of it. Neither a successful nor a failed comparison may hide the denied lookup.
     * </p>
     *
     * @param wildcard Whether the candidate uses a lower-bounded wildcard.
     * @param inherited Whether to check a {@code SecondList} through its {@code List<Y>} supertype.
     * @param matching Whether the candidate uses the same external variable as the substituted bound.
     * @see TreeMap#get(Object)
     * @see SecurityException
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     */
    @ParameterizedTest(name = "[{index}] wildcard = {0}, inherited = {1}, matching = {2}")
    @CsvSource({ "false, false, false", "true, false, false", "false, true, false", "true, true, false", "false, true, true", "true, true, true" })
    void testTypesSatisfyVariablesDependentListBoundsExternalVariableDeniedLookup(final boolean wildcard, final boolean inherited, final boolean matching) {
        final TypeVariable<?>[] external = ListVariableBounds.class.getTypeParameters();
        final TypeVariable<?> upper = external[matching ? 1 : 0];
        final Type nested = listExtending(upper);
        final Type element = wildcard ? TypeUtils.wildcardType().withLowerBounds(nested).build() : nested;
        final SecurityException denied = new SecurityException("Candidate lookup denied");
        final AtomicInteger lookups = new AtomicInteger();
        final Map<TypeVariable<?>, Type> assignments = new TreeMap<TypeVariable<?>, Type>(Comparator.comparing(TypeVariable::getName)) {
            private static final long serialVersionUID = 1L;

            @Override
            public Type get(final Object key) {
                if (upper.equals(key)) {
                    lookups.incrementAndGet();
                    throw denied;
                }
                return super.get(key);
            }
        };
        if (inherited) {
            final Class<?> source = WildcardUpperBounds.SecondList.class;
            assignments.put(source.getTypeParameters()[0], external[1]);
            assignments.put(WildcardUpperBounds.SecondList.Bounds.class.getTypeParameters()[0], TypeUtils.parameterize(source, external[1], element));
        } else {
            final TypeVariable<?>[] variables = DependentListBounds.class.getTypeParameters();
            assignments.put(variables[0], external[1]);
            assignments.put(variables[2], TypeUtils.parameterize(List.class, element));
        }
        assertSame(denied, assertThrows(SecurityException.class, () -> TypeUtils.typesSatisfyVariables(assignments)));
        assertEquals(1, lookups.get());
    }

    /**
     * Tests that validation throws {@link IllegalArgumentException} when both the declared upper-bound variable {@code T}
     * and the candidate's external variable {@code U} are unassigned.
     *
     * @param wildcard Whether the candidate uses a lower-bounded wildcard.
     * @see DependentListBounds
     * @see ListVariableBounds
     * @see TypeUtils#typesSatisfyVariables(Map)
     */
    @ParameterizedTest
    @ValueSource(booleans = { false, true })
    void testTypesSatisfyVariablesDependentListBoundsExternalVariableMissingAssignment(final boolean wildcard) {
        final TypeVariable<?> n = DependentListBounds.class.getTypeParameters()[2];
        final Type nested = listExtending(ListVariableBounds.class.getTypeParameters()[1]);
        final Type element = wildcard ? TypeUtils.wildcardType().withLowerBounds(nested).build() : nested;
        final Type candidate = TypeUtils.parameterize(List.class, element);
        assertThrows(IllegalArgumentException.class, () -> TypeUtils.typesSatisfyVariables(Collections.singletonMap(n, candidate)));
    }

    /**
     * Tests that a direct {@code ? super T} bound retains the existing missing-assignment check after substitution.
     *
     * <p>
     * Substituting {@code T = List<? extends U>} inserts the entire replacement. A separate {@code U = W} assignment
     * must not rewrite the inserted {@code U} to match the candidate's {@code W} (JLS 4.5). Conversely, for a replacement
     * {@code List<? super List<? extends U>>}, comparing the inner lower bounds reverses the direction again (JLS 4.5.1).
     * The candidate's {@code W} must not be replaced by a separate {@code W = U} assignment.
     * </p>
     *
     * @param wildcard Whether the candidate uses a lower-bounded wildcard.
     * @param nested Whether the replacement itself contains a wildcard lower bound.
     * @see ChainedLowerBound
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     */
    @ParameterizedTest(name = "[{index}] wildcard = {0}, nested = {1}")
    @CsvSource({ "false, false", "false, true", "true, false", "true, true" })
    void testTypesSatisfyVariablesDependentListBoundsExternalVariableSubstituteOnce(final boolean wildcard, final boolean nested) {
        final TypeVariable<?>[] variables = ChainedLowerBound.class.getTypeParameters();
        final TypeVariable<?> u = ListVariableBounds.class.getTypeParameters()[1];
        final TypeVariable<?> w = DependentListBounds.class.getTypeParameters()[0];
        final Type replacement = nested ? TypeUtils.parameterize(List.class, TypeUtils.wildcardType().withLowerBounds(listExtending(u)).build())
                : listExtending(u);
        final Type candidate = nested ? TypeUtils.parameterize(List.class, TypeUtils.wildcardType().withLowerBounds(listExtending(w)).build())
                : listExtending(w);
        final Type element = wildcard ? TypeUtils.wildcardType().withLowerBounds(candidate).build() : candidate;
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
        assignments.put(variables[0], replacement);
        assignments.put(nested ? w : u, nested ? u : w);
        assignments.put(variables[2], TypeUtils.parameterize(List.class, element));
        assertThrows(IllegalArgumentException.class, () -> TypeUtils.typesSatisfyVariables(assignments));
    }

    /**
     * Tests a nested lower bound against an inherited list argument that retains the original variable.
     *
     * <p>
     * {@code SecondList<X, Y>} inherits {@code List<Y>} (JLS 4.10.2). Mapping {@code X} to itself preserves the bound
     * {@code List<? super List<? extends X>>} of {@code N} (JLS 4.5 and 4.5.2). Both {@code List<? extends X>} and the capture of
     * {@code ? super List<? extends X>} satisfy the required lower bound (JLS 4.5.1 and 5.1.10).
     * </p>
     *
     * <p>
     * Mapping {@code X} to {@code String} changes the required lower bound to {@code List<? extends String>}.
     * The candidate's own {@code X} remains free, so {@code ? extends X} need not contain {@code ? extends String} (JLS 4.5.1).
     * </p>
     *
     * @param wildcard Whether the candidate uses a lower-bounded wildcard.
     * @param selfAssignment Whether to map {@code X} to itself instead of {@code String}.
     * @see WildcardUpperBounds.SecondList.Bounds
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.2">JLS 4.5.2, Members and Constructors of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.10">JLS 5.1.10, Capture Conversion</a>
     */
    @ParameterizedTest(name = "[{index}] wildcard = {0}, selfAssignment = {1}")
    @CsvSource({ "false, false", "false, true", "true, false", "true, true" })
    void testTypesSatisfyVariablesDependentListBoundsInheritedArgument(final boolean wildcard, final boolean selfAssignment) {
        final Class<?> source = WildcardUpperBounds.SecondList.class;
        final TypeVariable<?> x = source.getTypeParameters()[0];
        final Type nested = listExtending(x);
        final Type element = wildcard ? TypeUtils.wildcardType().withLowerBounds(nested).build() : nested;
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
        assignments.put(x, selfAssignment ? x : String.class);
        assignments.put(WildcardUpperBounds.SecondList.Bounds.class.getTypeParameters()[0], TypeUtils.parameterize(source, x, element));
        assertEquals(selfAssignment, TypeUtils.typesSatisfyVariables(assignments));
    }

    /**
     * Tests inherited list elements against upper and lower bounds on {@code X[]} and {@code List<X>}.
     *
     * <p>
     * Mapping {@code X} to itself preserves the declared wildcard, which contains both itself and its explicit bound (JLS 4.5.1).
     * When the candidate uses a wildcard, its capture retains the corresponding upper or lower bound (JLS 5.1.10).
     * </p>
     *
     * <p>
     * Mapping {@code X} to {@code String} changes the required bound while the candidate's element still refers to the original
     * {@code X} (JLS 4.5 and 4.5.2). An unconstrained {@code X} gives no subtype relationship between {@code X[]} and {@code String[]}
     * in either direction, and {@code List} is invariant in its element type (JLS 4.10.2 and 4.10.3).
     * </p>
     *
     * @param variable The variable declaring the list bound.
     * @param element The fixed or wildcard element type inherited from {@code SecondList}.
     * @param assignment The assignment for {@code X}.
     * @param expected Whether the candidate satisfies the bound.
     * @see WildcardUpperBounds.SecondList.ArrayAndListBounds
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.2">JLS 4.5.2, Members and Constructors of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.3">JLS 4.10.3, Subtyping among Array Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.10">JLS 5.1.10, Capture Conversion</a>
     */
    @ParameterizedTest(name = "[{index}] X = {2}, {0} = SecondList<X, {1}>: {3}")
    @MethodSource
    void testTypesSatisfyVariablesDependentListBoundsInheritedArrayAndList(final TypeVariable<?> variable, final Type element, final Type assignment,
            final boolean expected) {
        final Class<?> source = WildcardUpperBounds.SecondList.class;
        final TypeVariable<?> x = source.getTypeParameters()[0];
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
        assignments.put(x, assignment);
        assignments.put(variable, TypeUtils.parameterize(source, x, element));
        assertEquals(expected, TypeUtils.typesSatisfyVariables(assignments));
    }

    /**
     * Tests that the first argument of {@code SecondList<String, Y>} is not substituted again inside {@code Y}.
     *
     * <p>
     * The required lower bound is {@code List<? extends String>}. The inherited element type comes from {@code Y} alone
     * (JLS 4.5 and 4.10.2). The lower bound is a subtype of {@code Object}, but need not be a subtype of {@code List<? extends X>}
     * for a free {@code X}. The same checks apply to a lower-bounded wildcard after capture conversion (JLS 4.5.1 and 5.1.10).
     * </p>
     *
     * @param wildcard Whether the candidate uses a lower-bounded wildcard.
     * @param useObject Whether to use {@code Object} in place of {@code List<? extends X>}.
     * @see WildcardUpperBounds.SecondList.Bounds
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.10">JLS 5.1.10, Capture Conversion</a>
     */
    @ParameterizedTest(name = "[{index}] wildcard = {0}, useObject = {1}")
    @CsvSource({ "false, false", "false, true", "true, false", "true, true" })
    void testTypesSatisfyVariablesDependentListBoundsInheritedSubstituteOnce(final boolean wildcard, final boolean useObject) {
        final Class<?> source = WildcardUpperBounds.SecondList.class;
        final TypeVariable<?> x = source.getTypeParameters()[0];
        final Type fixed = useObject ? Object.class : listExtending(x);
        final Type element = wildcard ? TypeUtils.wildcardType().withLowerBounds(fixed).build() : fixed;
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
        assignments.put(x, String.class);
        assignments.put(WildcardUpperBounds.SecondList.Bounds.class.getTypeParameters()[0], TypeUtils.parameterize(source, String.class, element));
        assertEquals(useObject, TypeUtils.typesSatisfyVariables(assignments));
    }

    /**
     * Tests that comparing an inherited list argument does not follow a swap involving the subtype's parameter.
     *
     * <p>
     * {@code FirstList<X, Y>} inherits {@code List<X>} (JLS 4.10.2). Once the inherited element is known, the target
     * {@code List} has no separate parameter {@code X} to compare. Substituting {@code List<String>} for {@code T} gives the
     * lower bound {@code List<? extends List<String>>}, which is a subtype of {@code List<?>} but not of
     * {@code List<? extends String>} (JLS 4.5 and 4.5.1).
     * </p>
     *
     * @param wildcard Whether the candidate uses a lower-bounded wildcard.
     * @param valid Whether to use {@code List<?>} instead of {@code List<? extends String>} in the inherited argument.
     * @see WildcardUpperBounds.FirstList
     * @see #addSwappedVariables(Map, TypeVariable)
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     */
    @ParameterizedTest(name = "[{index}] wildcard = {0}, valid = {1}")
    @CsvSource({ "false, false", "false, true", "true, false", "true, true" })
    void testTypesSatisfyVariablesDependentListBoundsSwappedArgumentsInherited(final boolean wildcard, final boolean valid) {
        final TypeVariable<?>[] variables = DependentListBounds.class.getTypeParameters();
        final Type nested = valid ? TypeUtils.parameterize(List.class, TypeUtils.WILDCARD_ALL) : listExtending(String.class);
        final Type element = wildcard ? TypeUtils.wildcardType().withLowerBounds(nested).build() : nested;
        final Class<?> source = WildcardUpperBounds.FirstList.class;
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
        assignments.put(variables[0], TypeUtils.parameterize(List.class, String.class));
        assignments.put(variables[2], TypeUtils.parameterize(source, element, Object.class));
        addSwappedVariables(assignments, source.getTypeParameters()[0]);
        assertEquals(valid, TypeUtils.typesSatisfyVariables(assignments));
    }

    /**
     * Tests a bound that depends on a swapped variable after a nested lower bound succeeds.
     *
     * <p>
     * Both forms of the argument for {@code N} satisfy {@code List<? super List<? extends List<String>>>} (JLS 4.5.1 and 4.10.2).
     * Swapping {@code F} with the synthetic variable {@code G} changes the bound of {@code P} from {@code List<F>} to {@code List<G>} (JLS 4.5).
     * The candidate supplies exactly that type.
     * </p>
     *
     * @param wildcard Whether the candidate for {@code N} uses a lower-bounded wildcard.
     * @see ChainedListBound
     * @see DependentListBounds
     * @see #addSwappedVariables(Map, TypeVariable)
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     */
    @ParameterizedTest(name = "[{index}] wildcard = {0}")
    @ValueSource(booleans = { false, true })
    void testTypesSatisfyVariablesDependentListBoundsSwappedArgumentsRequired(final boolean wildcard) {
        final TypeVariable<?>[] variables = DependentListBounds.class.getTypeParameters();
        final Type nested = TypeUtils.parameterize(List.class, TypeUtils.WILDCARD_ALL);
        final Type element = wildcard ? TypeUtils.wildcardType().withLowerBounds(nested).build() : nested;
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
        assignments.put(variables[0], TypeUtils.parameterize(List.class, String.class));
        assignments.put(variables[2], TypeUtils.parameterize(List.class, element));
        final TypeVariable<?>[] bounds = ChainedListBound.class.getTypeParameters();
        addSwappedVariables(assignments, bounds[0]);
        assignments.put(bounds[3], TypeUtils.parameterize(List.class, assignments.get(bounds[0])));
        assertTrue(TypeUtils.typesSatisfyVariables(assignments));
    }

    /**
     * Tests that unrelated swapped variables do not affect validation of a nested lower bound.
     *
     * <p>
     * Assigning {@code List<String>} to {@code T} gives {@code N} the bound {@code List<? super List<? extends List<String>>>} (JLS 4.5).
     * Both {@code List<E>} and {@code List<? super E>} satisfy this bound when {@code List<? extends List<String>>} is a subtype of
     * {@code E} (JLS 4.5.1 and 4.10.2). This holds for {@code List<?>} and fails for {@code List<? extends String>}.
     * Neither {@code F} nor {@code G} occurs in the comparison, so resolving their circular assignments is unnecessary.
     * </p>
     *
     * @param wildcard Whether the candidate uses a lower-bounded wildcard.
     * @param valid Whether to use {@code List<?>} instead of {@code List<? extends String>} as {@code E}.
     * @see DependentListBounds
     * @see #addSwappedVariables(Map, TypeVariable)
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     */
    @ParameterizedTest(name = "[{index}] wildcard = {0}, valid = {1}")
    @CsvSource({ "false, false", "false, true", "true, false", "true, true" })
    void testTypesSatisfyVariablesDependentListBoundsUnrelatedSwappedVariables(final boolean wildcard, final boolean valid) {
        final TypeVariable<?>[] variables = DependentListBounds.class.getTypeParameters();
        final Type nested = valid ? TypeUtils.parameterize(List.class, TypeUtils.WILDCARD_ALL) : listExtending(String.class);
        final Type element = wildcard ? TypeUtils.wildcardType().withLowerBounds(nested).build() : nested;
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
        assignments.put(variables[0], TypeUtils.parameterize(List.class, String.class));
        assignments.put(variables[2], TypeUtils.parameterize(List.class, element));
        addSwappedVariables(assignments, null);
        assertEquals(valid, TypeUtils.typesSatisfyVariables(assignments));
    }

    /**
     * Tests that {@code List<List<String>>} satisfies {@code List<? super List<K>>} when {@code K} is {@code String}.
     */
    @Test
    void testTypesSatisfyVariablesDependentLowerBound() {
        final Type lists = TypeUtils.parameterize(List.class, TypeUtils.parameterize(List.class, String.class));
        final ParameterizedType valid = TypeUtils.parameterize(LowerBound.class, String.class, lists);
        assertTrue(TypeUtils.typesSatisfyVariables(TypeUtils.getTypeArguments(valid)));
    }

    /**
     * Tests that checking a dependent array bound accepts synthetic targets with no type arguments.
     *
     * <p>
     * Raw {@code ArrayList} implements {@code Serializable}, and raw {@code Outer.Inner} is a subtype of itself (JLS 4.8 and 4.10.2).
     * These relationships also hold for their array types (JLS 4.10.3).
     * </p>
     *
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.3">JLS 4.10.3, Subtyping among Array Types</a>
     */
    @Test
    void testTypesSatisfyVariablesDependentRawBounds() {
        final Type serializables = TypeUtils.parameterize(List.class, TypeUtils.genericArrayType(TypeUtils.parameterize(Serializable.class)));
        final Type inners = TypeUtils.parameterize(List.class, TypeUtils.genericArrayType(TypeUtils.parameterize(Outer.Inner.class)));
        final ParameterizedType type = TypeUtils.parameterize(DependentRawBounds.class, ArrayList.class, Outer.Inner.class, serializables, inners);
        assertTrue(TypeUtils.typesSatisfyVariables(TypeUtils.getTypeArguments(type)));
    }

    /**
     * Tests that independent bounds hold both separately and together, including when the owner declares {@code K}.
     *
     * <p>
     * The argument for {@code V} is another parameterization of {@code Owner} or {@code Pair}. Both classes extend
     * {@code ArrayList<Integer>} regardless of their first argument. The assignment for {@code K} therefore has no effect
     * on whether {@code V} satisfies {@code List<Integer>} (JLS 4.5 and 4.10.2).
     * </p>
     *
     * @param field The field declaring the two independent assignments.
     * @throws NoSuchFieldException If the field does not exist.
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     */
    @ParameterizedTest
    @ValueSource(strings = { "withOwner", "withoutOwner" })
    void testTypesSatisfyVariablesIndependentWildcardBounds(final String field) throws NoSuchFieldException {
        final ParameterizedType type = (ParameterizedType) WildcardUpperBounds.class.getDeclaredField(field).getGenericType();
        final Map<TypeVariable<?>, Type> assignments = TypeUtils.getTypeArguments(type);
        assertEquals(2, assignments.size(), type::toString);
        assignments.forEach((variable, argument) ->
                assertTrue(TypeUtils.typesSatisfyVariables(Collections.singletonMap(variable, argument)), variable::getName));
        assertTrue(TypeUtils.typesSatisfyVariables(assignments), type::toString);
    }

    /**
     * Tests an array type introduced by a superclass when {@code K} already has 255 dimensions.
     *
     * <p>
     * {@code ArrayValues<K>} inherits {@code List<K[]>} (JLS 4.10.2). This satisfies {@code List<?>} but fails the bound
     * {@code List<String[]>} (JLS 4.5.1). Neither check requires a 256-dimensional array class, which the JVM cannot represent (JVMS 4.3.2).
     * </p>
     *
     * @param elementType The element type of the candidate list.
     * @param expected Whether the candidate satisfies the substituted bound.
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jvms/se8/html/jvms-4.html#jvms-4.3.2">JVMS 4.3.2, Field Descriptors</a>
     */
    @ParameterizedTest(name = "V = List<{0}>: {1}")
    @MethodSource
    void testTypesSatisfyVariablesInheritedArrayLowerBoundMaximumDimensions(final Type elementType, final boolean expected) {
        final Class<?> componentType = Array.newInstance(String.class, new int[255]).getClass();
        final ParameterizedType candidate = TypeUtils.parameterize(List.class, elementType);
        final ParameterizedType type = TypeUtils.parameterize(InheritedArrayLowerBound.class, componentType, candidate);
        assertEquals(expected, TypeUtils.typesSatisfyVariables(TypeUtils.getTypeArguments(type)));
    }

    /**
     * Tests that an outer wildcard preserves the enclosing declaration's type variable in an inherited list argument.
     *
     * <p>
     * Substituting the arguments of {@code SecondList<List, X>} into its superclass {@code ArrayList<Y>} gives
     * {@code ArrayList<X>} (JLS 4.10.2). The raw {@code List} in the first position does not replace that {@code X} a second time.
     * The same rule applies to {@code FirstList<Y, List>} with the positions reversed.
     * </p>
     *
     * @param declaration The class declaring the field with the outer wildcard.
     * @throws NoSuchFieldException If the field declaring the parameterized type does not exist.
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.10">JLS 5.1.10, Capture Conversion</a>
     */
    @ParameterizedTest
    @ValueSource(classes = { WildcardUpperBounds.FirstList.class, WildcardUpperBounds.SecondList.class })
    void testTypesSatisfyVariablesInheritedOuterWildcard(final Class<?> declaration) throws NoSuchFieldException {
        final ParameterizedType type = (ParameterizedType) declaration.getDeclaredField("bound").getGenericType();
        assertTrue(TypeUtils.typesSatisfyVariables(TypeUtils.getTypeArguments(type)), type::toString);
    }

    /**
     * Tests that capture preserves the declared element bound when determining an inherited list type.
     *
     * <p>
     * For {@code IntegerLists<? extends List>}, the captured element type is bounded by both raw {@code List} and the
     * declared bound {@code List<Integer>} (JLS 5.1.10). The inherited list therefore satisfies
     * {@code List<? extends List<? extends Number>>} (JLS 4.5.1 and 4.10.2).
     * </p>
     *
     * @throws NoSuchFieldException If the field declaring the parameterized type does not exist.
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.10">JLS 5.1.10, Capture Conversion</a>
     */
    @Test
    void testTypesSatisfyVariablesInheritedWildcardCapture() throws NoSuchFieldException {
        final ParameterizedType type = (ParameterizedType) WildcardUpperBounds.class.getDeclaredField("inherited").getGenericType();
        assertTrue(TypeUtils.typesSatisfyVariables(TypeUtils.getTypeArguments(type)), type::toString);
    }

    /**
     * Tests that a loading constraint violation preserves the assignability result for an inherited member.
     * Overriding {@link LoaderParent#accept(LoaderToken)} requires both loaders to resolve {@link LoaderToken} to the same class.
     * The isolated loader instead tries to define its own copy when resolving the generic superclass of {@link LoaderPlugin}
     * or the declaring class of {@link LoaderToken.Child}.
     *
     * @param declaration The class declaring the upper or lower wildcard bound.
     * @param qualifier The class whose generic superclass or declaring class cannot be resolved.
     * @param lookup How to qualify {@code Inner}.
     * @throws IOException If reading a fixture class fails.
     * @throws ClassNotFoundException If the isolated plugin cannot be loaded.
     * @see Class#getDeclaringClass()
     * @see Class#getGenericSuperclass()
     * @see LinkageError
     * @see <a href="https://docs.oracle.com/javase/specs/jvms/se8/html/jvms-5.html#jvms-5.3.4">JVMS 5.3.4, Loading Constraints</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jvms/se8/html/jvms-5.html#jvms-5.4.2">JVMS 5.4.2, Preparation</a>
     */
    @ParameterizedTest(name = "[{index}] {0}, qualifier = {1}, lookup = {2}")
    @MethodSource
    void testTypesSatisfyVariablesLoaderConstraint(final Class<?> declaration, final Class<?> qualifier, final OwnerLookup lookup)
            throws IOException, ClassNotFoundException {
        final byte[] token = classBytes(LoaderToken.class);
        final FixtureClassLoader loader = new FixtureClassLoader() {
            @Override
            protected Class<?> findClass(final String name) throws ClassNotFoundException {
                if (name.equals(LoaderParent.class.getName())) {
                    return LoaderParent.class;
                }
                if (name.equals(LoaderToken.class.getName())) {
                    return define(token);
                }
                return super.findClass(name);
            }
        };
        final Class<?> plugin = loader.define(classBytes(LoaderPlugin.class));
        // Prepare the override before either reflection operation attempts to load the token.
        Class.forName(plugin.getName(), true, loader);
        final Class<?> child = qualifier == LoaderPlugin.class ? plugin : loader.define(classBytes(qualifier));
        final Type owner = lookup == OwnerLookup.DIRECT ? child : TypeUtils.parameterizeWithOwner(child, Outer.Child.class);
        final Type inherited = TypeUtils.parameterizeWithOwner(owner, Outer.Inner.class);
        final boolean upper = declaration == ChainedUpperBound.class;
        final Type list = TypeUtils.parameterize(List.class, upper ? Outer.Inner.class : inherited);
        final ParameterizedType type = TypeUtils.parameterize(declaration, upper ? inherited : Outer.Inner.class, Object.class, list);
        assertTrue(TypeUtils.typesSatisfyVariables(TypeUtils.getTypeArguments(type)));
        assertThrowsExactly(LinkageError.class, qualifier == LoaderPlugin.class ? child::getGenericSuperclass : child::getDeclaringClass);
    }

    /**
     * Tests that checking owner conversions for {@code ? extends T} and {@code ? super T} preserves an access-ordered map's iteration order.
     * Calling {@link LinkedHashMap#get(Object)} for {@code T} while checking {@code V}
     * would move {@code T} to the end and invalidate the iterator before it reaches {@code U}.
     *
     * @param declaration The declaration containing the wildcard bound on {@code V}.
     * @see ChainedUpperBound
     * @see ChainedLowerBound
     * @see LinkedHashMap#LinkedHashMap(int, float, boolean)
     * @see TypeUtils#typesSatisfyVariables(Map)
     */
    @ParameterizedTest
    @ValueSource(classes = { ChainedUpperBound.class, ChainedLowerBound.class })
    void testTypesSatisfyVariablesMappedOwnerAccessOrder(final Class<?> declaration) {
        final TypeVariable<?>[] variables = declaration.getTypeParameters();
        final Type strings = TypeUtils.parameterize(List.class, String.class);
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>(16, 0.75f, true);
        assignments.put(variables[0], strings);
        assignments.put(variables[2], TypeUtils.parameterize(List.class, strings));
        assignments.put(variables[1], Object.class);
        final Object[] order = assignments.keySet().toArray();
        assertTrue(TypeUtils.typesSatisfyVariables(assignments));
        assertArrayEquals(order, assignments.keySet().toArray());
    }

    /**
     * Tests that an unresolved first parameter bound leaves the second nested wildcard subject to containment checks.
     * The isolated loader cannot resolve {@code X extends VersionedList<Integer>}. The unbounded parameter {@code Y}
     * still requires {@code ? extends List<String>} to contain {@code ? extends List}, which fails because raw {@code List}
     * is not a subtype of {@code List<String>} (JLS 4.5.1, 4.10.2 and 5.1.9).
     *
     * @param wildcard Whether the candidate uses a lower-bounded wildcard.
     * @throws IOException If reading the pair class fails.
     * @throws NoSuchMethodException If the fixture method cannot be found.
     * @see TypeVariable#getBounds()
     * @see TypeNotPresentException
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.9">JLS 5.1.9, Unchecked Conversion</a>
     */
    @ParameterizedTest(name = "wildcard = {0}")
    @ValueSource(booleans = { false, true })
    void testTypesSatisfyVariablesMappedRawLowerBoundMissingType(final boolean wildcard) throws IOException, NoSuchMethodException {
        final Class<?> pair = new FixtureClassLoader().define(classBytes(VersionedPair.class));
        final TypeVariable<?>[] variables = pair.getDeclaredMethod("check").getTypeParameters();
        final Type integers = TypeUtils.parameterize(List.class, Integer.class);
        final Type strings = TypeUtils.parameterize(List.class, String.class);
        final Type candidate = TypeUtils.parameterize(pair, TypeUtils.wildcardType().withUpperBounds(integers).build(),
                TypeUtils.wildcardType().withUpperBounds(strings).build());
        final Type element = wildcard ? TypeUtils.wildcardType().withLowerBounds(candidate).build() : candidate;
        final Map<TypeVariable<?>, Type> assignments = new HashMap<>();
        assignments.put(variables[0], List.class);
        assignments.put(variables[1], TypeUtils.parameterize(List.class, element));
        assertFalse(TypeUtils.typesSatisfyVariables(assignments));
        assertEquals(VersionedList.class.getName(), assertThrows(TypeNotPresentException.class, pair.getTypeParameters()[0]::getBounds).typeName());
    }

    /**
     * Tests the nested wildcard upper bounds after mapping {@code T} to raw {@code List} or {@code List<Integer>}.
     * In {@code Map<? extends T, ? extends T>}, both arguments must satisfy containment (JLS 4.5.1 and 4.10.2).
     * For raw {@code List}, a matching key cannot compensate for a value that requires unchecked conversion to {@code List<String>} (JLS 5.1.9).
     *
     * <p>
     * For {@code T = List<Integer>}, the key matches in all four cases. The value bound {@code List<Number>} fails because
     * {@code List<Integer>} is not a subtype of {@code List<Number>}. The bound {@code List<? extends Number>} succeeds
     * because {@code ? extends Number} contains {@code Integer} (JLS 4.5.1 and 4.10.2).
     * </p>
     *
     * <p>
     * {@code FixedLists<? extends List>} inherits {@code List<List<String>>}, a subtype of {@code List<? extends List<String>>}.
     * Comparing the type arguments of {@code FixedLists} and {@code List} by position would reject this valid assignment (JLS 4.10.2).
     * </p>
     *
     * @param variable The variable whose lower bound is checked.
     * @param assignment The assignment for {@code T}.
     * @param element The fixed or lower-bounded wildcard argument of the candidate list.
     * @param expected Whether the candidate satisfies the substituted bound.
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.9">JLS 5.1.9, Unchecked Conversion</a>
     */
    @ParameterizedTest(name = "[{index}] {0} = List<{2}>, T = {1}: {3}")
    @MethodSource
    void testTypesSatisfyVariablesMappedRawLowerBounds(final TypeVariable<?> variable, final Type assignment, final Type element, final boolean expected) {
        final Map<TypeVariable<?>, Type> assignments = new HashMap<>();
        assignments.put(MappedRawLowerBounds.class.getTypeParameters()[0], assignment);
        assignments.put(variable, TypeUtils.parameterize(List.class, element));
        assertEquals(expected, TypeUtils.typesSatisfyVariables(assignments));
    }

    /**
     * Tests that a missing enclosing method or constructor preserves the assignability result for an inherited member.
     * Resolving the superclass of the local class {@code Child extends Outer<T>} throws {@link InternalError}
     * when the executable declaring {@code T} is missing. The lookup occurs directly for {@code Child.Inner}
     * and while checking the owner of {@code Nested} for {@code Child.Nested.Inner} or {@code V.Nested.Inner}.
     * For {@code V extends Child & Comparable<String>}, comparing the bounds would also resolve the superclass
     * because {@code Child} inherits {@code Comparable<String>} from {@code Outer<T>}.
     *
     * <p>
     * For {@code W extends Outer<T>} and {@code X extends W}, resolving {@code W}'s bound requires the missing
     * executable's {@code T}. This happens directly for {@code W.Nested.Inner} and when following the bound
     * of {@code X} for {@code X.Nested.Inner}.
     * </p>
     *
     * @param declaration The class declaring the upper or lower wildcard bound.
     * @param executable The kind of enclosing executable whose parameter type changed.
     * @param lookup How to qualify {@code Inner}.
     * @param tempDir The directory for compiling the two versions.
     * @throws IOException If creating the fixture or closing the class loader fails.
     * @throws ReflectiveOperationException If the fixture cannot be loaded or its local class cannot be obtained.
     * @see Class#getEnclosingConstructor()
     * @see Class#getEnclosingMethod()
     * @see Class#getGenericSuperclass()
     * @see ParameterizedType#getOwnerType()
     * @see TypeVariable#getBounds()
     * @see TypeUtils#parameterizeWithOwner(Type, Class, Type...)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.4">JLS 4.4, Type Variables</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jvms/se8/html/jvms-4.html#jvms-4.7.7">JVMS 4.7.7, The EnclosingMethod Attribute</a>
     */
    @ParameterizedTest(name = "[{index}] {0}, missing {1}, lookup = {2}")
    @MethodSource
    void testTypesSatisfyVariablesMissingEnclosingExecutable(final Class<?> declaration, final Class<?> executable, final OwnerLookup lookup,
            @TempDir final Path tempDir) throws IOException, ReflectiveOperationException {
        try (URLClassLoader loader = newMissingEnclosingExecutableLoader(executable, tempDir)) {
            final Class<?> hostClass = loader.loadClass("Host");
            final Class<?> child = (Class<?>) hostClass.getField("child").get(null);
            final Class<?> bounds = (Class<?>) hostClass.getField("bounds").get(null);
            final TypeVariable<?>[] variables = bounds.getTypeParameters();
            final Class<?> member = loader.loadClass("Outer$Inner");
            final Class<?> nested = loader.loadClass("Outer$Nested");
            final boolean variableBound = lookup == OwnerLookup.DIRECT_BOUND || lookup == OwnerLookup.CHAINED_BOUND;
            final Type owner;
            if (variableBound) {
                // Defer bound resolution until the check because parameterizeWithOwner() validates the owner eagerly.
                final CyclicParameterizedType synthetic = new CyclicParameterizedType(nested);
                synthetic.setOwnerType(lookup == OwnerLookup.DIRECT_BOUND ? variables[1] : variables[2]);
                owner = synthetic;
            } else if (lookup == OwnerLookup.INTERSECTION) {
                assertArrayEquals(new Type[] { child, TypeUtils.parameterize(Comparable.class, String.class) }, variables[0].getBounds());
                owner = TypeUtils.parameterizeWithOwner(variables[0], nested);
            } else {
                owner = lookup == OwnerLookup.DIRECT ? child : TypeUtils.parameterizeWithOwner(child, nested);
            }
            final Type inherited = TypeUtils.parameterizeWithOwner(owner, member);
            final boolean upper = declaration == ChainedUpperBound.class;
            final Type list = TypeUtils.parameterize(List.class, upper ? member : inherited);
            final ParameterizedType type = TypeUtils.parameterize(declaration, upper ? inherited : member, Object.class, list);
            assertTrue(TypeUtils.typesSatisfyVariables(TypeUtils.getTypeArguments(type)));
            final Class<?> local = variableBound ? bounds : child;
            assertNull(local.getDeclaringClass());
            assertThrows(InternalError.class, executable == Constructor.class ? local::getEnclosingConstructor : local::getEnclosingMethod);
            if (variableBound) {
                assertArrayEquals(new Type[] { variables[1] }, variables[2].getBounds());
                assertThrows(InternalError.class, variables[1]::getBounds);
            } else {
                assertThrows(InternalError.class, child::getGenericSuperclass);
            }
        }
    }

    /**
     * Tests that checking {@code A extends List<? super T[]>} preserves the assignability result when either array component
     * resolves its type arguments lazily. The field {@code Child.values} has type {@code List<T>}, where the missing
     * enclosing method or constructor declares {@code T}. Reading the raw field type succeeds, but resolving its generic
     * type throws {@link InternalError}.
     *
     * @param executable The kind of enclosing executable whose parameter type changed.
     * @param lazySource Whether to resolve the mapped component lazily instead of the candidate component.
     * @param wildcard Whether the candidate uses a lower-bounded wildcard.
     * @param tempDir The directory for compiling the two versions.
     * @throws IOException If creating the fixture or closing the class loader fails.
     * @throws ReflectiveOperationException If the fixture or its field cannot be obtained.
     * @see Class#getEnclosingConstructor()
     * @see Class#getEnclosingMethod()
     * @see Field#getGenericType()
     * @see ParameterizedType#getActualTypeArguments()
     * @see <a href="https://docs.oracle.com/javase/specs/jvms/se8/html/jvms-4.html#jvms-4.7.7">JVMS 4.7.7, The EnclosingMethod Attribute</a>
     */
    @ParameterizedTest(name = "[{index}] missing {0}, lazy source = {1}, wildcard = {2}")
    @MethodSource
    void testTypesSatisfyVariablesMissingEnclosingExecutableArray(final Class<?> executable, final boolean lazySource, final boolean wildcard,
            @TempDir final Path tempDir) throws IOException, ReflectiveOperationException {
        try (URLClassLoader loader = newMissingEnclosingExecutableLoader(executable, tempDir)) {
            final Class<?> child = (Class<?>) loader.loadClass("Host").getField("child").get(null);
            final Field field = child.getDeclaredField("values");
            final AtomicBoolean argumentsRequested = new AtomicBoolean();
            final ParameterizedType lazy = new ParameterizedType() {
                @Override
                public Type[] getActualTypeArguments() {
                    argumentsRequested.set(true);
                    return ((ParameterizedType) field.getGenericType()).getActualTypeArguments();
                }

                @Override
                public Type getOwnerType() {
                    return null;
                }

                @Override
                public Type getRawType() {
                    return field.getType();
                }
            };
            final Type strings = TypeUtils.parameterize(List.class, String.class);
            final Type array = TypeUtils.genericArrayType(lazySource ? strings : lazy);
            final Type element = wildcard ? TypeUtils.wildcardType().withLowerBounds(array).build() : array;
            final TypeVariable<?>[] variables = DependentListBounds.class.getTypeParameters();
            final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
            assignments.put(variables[0], lazySource ? lazy : strings);
            assignments.put(variables[1], TypeUtils.parameterize(List.class, element));
            assertTrue(TypeUtils.typesSatisfyVariables(assignments));
            assertTrue(argumentsRequested.get(), "The comparison must reach the lazy component");
            assertThrows(InternalError.class, executable == Constructor.class ? child::getEnclosingConstructor : child::getEnclosingMethod);
            assertThrows(InternalError.class, field::getGenericType);
        }
    }

    /**
     * Tests that a missing enclosing executable during a lazy raw type lookup does not prevent checking the next assignment.
     * Checking {@code A extends List<? super T[]>} first requires the raw type of the mapped component {@code T}.
     * The lazy component reads the generic type of {@code Child.values}, which refers to the missing executable's type variable.
     * The invalid assignment {@code N = List<String>} must still be rejected before checking {@code T} itself.
     *
     * @param executable The kind of enclosing executable whose parameter type changed.
     * @param wildcard Whether the candidate uses a lower-bounded wildcard.
     * @param tempDir The directory for compiling the two versions.
     * @throws IOException If creating the fixture or closing the class loader fails.
     * @throws ReflectiveOperationException If the fixture or its field cannot be obtained.
     * @see Class#getEnclosingConstructor()
     * @see Class#getEnclosingMethod()
     * @see Field#getGenericType()
     * @see ParameterizedType#getRawType()
     * @see <a href="https://docs.oracle.com/javase/specs/jvms/se8/html/jvms-4.html#jvms-4.7.7">JVMS 4.7.7, The EnclosingMethod Attribute</a>
     */
    @ParameterizedTest(name = "[{index}] missing {0}, wildcard = {1}")
    @MethodSource
    void testTypesSatisfyVariablesMissingEnclosingExecutableRawType(final Class<?> executable, final boolean wildcard,
            @TempDir final Path tempDir) throws IOException, ReflectiveOperationException {
        try (URLClassLoader loader = newMissingEnclosingExecutableLoader(executable, tempDir)) {
            final Class<?> child = (Class<?>) loader.loadClass("Host").getField("child").get(null);
            final Field field = child.getDeclaredField("values");
            final AtomicBoolean rawTypeRequested = new AtomicBoolean();
            final ParameterizedType lazy = new ParameterizedType() {
                @Override
                public Type[] getActualTypeArguments() {
                    return ((ParameterizedType) field.getGenericType()).getActualTypeArguments();
                }

                @Override
                public Type getOwnerType() {
                    return null;
                }

                @Override
                public Type getRawType() {
                    rawTypeRequested.set(true);
                    return ((ParameterizedType) field.getGenericType()).getRawType();
                }
            };
            final Type strings = TypeUtils.parameterize(List.class, String.class);
            final Type array = TypeUtils.genericArrayType(strings);
            final Type element = wildcard ? TypeUtils.wildcardType().withLowerBounds(array).build() : array;
            final TypeVariable<?>[] variables = DependentListBounds.class.getTypeParameters();
            final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
            assignments.put(variables[1], TypeUtils.parameterize(List.class, element));
            assignments.put(variables[2], strings);
            assignments.put(variables[0], lazy);
            assertFalse(TypeUtils.typesSatisfyVariables(assignments));
            assertTrue(rawTypeRequested.get(), "The array comparison must request the mapped component's raw type");
            assertThrows(InternalError.class, executable == Constructor.class ? child::getEnclosingConstructor : child::getEnclosingMethod);
            assertThrows(InternalError.class, field::getGenericType);
        }
    }

    /**
     * Tests that a captured array type cannot stand for every subtype of its upper bound.
     *
     * <p>
     * {@code RawElements<? extends int[]>} inherits {@code List<List<C>>} for a fresh {@code C} bounded by {@code int[]}.
     * The required {@code List<? extends int[]>} is not a subtype of {@code List<C>} (JLS 4.10.2 and 5.1.10).
     * </p>
     *
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.10">JLS 5.1.10, Capture Conversion</a>
     */
    @Test
    void testTypesSatisfyVariablesMixedArrayRepresentationsWithCapture() {
        final Type candidate = TypeUtils.parameterize(RawElements.class, TypeUtils.wildcardType().withUpperBounds(int[].class).build());
        final ParameterizedType type = TypeUtils.parameterize(NestedWildcardLowerBound.class, TypeUtils.genericArrayType(int.class), candidate);
        assertFalse(TypeUtils.typesSatisfyVariables(TypeUtils.getTypeArguments(type)));
    }

    /**
     * Tests simultaneous substitution in a nested lower bound (JLS 4.5).
     *
     * <p>
     * In {@code NestedLowerBound<V, List<List<? extends List<V>>>>}, substituting {@code V} for {@code K} gives the lower bound
     * {@code List<List<V>>}. The assignment for {@code V} must not be applied to that replacement.
     * </p>
     *
     * @throws NoSuchFieldException If the field declaring the parameterized type does not exist.
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     */
    @Test
    void testTypesSatisfyVariablesNestedLowerBoundSubstitutesOnce() throws NoSuchFieldException {
        final ParameterizedType type = (ParameterizedType) NestedLowerBound.class.getDeclaredField("variable").getGenericType();
        assertTrue(TypeUtils.typesSatisfyVariables(TypeUtils.getTypeArguments(type)));
    }

    @Test
    void testTypesSatisfyVariablesNestedWildcard() {
        final TypeVariable<?> variable = Bound.class.getTypeParameters()[0];
        final Type strings = TypeUtils.parameterize(List.class, String.class);
        assertTrue(TypeUtils.typesSatisfyVariables(Collections.singletonMap(variable, strings)));
    }

    /**
     * Tests that {@code List<Comparable<String>>} satisfies {@code List<? super String>}.
     *
     * <p>
     * The non-generic class {@code String} implements {@code Comparable<String>}, so the lower bound is a subtype of the
     * candidate element type without unchecked conversion (JLS 4.5.1 and 4.10.2).
     * </p>
     *
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     */
    @Test
    void testTypesSatisfyVariablesNonGenericLowerBound() {
        final TypeVariable<?> variable = WildcardLowerBounds.class.getTypeParameters()[0];
        final Type comparable = TypeUtils.parameterize(Comparable.class, String.class);
        final Type candidate = TypeUtils.parameterize(List.class, comparable);
        assertTrue(TypeUtils.typesSatisfyVariables(Collections.singletonMap(variable, candidate)));
    }

    /**
     * Tests capture of a wildcard assigned to a type variable with a nested wildcard bound.
     *
     * <p>
     * Capture combines the wildcard's explicit upper bound with the type variable's declared bound (JLS 4.5 and 5.1.10).
     * Both assignments below are legal.
     * </p>
     *
     * <pre>{@code
     * class Example<T extends List<? extends List<? extends Number>>> {}
     * Example<? extends List<? extends List>> lists = new Example<List<List<Integer>>>();
     * Example<? extends List<? extends ArrayList>> arrays = new Example<List<ArrayList<Integer>>>();
     * }</pre>
     *
     * <p>
     * In {@code Example<? extends List<List>>}, the element type is fixed to raw {@code List}. Capturing the outer wildcard
     * cannot narrow it to {@code List<Integer>} (JLS 4.5.1, 4.10.2, and 5.1.10).
     * </p>
     *
     * <p>
     * For {@code L extends List<? super List>}, the upper bound {@code List<List<Integer>>} fixes the element type to
     * {@code List<Integer>}, which is not a supertype of raw {@code List}. The upper bound {@code List<? super List<Integer>>}
     * permits {@code List<Object>}, which satisfies both bounds (JLS 4.5.1 and 5.1.10).
     * </p>
     *
     * <p>
     * For {@code D extends List<? extends List<? extends List<? extends Number>>>}, the upper bound
     * {@code List<? extends List<List>>} fixes the innermost element type to raw {@code List}, while
     * {@code List<List<? extends List>>} fixes the entire middle type to {@code List<? extends List>}.
     * Neither satisfies the bound without unchecked conversion. Replacing the raw {@code List} with {@code List<Integer>}
     * makes both cases legal (JLS 4.5.1, 4.10.2, 5.1.9, and 5.1.10).
     * </p>
     *
     * <p>
     * In {@code RawListsChild<Integer>}, the raw superclass erases the inherited element type (JLS 4.8).
     * The same erasure applies to {@code Outer.ListMember} when its owner is raw, including through inheritance.
     * Both {@code Outer.ListMember.class} and {@code TypeUtils.parameterize(Outer.ListMember.class)} represent that raw member.
     * </p>
     *
     * <p>
     * As a fixed element type, {@code Outer<String>.IntegerList} inherits {@code List<Integer>}.
     * Raw {@code Outer.IntegerList} loses that argument and cannot satisfy {@code List<? extends Number>} (JLS 4.8 and 4.10.2).
     * </p>
     *
     * @param variable The type variable whose bound is checked.
     * @param upperBound The explicit upper bound of the outer wildcard.
     * @param expected Whether the captured type satisfies the declared bound.
     * @see TypeUtils#parameterize(Class, Type...)
     * @see TypeUtils#parameterizeWithOwner(Type, Class, Type...)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.8">JLS 4.8, Raw Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.9">JLS 5.1.9, Unchecked Conversion</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.10">JLS 5.1.10, Capture Conversion</a>
     */
    @ParameterizedTest(name = "{0} = ? extends {1}: {2}")
    @MethodSource
    void testTypesSatisfyVariablesOuterWildcardCapture(final TypeVariable<?> variable, final Type upperBound, final boolean expected) {
        final Type wildcard = TypeUtils.wildcardType().withUpperBounds(upperBound).build();
        assertEquals(expected, TypeUtils.typesSatisfyVariables(Collections.singletonMap(variable, wildcard)));
    }

    /**
     * Tests that an unresolved member owner does not prevent checking the other argument of a nested map.
     *
     * <p>
     * The member inherits {@code List<Integer>} independently of its owner. In either argument order, raw {@code List}
     * still requires unchecked conversion to satisfy the other bound (JLS 4.10.2 and 5.1.9).
     * </p>
     *
     * @param error The expected error when resolving the member's declaring class.
     * @param memberFirst Whether the member is the map key.
     * @param other The other map argument.
     * @param expected Whether the assignment satisfies the bound.
     * @throws IOException If reading the member class fails.
     * @see Class#getDeclaringClass()
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.9">JLS 5.1.9, Unchecked Conversion</a>
     */
    @ParameterizedTest(name = "{0}, memberFirst={1}, other={2}: {3}")
    @MethodSource
    void testTypesSatisfyVariablesOuterWildcardCaptureMap(final Class<? extends LinkageError> error, final boolean memberFirst, final Type other,
            final boolean expected) throws IOException {
        final Class<?> type = WildcardUpperBounds.ListOwner.IntegerList.class;
        final Class<?> member = error == NoClassDefFoundError.class ? new FixtureClassLoader().define(classBytes(type))
                : loadWithUnsupportedDependency(type, WildcardUpperBounds.ListOwner.class);
        assertWildcardMapArguments(memberFirst ? member : other, memberFirst ? other : member, expected);
        assertThrows(error, member::getDeclaringClass);
    }

    /**
     * Tests a hidden member as the key or value of a nested map. Looking up its declaring class can throw
     * {@link IncompatibleClassChangeError}. The member still inherits {@code List<Integer>}, and a raw
     * {@code List} in the other position still fails the bound.
     *
     * @param key The map key type.
     * @param value The map value type.
     * @param expected Whether both assignments satisfy the bound.
     * @see Class#getDeclaringClass()
     * @see <a href="https://openjdk.org/jeps/371">JEP 371, Hidden Classes</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.9">JLS 5.1.9, Unchecked Conversion</a>
     */
    @EnabledForJreRange(min = JRE.JAVA_15)
    @ParameterizedTest(name = "key={0}, value={1}: {2}")
    @MethodSource
    void testTypesSatisfyVariablesOuterWildcardCaptureMapHiddenMember(final Type key, final Type value, final boolean expected) {
        assertWildcardMapArguments(key, value, expected);
    }

    /**
     * Tests that capturing {@code ? extends List<E>} preserves the fixed element type {@code E} (JLS 5.1.10).
     *
     * <p>
     * Both {@code ? extends List<Outer.Inner>} against {@code List<? extends Outer<String>.Inner>} and
     * {@code ? extends List<Outer<String>.Inner>} against {@code List<? super Outer.Inner>} require {@code Outer.Inner}
     * to be a subtype of {@code Outer<String>.Inner}. An unchecked conversion cannot establish that relationship (JLS 4.5.1 and 5.1.9).
     * </p>
     *
     * @param declaration The class declaring the upper or lower wildcard bound.
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.9">JLS 5.1.9, Unchecked Conversion</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.10">JLS 5.1.10, Capture Conversion</a>
     */
    @ParameterizedTest
    @ValueSource(classes = { ChainedUpperBound.class, ChainedLowerBound.class })
    void testTypesSatisfyVariablesOuterWildcardCaptureRawMember(final Class<?> declaration) {
        final Type strings = TypeUtils.parameterizeWithOwner(TypeUtils.parameterize(Outer.class, String.class), Outer.Inner.class);
        final boolean upper = declaration == ChainedUpperBound.class;
        final Type list = TypeUtils.parameterize(List.class, upper ? Outer.Inner.class : strings);
        final Type candidate = TypeUtils.wildcardType().withUpperBounds(list).build();
        final ParameterizedType type = TypeUtils.parameterize(declaration, upper ? strings : Outer.Inner.class, Object.class, candidate);
        assertFalse(TypeUtils.typesSatisfyVariables(TypeUtils.getTypeArguments(type)), type::toString);
    }

    /**
     * Tests that a nested member still supplies its inherited {@code List<Integer>} when its owner cannot be loaded.
     *
     * @throws IOException If reading the member class fails.
     * @see Class#getDeclaringClass()
     * @see UnsupportedClassVersionError
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     */
    @Test
    void testTypesSatisfyVariablesOuterWildcardCaptureUnsupportedOwnerVersion() throws IOException {
        final Class<?> member = loadWithUnsupportedDependency(WildcardUpperBounds.ListOwner.IntegerList.class, WildcardUpperBounds.ListOwner.class);
        final TypeVariable<?> variable = NestedWildcardBounds.class.getTypeParameters()[7];
        final Type inner = TypeUtils.parameterize(List.class, member);
        for (final Type upper : new Type[] { listExtending(inner), TypeUtils.parameterize(List.class, inner) }) {
            final Type wildcard = TypeUtils.wildcardType().withUpperBounds(upper).build();
            assertTrue(TypeUtils.typesSatisfyVariables(Collections.singletonMap(variable, wildcard)));
        }
        assertThrows(UnsupportedClassVersionError.class, member::getDeclaringClass);
    }

    /**
     * Tests that an oversized array in an unrelated type argument does not invalidate a mapped array lower bound.
     *
     * <p>
     * Each mapped component is a subtype of {@code List<String>}, so both {@code List<String>[]} and {@code ? super List<String>[]}
     * satisfy the lower bound {@code ? super T[]}. Resolving the source hierarchy or the lazy target arguments also encounters
     * a 256-dimensional array in the generic signature (JVMS 4.3.2 and 4.7.9.1).
     * </p>
     *
     * @param fixture The class or interface with the oversized array in its signature.
     * @param lazyTarget Whether to read the candidate's type arguments from the first superinterface.
     * @param wildcard Whether the candidate uses a lower-bounded wildcard.
     * @see Class#getGenericInterfaces()
     * @see Class#getGenericSuperclass()
     * @see ParameterizedType#getActualTypeArguments()
     * @see <a href="https://docs.oracle.com/javase/specs/jvms/se8/html/jvms-4.html#jvms-4.3.2">JVMS 4.3.2, Field Descriptors</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jvms/se8/html/jvms-4.html#jvms-4.7.9.1">JVMS 4.7.9.1, Signatures</a>
     */
    @ParameterizedTest(name = "[{index}] {0}, lazy target = {1}, wildcard = {2}")
    @MethodSource
    void testTypesSatisfyVariablesOversizedArraySignature(final Class<?> fixture, final boolean lazyTarget, final boolean wildcard) {
        final AtomicBoolean argumentsRequested = new AtomicBoolean();
        final ParameterizedType target = lazyTarget ? new ParameterizedType() {
            @Override
            public Type[] getActualTypeArguments() {
                argumentsRequested.set(true);
                return ((ParameterizedType) fixture.getGenericInterfaces()[0]).getActualTypeArguments();
            }

            @Override
            public Type getOwnerType() {
                return null;
            }

            @Override
            public Type getRawType() {
                return List.class;
            }
        } : TypeUtils.parameterize(List.class, String.class);
        final Type array = TypeUtils.genericArrayType(target);
        final Type element = wildcard ? TypeUtils.wildcardType().withLowerBounds(array).build() : array;
        final TypeVariable<?>[] variables = DependentListBounds.class.getTypeParameters();
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
        assignments.put(variables[0], TypeUtils.parameterize(lazyTarget ? ArrayList.class : fixture, String.class));
        assignments.put(variables[1], TypeUtils.parameterize(List.class, element));
        assertTrue(TypeUtils.typesSatisfyVariables(assignments));
        assertEquals(lazyTarget, argumentsRequested.get());
        final RuntimeException failure = assertThrows(RuntimeException.class,
                fixture.isInterface() ? fixture::getGenericInterfaces : fixture::getGenericSuperclass);
        // Some JDKs wrap the array creation failure when resolving a generic signature.
        assertInstanceOf(IllegalArgumentException.class, failure instanceof UnsupportedOperationException ? failure.getCause() : failure);
    }

    /**
     * Tests both wildcard directions when the member loads but verification of its declaring class fails.
     *
     * <p>
     * If a superclass becomes {@code final} after its subclass was compiled, loading the subclass throws {@link VerifyError}
     * under JLS 13.4.2 (Java SE 8). JLS 13.4.2.3 (Java SE 21) specifies {@link IncompatibleClassChangeError} instead.
     * The loader simulates the Java 8 failure so that every JDK exercises the {@code VerifyError} case.
     * </p>
     *
     * @param declaration The class declaring the upper or lower wildcard bound.
     * @throws IOException If reading the member class fails.
     * @see Class#getDeclaringClass()
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-13.html#jls-13.4.2">JLS 13.4.2, final Classes (Java SE 8)</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se21/html/jls-13.html#jls-13.4.2.3">JLS 13.4.2.3, final Classes (Java SE 21)</a>
     */
    @ParameterizedTest
    @ValueSource(classes = { ChainedUpperBound.class, ChainedLowerBound.class })
    void testTypesSatisfyVariablesOwnerVerifyError(final Class<?> declaration) throws IOException {
        final Class<?> member = new FixtureClassLoader() {
            @Override
            protected Class<?> findClass(final String name) throws ClassNotFoundException {
                if (name.equals(Outer.class.getName())) {
                    throw new VerifyError(name);
                }
                return super.findClass(name);
            }
        }.define(classBytes(Outer.Inner.class));
        assertInaccessibleOwner(declaration, member, member::getDeclaringClass, VerifyError.class);
    }

    /**
     * Tests wildcard containment when the bound explicitly uses raw {@code List} (JLS 4.5.1 and 4.8).
     *
     * <p>
     * For {@code ? super List}, raw {@code List} is a subtype of raw {@code Collection}. Converting it to {@code List<Integer>} or
     * {@code Collection<Integer>} requires unchecked conversion, so neither type can serve as the element type or its wildcard lower bound
     * (JLS 4.5.1, 4.10.2, and 5.1.9).
     * </p>
     *
     * <p>
     * For {@code ? extends Map<String, List>}, the value type is raw, but the map itself is parameterized.
     * A raw {@code Map} would require unchecked conversion to {@code Map<String, List>} (JLS 5.1.9).
     * </p>
     *
     * @param variable The type variable whose bound is checked.
     * @param elementType The element type of the candidate list.
     * @param expected Whether the candidate satisfies the bound.
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.8">JLS 4.8, Raw Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.9">JLS 5.1.9, Unchecked Conversion</a>
     */
    @ParameterizedTest(name = "{0} = List<{1}>: {2}")
    @MethodSource
    void testTypesSatisfyVariablesRawListInWildcardBounds(final TypeVariable<?> variable, final Type elementType, final boolean expected) {
        final Type candidate = TypeUtils.parameterize(List.class, elementType);
        assertEquals(expected, TypeUtils.typesSatisfyVariables(Collections.singletonMap(variable, candidate)));
    }

    /**
     * Tests that {@code List<Serializable>} satisfies {@code List<? super ArrayList>} with a synthetic {@link ParameterizedType} for {@code Serializable}.
     *
     * <p>
     * Raw {@code ArrayList} retains {@code Serializable} as a direct superinterface after erasure (JLS 4.8 and 4.10.2).
     * Commons Lang can represent {@code Serializable} with an empty type argument list. The interface declares no type parameters,
     * so satisfying the wildcard requires no unchecked conversion (JLS 4.5.1).
     * </p>
     *
     * @see TypeUtils#parameterize(Class, Type...)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.8">JLS 4.8, Raw Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     */
    @Test
    void testTypesSatisfyVariablesRawLowerBoundSyntheticNonGenericType() {
        final TypeVariable<?> variable = WildcardLowerBounds.class.getTypeParameters()[1];
        final Type serializable = TypeUtils.parameterize(Serializable.class);
        final Type candidate = TypeUtils.parameterize(List.class, serializable);
        assertTrue(TypeUtils.typesSatisfyVariables(Collections.singletonMap(variable, candidate)));
    }

    /**
     * Tests that checking {@code List<? super List>} does not resolve the type arguments of a parameterized list.
     *
     * <p>
     * For both {@code List<List<T>>} and {@code List<? super List<T>>}, raw {@code List} would have to be a subtype of
     * {@code List<T>} (JLS 4.5.1 and 4.10.2). The generic declaration alone rules this out, even when {@code T} cannot be resolved.
     * </p>
     *
     * @param failure The exception class to use if the type arguments are requested.
     * @param wildcard Whether the parameterized list is the lower bound of a wildcard.
     * @see ParameterizedType#getActualTypeArguments()
     * @see TypeNotPresentException
     * @see MalformedParameterizedTypeException
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     */
    @ParameterizedTest(name = "{0}, wildcard = {1}")
    @MethodSource
    void testTypesSatisfyVariablesRawLowerBoundUnresolvedArguments(final Class<? extends RuntimeException> failure, final boolean wildcard) {
        final AtomicBoolean argumentsRequested = new AtomicBoolean();
        final ParameterizedType list = new ParameterizedType() {
            @Override
            public Type[] getActualTypeArguments() {
                argumentsRequested.set(true);
                if (failure == TypeNotPresentException.class) {
                    throw new TypeNotPresentException("missing.Type", null);
                }
                throw new MalformedParameterizedTypeException();
            }

            @Override
            public Type getOwnerType() {
                return null;
            }

            @Override
            public Type getRawType() {
                return List.class;
            }
        };
        final Type element = wildcard ? TypeUtils.wildcardType().withLowerBounds(list).build() : list;
        final Type candidate = TypeUtils.parameterize(List.class, element);
        final TypeVariable<?> variable = RawListBounds.class.getTypeParameters()[0];
        assertFalse(TypeUtils.typesSatisfyVariables(Collections.singletonMap(variable, candidate)));
        assertFalse(argumentsRequested.get(), "The raw declaration is sufficient to check the lower bound");
    }

    /**
     * Tests that an outer wildcard with a raw list subtype as its upper bound does not fix the inherited list element type.
     *
     * <p>
     * Both raw subtypes inherit raw {@code List} (JLS 4.8). Capture combines the upper bound with the declared bound on {@code V}
     * without requiring a conversion from {@code Outer.Inner} to {@code Outer<String>.Inner} (JLS 5.1.10).
     * </p>
     *
     * @param field The field declaring the wildcard assignment.
     * @throws NoSuchFieldException If the field does not exist.
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.8">JLS 4.8, Raw Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.10">JLS 5.1.10, Capture Conversion</a>
     */
    @ParameterizedTest
    @ValueSource(strings = { "lowerMembers", "upperMembers" })
    void testTypesSatisfyVariablesRawMemberListCapture(final String field) throws NoSuchFieldException {
        final ParameterizedType type = (ParameterizedType) WildcardUpperBounds.class.getDeclaredField(field).getGenericType();
        assertTrue(TypeUtils.typesSatisfyVariables(TypeUtils.getTypeArguments(type)), type::toString);
    }

    /**
     * Tests the field declaration {@code ListBound<? extends RawLists>}.
     *
     * <p>
     * The direct superclass of raw {@code RawLists} is raw {@code ArrayList} (JLS 4.8). Capture combines the explicit
     * upper bound {@code RawLists} with the declared bound {@code List<? extends List<? extends Number>>} (JLS 4.5 and 5.1.10).
     * The declaration does not require {@code RawLists} itself to be a subtype of that parameterized list.
     * </p>
     *
     * @throws NoSuchFieldException If the field declaring the parameterized type does not exist.
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.8">JLS 4.8, Raw Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.10">JLS 5.1.10, Capture Conversion</a>
     */
    @Test
    void testTypesSatisfyVariablesRawWildcardUpperBound() throws NoSuchFieldException {
        final ParameterizedType type = (ParameterizedType) WildcardUpperBounds.class.getDeclaredField("rawUpper").getGenericType();
        assertTrue(TypeUtils.typesSatisfyVariables(TypeUtils.getTypeArguments(type)), type::toString);
    }

    /**
     * Tests that an incompatible type argument is rejected before resolving unrelated swapped variables.
     *
     * <p>
     * For example, {@code List<Integer>} fails the bound {@code List<String>}. The swapped variables share the hash code of
     * the declaration's type parameter. Reordering them ahead of that parameter can make resolution follow {@code T -> D -> T} indefinitely.
     * </p>
     *
     * @see LinkedHashMap
     * @see TypeUtils#typesSatisfyVariables(Map)
     */
    @Test
    void testTypesSatisfyVariablesRejectsMismatchBeforeCycle() {
        // Vary object identities and declarations so an unordered copy can reach the swapped variables first.
        for (int i = 0; i < 32; i++) {
            for (final Class<?> raw : Arrays.asList(List.class, Set.class, Collection.class, Iterable.class, Comparable.class)) {
                final TypeVariable<?> parameter = raw.getTypeParameters()[0];
                final AtomicInteger calls = new AtomicInteger();
                final IntSupplier hash = () -> {
                    // Each turn of the cycle looks up a variable. Fail promptly instead of hanging the test JVM.
                    assertTrue(calls.incrementAndGet() < 100, "Repeatedly resolving T -> D -> T");
                    return parameter.hashCode();
                };
                final TypeVariable<?> t = newTypeVariable("T", Object.class, false, hash);
                final TypeVariable<?> d = newTypeVariable("D", Object.class, false, hash);
                final TypeVariable<?> v = newTypeVariable("V", TypeUtils.parameterize(raw, String.class), false);
                final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
                assignments.put(parameter, String.class);
                assignments.put(t, d);
                assignments.put(d, t);
                assignments.put(v, TypeUtils.parameterize(raw, Integer.class));
                assertFalse(TypeUtils.typesSatisfyVariables(assignments));
            }
        }
    }

    /**
     * Tests that accessing a matching key before validation does not make a restricted, colliding key prevent lookup.
     * The bound uses an equal but independently created variable. After accessing the matching key, the entry scan
     * encounters the restricted key first, although the hash table still finds the matching key first.
     *
     * @param valid Whether the dependent variable's assignment satisfies its substituted bound.
     * @see TypeVariable#getGenericDeclaration()
     * @see LinkedHashMap#LinkedHashMap(int, float, boolean)
     * @see TypeUtils#typesSatisfyVariables(Map)
     */
    @ParameterizedTest
    @ValueSource(booleans = { false, true })
    void testTypesSatisfyVariablesRestrictedAccessOrderCollision(final boolean valid) {
        final TypeVariable<?> accessible = newTypeVariable("BB", Object.class, false);
        final TypeVariable<?> restricted = newTypeVariable("Aa", Object.class, true);
        final TypeVariable<?> bound = newTypeVariable("BB", Object.class, false);
        final TypeVariable<?> variable = newTypeVariable("U", bound, false);
        assertEquals(accessible.hashCode(), restricted.hashCode());
        assertNotSame(bound, accessible);
        assertEquals(bound, accessible);
        assertThrows(SecurityException.class, () -> bound.equals(restricted));
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>(16, 0.75f, true);
        assignments.put(accessible, Number.class);
        assignments.put(restricted, Object.class);
        assignments.put(variable, valid ? Integer.class : String.class);
        assertSame(Number.class, assignments.get(accessible));
        assertSame(restricted, assignments.keySet().iterator().next());
        final Object[] order = assignments.keySet().toArray();
        assertEquals(valid, TypeUtils.typesSatisfyVariables(assignments));
        assertArrayEquals(order, assignments.keySet().toArray());
    }

    /**
     * Tests that a restricted array component cannot establish a match with a different variable.
     *
     * @see DependentListBounds
     * @see TypeVariable#getGenericDeclaration()
     * @see TypeUtils#typesSatisfyVariables(Map)
     */
    @Test
    void testTypesSatisfyVariablesRestrictedArrayComponent() {
        final TypeVariable<?>[] variables = DependentListBounds.class.getTypeParameters();
        final TypeVariable<?> u = newTypeVariable("U", List.class, true);
        final TypeVariable<?> mapped = newTypeVariable("V", List.class, false);
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
        assignments.put(variables[0], mapped);
        assignments.put(variables[1], TypeUtils.parameterize(List.class, TypeUtils.genericArrayType(u)));
        assertThrows(SecurityException.class, () -> mapped.equals(u));
        assertFalse(TypeUtils.typesSatisfyVariables(assignments));
    }

    /**
     * Tests substitution in {@code <T, U extends T>} when inspecting the declaration of the lookup key or an earlier key is denied.
     *
     * @param unrelated Whether the restricted variable is an unrelated key preceding {@code T}.
     * @see TypeVariable#getGenericDeclaration()
     * @see TypeUtils#typesSatisfyVariables(Map)
     */
    @ParameterizedTest
    @ValueSource(booleans = { false, true })
    void testTypesSatisfyVariablesRestrictedAssignment(final boolean unrelated) {
        final TypeVariable<?> t = newTypeVariable("T", Object.class, !unrelated);
        final TypeVariable<?> restricted = unrelated ? newTypeVariable("X", Object.class, true) : t;
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
        if (unrelated) {
            assignments.put(restricted, String.class);
        }
        assignments.put(t, String.class);
        assignments.put(newTypeVariable("U", t, false), String.class);
        assertThrows(SecurityException.class, () -> t.equals(restricted));
        assertTrue(TypeUtils.typesSatisfyVariables(assignments));
    }

    /**
     * Tests that an accessible key precedes a restricted key with the same hash code during substitution and when copying assignments.
     *
     * <p>
     * Substitution must find the equal, independently created variable before inspecting the restricted declaration.
     * When copying assignments, reversing the keys makes the accessible variable inspect the restricted declaration during insertion.
     * </p>
     *
     * @param parameterized Whether to check a parameterized bound instead of substituting a variable directly.
     * @see TypeVariable#getGenericDeclaration()
     * @see TypeUtils#typesSatisfyVariables(Map)
     */
    @ParameterizedTest
    @ValueSource(booleans = { false, true })
    void testTypesSatisfyVariablesRestrictedCollisionOrder(final boolean parameterized) {
        final TypeVariable<?> bound = newTypeVariable("BB", Object.class, false);
        final TypeVariable<?> u = newTypeVariable("U", parameterized ? TypeUtils.parameterize(List.class, TypeUtils.WILDCARD_ALL) : bound, false);
        final Type candidate = parameterized ? TypeUtils.parameterize(List.class, String.class) : Integer.class;
        // Vary object identities so an unordered identity copy can encounter the restricted key first.
        for (int i = 0; i < 32; i++) {
            final TypeVariable<?> accessible = newTypeVariable("BB", Object.class, false);
            final TypeVariable<?> restricted = newTypeVariable("Aa", Object.class, true);
            assertEquals(accessible.hashCode(), restricted.hashCode());
            assertNotSame(bound, accessible);
            assertEquals(bound, accessible);
            assertThrows(SecurityException.class, () -> accessible.equals(restricted));
            final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
            assignments.put(accessible, Number.class);
            assignments.put(restricted, Object.class);
            assignments.put(u, candidate);
            assertTrue(TypeUtils.typesSatisfyVariables(assignments));
        }
    }

    /**
     * Tests that a failed comparison is rethrown when the variable has no assignment.
     * The restricted key has the lookup variable's hash code and a different name.
     *
     * @see SecurityException
     * @see HashMap
     * @see TypeVariable#getGenericDeclaration()
     * @see TypeUtils#typesSatisfyVariables(Map)
     */
    @Test
    void testTypesSatisfyVariablesRestrictedCollisionUnassigned() {
        final TypeVariable<?> restricted = newTypeVariable("Aa", Object.class, true);
        final TypeVariable<?> bound = newTypeVariable("BB", Object.class, false);
        assertNotEquals(restricted.getName(), bound.getName());
        assertEquals(restricted.hashCode(), bound.hashCode());
        final Map<TypeVariable<?>, Type> assignments = new HashMap<>();
        assignments.put(restricted, Object.class);
        assignments.put(newTypeVariable("U", bound, false), Integer.class);
        final SecurityException exception = assertThrows(SecurityException.class, () -> TypeUtils.typesSatisfyVariables(assignments));
        assertEquals("Aa", exception.getMessage());
    }

    /**
     * Tests that the first denied comparison is retained after later comparison or native lookup failures.
     * Declaration access is denied after map construction. Distinct exception objects identify the first comparison,
     * an optional later comparison, and the native lookup.
     *
     * @param anotherComparison Whether a second colliding key also denies declaration access.
     * @see #newTypeVariable(String, Type, Supplier, IntSupplier)
     * @see TypeVariable#getGenericDeclaration()
     * @see Map#get(Object)
     * @see LinkedHashMap
     * @see TypeUtils#typesSatisfyVariables(Map)
     */
    @ParameterizedTest
    @ValueSource(booleans = { false, true })
    void testTypesSatisfyVariablesRestrictedFirstDeferredException(final boolean anotherComparison) {
        final SecurityException first = new SecurityException("first comparison");
        final SecurityException later = new SecurityException("later comparison");
        final SecurityException nativeLookup = new SecurityException("native lookup");
        final AtomicBoolean denied = new AtomicBoolean();
        final AtomicInteger firstReads = new AtomicInteger();
        final List<SecurityException> failures = new ArrayList<>();
        final String firstName = "AaAa";
        final TypeVariable<?> firstKey = newTypeVariable(firstName, Object.class, () -> {
            if (!denied.get()) {
                return null;
            }
            final SecurityException failure = firstReads.getAndIncrement() == 0 ? first : nativeLookup;
            failures.add(failure);
            return failure;
        }, firstName::hashCode);
        final TypeVariable<?> bound = newTypeVariable("AaBB", Object.class, false);
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
        assertNotEquals(firstKey.getName(), bound.getName());
        assertEquals(firstKey.hashCode(), bound.hashCode());
        assignments.put(firstKey, Object.class);
        if (anotherComparison) {
            final String laterName = "BBBB";
            final TypeVariable<?> laterKey = newTypeVariable(laterName, Object.class, () -> {
                if (!denied.get()) {
                    return null;
                }
                failures.add(later);
                return later;
            }, laterName::hashCode);
            assertNotEquals(laterKey.getName(), bound.getName());
            assertEquals(laterKey.hashCode(), bound.hashCode());
            assignments.put(laterKey, Object.class);
        }
        assignments.put(newTypeVariable("U", bound, false), Integer.class);
        final Object[] order = assignments.keySet().toArray();
        denied.set(true);
        final SecurityException exception = assertThrows(SecurityException.class, () -> TypeUtils.typesSatisfyVariables(assignments));
        assertSame(first, exception);
        assertSame(first, failures.get(0));
        if (anotherComparison) {
            assertSame(later, failures.get(1));
        }
        assertEquals(anotherComparison ? 3 : 2, failures.size());
        assertNotSame(first, failures.get(failures.size() - 1));
        assertArrayEquals(order, assignments.keySet().toArray());
    }

    /**
     * Tests that unrelated variables with colliding hash codes do not require declaration access when copying assignments.
     * The bound on {@code U} refers to an equal but independently created instance of {@code T}.
     *
     * @see TypeVariable
     * @see TypeVariable#getGenericDeclaration()
     * @see TypeUtils#typesSatisfyVariables(Map)
     */
    @Test
    void testTypesSatisfyVariablesRestrictedHashCollision() {
        final TypeVariable<?> first = newTypeVariable("Aa", Object.class, true);
        final TypeVariable<?> second = newTypeVariable("BB", Object.class, true);
        final TypeVariable<?> t = newTypeVariable("T", Object.class, false);
        final TypeVariable<?> bound = newTypeVariable("T", Object.class, false);
        assertEquals(first.hashCode(), second.hashCode());
        assertThrows(SecurityException.class, () -> first.equals(second));
        assertNotSame(t, bound);
        assertEquals(t, bound);
        // Ordering by name permits both restricted keys without comparing their declarations.
        final Map<TypeVariable<?>, Type> assignments = new TreeMap<>(Comparator.comparing(TypeVariable::getName));
        assignments.put(first, Integer.class);
        assignments.put(second, Long.class);
        assignments.put(t, String.class);
        assignments.put(newTypeVariable("U", bound, false), String.class);
        assertTrue(TypeUtils.typesSatisfyVariables(assignments));
    }

    /**
     * Tests that resolving a direct or inherited list argument avoids an unnecessary comparison with a restricted variable.
     *
     * <p>
     * Commons Lang resolves the element type through {@code E -> Y -> Z -> String}. Comparing {@code E} with {@code Z}
     * would require access to the restricted declaration of {@code Z}. Comparing only adjacent variables lets resolution
     * reach {@code String} and reject an {@code Integer} element.
     * </p>
     *
     * @param inherited Whether to supply the element through {@link ArrayList} instead of {@link List}.
     * @param valid Whether to supply {@link String} instead of {@link Integer}.
     * @see ChainedListBound
     * @see #newTypeVariable(String, Type, Supplier, IntSupplier, Class)
     * @see TypeVariable#getGenericDeclaration()
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see SecurityException
     */
    @ParameterizedTest(name = "[{index}] inherited = {0}, valid = {1}")
    @CsvSource({ "false, false", "false, true", "true, false", "true, true" })
    void testTypesSatisfyVariablesRestrictedListArgument(final boolean inherited, final boolean valid) {
        final TypeVariable<?> parameter = List.class.getTypeParameters()[0];
        final TypeVariable<?> e = newTypeVariable(parameter.getName(), Object.class, () -> null, parameter::hashCode, List.class);
        final TypeVariable<?> y = newTypeVariable("Y", Object.class, false);
        final TypeVariable<?> z = newTypeVariable("Z", Object.class, true);
        assertEquals(e, parameter);
        assertThrows(SecurityException.class, () -> e.equals(z));
        final TypeVariable<?>[] variables = ChainedListBound.class.getTypeParameters();
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
        assignments.put(e, y);
        assignments.put(y, z);
        assignments.put(z, String.class);
        assignments.put(variables[0], y);
        assignments.put(variables[3], TypeUtils.parameterize(inherited ? ArrayList.class : List.class, valid ? String.class : Integer.class));
        assertEquals(valid, TypeUtils.typesSatisfyVariables(assignments));
    }

    /**
     * Tests that checking for a swap does not read a variable's declaration twice when resolving an inherited list argument.
     *
     * <p>
     * For {@code E -> Y -> Z -> String}, comparing {@code Y} with {@code E} reads the declaration of {@code E}.
     * For {@code E -> Y -> Z -> W -> String}, comparing {@code W} with {@code Z} reads the declaration of {@code Z}.
     * Comparing {@code E} with {@code Z} in advance would consume the only permitted read of {@code Z}.
     * In both cases the element parameter of {@code ArrayList} resolves to {@code String}.
     * </p>
     *
     * @param restrictZ Whether to restrict the declaration of {@code Z} in the longer chain or {@code E} in the shorter chain.
     * @param valid Whether to supply {@link String} instead of {@link Integer}.
     * @see #newTypeVariable(String, Type, Supplier, IntSupplier, Class)
     * @see #testTypesSatisfyVariablesRestrictedListArgument(boolean, boolean)
     * @see TypeVariable#getGenericDeclaration()
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see SecurityException
     */
    @ParameterizedTest(name = "[{index}] restrictZ = {0}, valid = {1}")
    @CsvSource({ "false, false", "false, true", "true, false", "true, true" })
    void testTypesSatisfyVariablesRestrictedListArgumentRepeatedAccess(final boolean restrictZ, final boolean valid) {
        final AtomicInteger reads = new AtomicInteger();
        final Supplier<SecurityException> once = () -> reads.incrementAndGet() == 1 ? null : new SecurityException("Repeated declaration access");
        final Supplier<SecurityException> unrestricted = () -> null;
        final TypeVariable<?> parameter = ArrayList.class.getTypeParameters()[0];
        final TypeVariable<?> e = newTypeVariable(parameter.getName(), Object.class, restrictZ ? unrestricted : once, parameter::hashCode, ArrayList.class);
        final TypeVariable<?> y = newTypeVariable("Y", Object.class, false);
        final TypeVariable<?> z = newTypeVariable("Z", Object.class, restrictZ ? once : unrestricted, "Z"::hashCode);
        final TypeVariable<?> p = newTypeVariable("P", TypeUtils.parameterize(List.class, TypeUtils.WILDCARD_ALL), false);
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
        assignments.put(e, y);
        assignments.put(y, z);
        if (restrictZ) {
            final TypeVariable<?> w = newTypeVariable("W", Object.class, false);
            assignments.put(z, w);
            assignments.put(w, String.class);
        } else {
            assignments.put(z, String.class);
        }
        assignments.put(p, TypeUtils.parameterize(ArrayList.class, valid ? String.class : Integer.class));
        assertEquals(valid, TypeUtils.typesSatisfyVariables(assignments));
        assertEquals(1, reads.get());
    }

    /**
     * Tests that checking for repeated arguments does not read a list candidate's raw type again.
     *
     * <p>
     * The bound {@code P extends List<F>} has only one argument. The candidate allows the two raw type reads used by
     * equality and argument collection, then denies further access.
     * </p>
     *
     * @param inherited Whether to supply an {@link ArrayList} instead of a {@link List}.
     * @param valid Whether the element type matches the assignment for {@code F}.
     * @see ChainedListBound
     * @see ParameterizedType#getRawType()
     * @see SecurityException
     * @see TypeUtils#typesSatisfyVariables(Map)
     */
    @ParameterizedTest(name = "[{index}] inherited = {0}, valid = {1}")
    @CsvSource({ "false, false", "false, true", "true, false", "true, true" })
    void testTypesSatisfyVariablesRestrictedListRawType(final boolean inherited, final boolean valid) {
        final TypeVariable<?>[] variables = ChainedListBound.class.getTypeParameters();
        final ParameterizedType list = TypeUtils.parameterize(inherited ? ArrayList.class : List.class, valid ? String.class : Integer.class);
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
        assignments.put(variables[0], String.class);
        assertRestrictedCandidate(assignments, variables[3], list, TypeAccess.RAW_TYPE, valid);
    }

    /**
     * Tests that rotating three type arguments preserves dependent lower and upper bounds.
     *
     * <p>
     * Substitution is simultaneous (JLS 4.5). The type {@code Rotate<Y, Z, X>} is a subtype of {@code Rotate<?, ?, ?>} (JLS 4.5.1 and 4.10.2).
     * For {@code upper}, substituting {@code Rotate<Y, Z, X>} for {@code K} makes the declared bound of {@code V} identical to the
     * explicit upper bound of its wildcard argument (JLS 5.1.10).
     * Following the assignments transitively can loop indefinitely, so the check runs in a child JVM with a timeout.
     * </p>
     *
     * @param field The field declaring the rotated type arguments.
     * @param tempDir The directory for the child's output.
     * @throws Exception If class locations cannot be resolved, the child process or its log cannot be accessed, or waiting is interrupted.
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.10">JLS 5.1.10, Capture Conversion</a>
     */
    @ParameterizedTest
    @ValueSource(strings = { "array", "nested", "upper" })
    void testTypesSatisfyVariablesRotatedArguments(final String field, @TempDir final Path tempDir) throws Exception {
        assertChildJvm(Rotate.class, tempDir, field);
    }

    /**
     * Tests both wildcard directions when a sealed JAR contains the member but its declaring class comes from a different code source.
     *
     * @param declaration The class declaring the upper or lower wildcard bound.
     * @param tempDir The directory for the sealed JAR.
     * @throws IOException If creating or reading the JAR fails.
     * @throws ClassNotFoundException If the member class cannot be loaded.
     * @see Class#getDeclaringClass()
     * @see Package#isSealed(URL)
     * @see Attributes.Name#SEALED
     */
    @ParameterizedTest
    @ValueSource(classes = { ChainedUpperBound.class, ChainedLowerBound.class })
    void testTypesSatisfyVariablesSealedOwnerPackage(final Class<?> declaration, @TempDir final Path tempDir) throws IOException, ClassNotFoundException {
        final Path jar = tempDir.resolve("member.jar");
        final Manifest manifest = new Manifest();
        manifest.getMainAttributes().put(Attributes.Name.MANIFEST_VERSION, "1.0");
        manifest.getMainAttributes().put(Attributes.Name.SEALED, "true");
        try (JarOutputStream output = new JarOutputStream(Files.newOutputStream(jar), manifest)) {
            output.putNextEntry(new JarEntry(Outer.Inner.class.getName().replace('.', '/') + ".class"));
            output.write(classBytes(Outer.Inner.class));
            output.closeEntry();
        }
        final URL memberJar = jar.toUri().toURL();
        final URL classes = Outer.class.getProtectionDomain().getCodeSource().getLocation();
        try (URLClassLoader loader = new URLClassLoader(new URL[] { memberJar, classes }, null)) {
            final Class<?> member = loader.loadClass(Outer.Inner.class.getName());
            assertTrue(member.getPackage().isSealed(memberJar));
            assertInaccessibleOwner(declaration, member, member::getDeclaringClass, SecurityException.class);
        }
    }

    /**
     * Tests capture when the explicit and substituted upper bounds contain the same self-referential type.
     *
     * <p>
     * Substituting {@code UpperBound<K, V>} for {@code K} in {@code List<? extends K>} gives {@code List<? extends UpperBound<K, V>>}
     * (JLS 4.5). This is already the explicit upper bound of the wildcard argument for {@code V} (JLS 5.1.10).
     * Applying the substitution again would change the inner {@code K}.
     * </p>
     *
     * @throws NoSuchFieldException If the field declaring the self-referential type does not exist.
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.10">JLS 5.1.10, Capture Conversion</a>
     */
    @Test
    void testTypesSatisfyVariablesSelfReferentialUpperBound() throws NoSuchFieldException {
        final ParameterizedType type = (ParameterizedType) UpperBound.class.getDeclaredField("self").getGenericType();
        assertTrue(TypeUtils.typesSatisfyVariables(TypeUtils.getTypeArguments(type)), type::toString);
    }

    /**
     * Tests comparator lookup for independent instances of a restricted variable in sorted maps and their views.
     * The comparator resolves the matching variable by name without accessing its declaration.
     *
     * @param valid Whether the dependent variable's assignment satisfies its substituted bound.
     * @see SortedMap#comparator()
     * @see TreeMap#descendingMap()
     * @see Collections#unmodifiableSortedMap(SortedMap)
     * @see Collections#synchronizedSortedMap(SortedMap)
     * @see TypeVariable#getGenericDeclaration()
     * @see TypeUtils#typesSatisfyVariables(Map)
     */
    @ParameterizedTest
    @ValueSource(booleans = { false, true })
    void testTypesSatisfyVariablesSortedMapRestrictedAssignment(final boolean valid) {
        final TypeVariable<?> key = newTypeVariable("BB", Object.class, true);
        final TypeVariable<?> bound = newTypeVariable("BB", Object.class, false);
        final TreeMap<TypeVariable<?>, Type> assignments = new TreeMap<>(Comparator.comparing(TypeVariable::getName));
        assignments.put(key, Number.class);
        assignments.put(newTypeVariable("U", bound, false), valid ? Integer.class : String.class);
        assertNotSame(key, bound);
        assertEquals(0, assignments.comparator().compare(key, bound));
        assertThrows(SecurityException.class, () -> bound.equals(key));
        assertSame(Number.class, assignments.get(bound));
        for (final SortedMap<TypeVariable<?>, Type> map : Arrays.asList(assignments, assignments.descendingMap(),
                Collections.unmodifiableSortedMap(assignments), Collections.synchronizedSortedMap(assignments))) {
            final Object[] order = map.keySet().toArray();
            assertEquals(valid, TypeUtils.typesSatisfyVariables(map), map.getClass().getName());
            assertArrayEquals(order, map.keySet().toArray());
        }
    }

    /**
     * Tests that swapping two type arguments preserves their identities in dependent lower bounds.
     *
     * <p>
     * The second argument of {@code Swap<Y, X>} remains {@code X} after simultaneous substitution (JLS 4.5).
     * It therefore satisfies {@code ? extends X} in {@code Swap<?, ? extends X>} (JLS 4.5.1).
     * </p>
     *
     * @param field The field declaring the array or nested lower bound.
     * @throws NoSuchFieldException If the field does not exist.
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     */
    @ParameterizedTest
    @ValueSource(strings = { "array", "nested" })
    void testTypesSatisfyVariablesSwappedArguments(final String field) throws NoSuchFieldException {
        final ParameterizedType type = (ParameterizedType) Swap.class.getDeclaredField(field).getGenericType();
        assertTrue(TypeUtils.typesSatisfyVariables(TypeUtils.getTypeArguments(type)), type::toString);
    }

    /**
     * Tests that a swap involving the element parameter of {@link ArrayList} does not prevent checking the inherited list argument.
     *
     * <p>
     * {@code ArrayList<String>} inherits {@code List<String>}, which satisfies {@code List<?>} (JLS 4.5.1 and 4.10.2).
     * When {@code E -> Y -> E} returns the same instance of {@code E}, the swap can be recognized without reading the
     * restricted declaration of {@code Y}. When it returns a distinct but equal instance, resolution must still terminate.
     * </p>
     *
     * @param sameInstance Whether the swap returns the original instance of {@code E} with access to {@code Y}'s declaration denied.
     * @see #newTypeVariable(String, Type, Supplier, IntSupplier, Class)
     * @see TypeVariable#getGenericDeclaration()
     * @see TypeUtils#getTypeArguments(Type, Class)
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see SecurityException
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     */
    @ParameterizedTest(name = "[{index}] sameInstance = {0}")
    @ValueSource(booleans = { true, false })
    void testTypesSatisfyVariablesSwappedInheritedListArgument(final boolean sameInstance) {
        final TypeVariable<?> parameter = ArrayList.class.getTypeParameters()[0];
        final TypeVariable<?> e = newTypeVariable(parameter.getName(), Object.class, () -> null, parameter::hashCode, ArrayList.class);
        final AtomicInteger calls = new AtomicInteger();
        final TypeVariable<?> y = newTypeVariable("Y", Object.class, sameInstance, () -> {
            // Fail promptly if resolution keeps following the swap.
            assertTrue(calls.incrementAndGet() < 100, "Repeatedly resolving swapped variables");
            return "Y".hashCode();
        });
        final TypeVariable<?> replacement;
        if (sameInstance) {
            replacement = e;
            assertThrows(SecurityException.class, () -> e.equals(y));
        } else {
            replacement = newTypeVariable(parameter.getName(), Object.class, () -> null, parameter::hashCode, ArrayList.class);
            assertNotSame(e, replacement);
            assertEquals(e, replacement);
        }
        final Type candidate = TypeUtils.parameterize(ArrayList.class, String.class);
        assertEquals(String.class, TypeUtils.getTypeArguments(candidate, List.class).get(e));
        final TypeVariable<?> p = newTypeVariable("P", TypeUtils.parameterize(List.class, TypeUtils.WILDCARD_ALL), false);
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
        assignments.put(e, y);
        assignments.put(y, replacement);
        assignments.put(p, candidate);
        assertTrue(TypeUtils.typesSatisfyVariables(assignments));
    }

    /**
     * Tests a list bound whose replacement is itself a swapped variable.
     *
     * <p>
     * Assigning {@code H} to {@code F} changes {@code List<F>} to {@code List<H>} (JLS 4.5).
     * The simultaneous swap of {@code H} with the synthetic variable {@code G} leaves the substituted bound at {@code List<H>}.
     * The candidate {@code List<G>} fails because the two fixed arguments are distinct (JLS 4.5.1 and 4.10.2).
     * </p>
     *
     * @param valid Whether the candidate supplies {@code H} instead of {@code G}.
     * @see ChainedListBound
     * @see #addSwappedVariables(Map, TypeVariable)
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     */
    @ParameterizedTest
    @ValueSource(booleans = { false, true })
    void testTypesSatisfyVariablesSwappedListBoundChain(final boolean valid) {
        final TypeVariable<?>[] variables = ChainedListBound.class.getTypeParameters();
        final TypeVariable<?> h = variables[2];
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
        assignments.put(variables[0], h);
        addSwappedVariables(assignments, h);
        assignments.put(variables[3], TypeUtils.parameterize(List.class, valid ? h : assignments.get(h)));
        assertEquals(valid, TypeUtils.typesSatisfyVariables(assignments));
    }

    /**
     * Tests a concrete subclass and two raw list types against a list bound after swapping type variables.
     *
     * <p>
     * Swapping {@code F} with the synthetic variable {@code G} changes the bound of {@code P} to {@code List<G>} (JLS 4.5).
     * {@link ClassWithSuperClassWithGenericType} extends {@code ArrayList<Object>} and inherits {@code List<Object>}.
     * It fails the substituted bound because {@code Object} and {@code G} are distinct type arguments (JLS 4.5.1 and 4.10.2).
     * </p>
     *
     * <p>
     * Raw {@code ArrayList} has raw {@code List} as a direct superinterface (JLS 4.8 and 4.10.2). Commons Lang accepts both raw types
     * because assignment to {@code List<G>} permits unchecked conversion (JLS 5.1.9 and 5.2). In Java source, neither raw type is a valid
     * type argument for {@code P} because neither is a subtype of {@code List<G>} (JLS 4.5).
     * </p>
     *
     * @param listType The list class to check.
     * @see ChainedListBound
     * @see ClassWithSuperClassWithGenericType
     * @see #addSwappedVariables(Map, TypeVariable)
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.8">JLS 4.8, Raw Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.9">JLS 5.1.9, Unchecked Conversion</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.2">JLS 5.2, Assignment Contexts</a>
     */
    @ParameterizedTest
    @ValueSource(classes = { ClassWithSuperClassWithGenericType.class, List.class, ArrayList.class })
    void testTypesSatisfyVariablesSwappedListBoundClass(final Class<?> listType) {
        final TypeVariable<?>[] variables = ChainedListBound.class.getTypeParameters();
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
        addSwappedVariables(assignments, variables[0]);
        assignments.put(variables[3], listType);
        assertEquals(listType != ClassWithSuperClassWithGenericType.class, TypeUtils.typesSatisfyVariables(assignments));
    }

    /**
     * Tests a swapped list bound when the declaring class of the candidate or its superclass is missing or incompatible.
     *
     * <p>
     * The member inherits {@code List<Integer>}, which fails the substituted bound {@code List<G>} (JLS 4.5 and 4.10.2).
     * Failure to resolve its declaring class does not establish that the member is raw (JLS 4.8).
     * </p>
     *
     * @param error The expected error when looking up the declaring class.
     * @param inherited Whether to use a subclass of the member as the candidate.
     * @throws IOException If reading the member class fails.
     * @see Class#getDeclaringClass()
     * @see Class#getSuperclass()
     * @see WildcardUpperBounds.ListOwner.IntegerList
     * @see #addSwappedVariables(Map, TypeVariable)
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.8">JLS 4.8, Raw Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     */
    @ParameterizedTest(name = "[{index}] error = {0}, inherited = {1}")
    @MethodSource
    void testTypesSatisfyVariablesSwappedListBoundClassUnavailableOwner(final Class<? extends LinkageError> error, final boolean inherited) throws IOException {
        final FixtureClassLoader loader = new FixtureClassLoader() {
            @Override
            protected Class<?> findClass(final String name) throws ClassNotFoundException {
                if (error == IncompatibleClassChangeError.class && name.equals(WildcardUpperBounds.ListOwner.class.getName())) {
                    throw new IncompatibleClassChangeError(name);
                }
                return super.findClass(name);
            }
        };
        final Class<?> member = loader.define(classBytes(WildcardUpperBounds.ListOwner.IntegerList.class));
        final String parent = member.getName().replace('.', '/');
        final Class<?> candidate = inherited ? loader.define(subclassBytes(parent + "Child", parent, null)) : member;
        final TypeVariable<?>[] variables = ChainedListBound.class.getTypeParameters();
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
        addSwappedVariables(assignments, variables[0]);
        assignments.put(variables[3], candidate);
        assertFalse(TypeUtils.typesSatisfyVariables(assignments));
        assertThrowsExactly(error, member::getDeclaringClass);
    }

    /**
     * Tests that a swapped list bound propagates an unsupported declaring class version for a member or its subclass.
     *
     * <p>
     * The member extends raw {@code Owner}. If the declaring class lookup failure is ignored, the raw superclass prevents
     * the inherited element type from resolving the mismatch, and the lookup repeats the same swap.
     * </p>
     *
     * @param inherited Whether to use a subclass of the member as the candidate.
     * @throws IOException If reading a fixture class fails.
     * @see Class#getDeclaringClass()
     * @see UnsupportedClassVersionError
     * @see WildcardUpperBounds.ListOwner.RawParentList
     * @see #addSwappedVariables(Map, TypeVariable)
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.8">JLS 4.8, Raw Types</a>
     */
    @ParameterizedTest(name = "[{index}] inherited = {0}")
    @ValueSource(booleans = { false, true })
    void testTypesSatisfyVariablesSwappedListBoundClassUnsupportedOwnerVersion(final boolean inherited) throws IOException {
        final FixtureClassLoader loader = newUnsupportedDependencyLoader(WildcardUpperBounds.ListOwner.class);
        loader.define(classBytes(WildcardUpperBounds.Owner.class));
        final Class<?> member = loader.define(classBytes(WildcardUpperBounds.ListOwner.RawParentList.class));
        final String parent = member.getName().replace('.', '/');
        final Class<?> candidate = inherited ? loader.define(subclassBytes(parent + "Child", parent, null)) : member;
        final TypeVariable<?>[] variables = ChainedListBound.class.getTypeParameters();
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
        addSwappedVariables(assignments, variables[0]);
        assignments.put(variables[3], candidate);
        assertThrowsExactly(UnsupportedClassVersionError.class, () -> TypeUtils.typesSatisfyVariables(assignments));
        assertThrowsExactly(UnsupportedClassVersionError.class, member::getDeclaringClass);
    }

    /**
     * Tests that mapped class wildcard bounds propagate declaring-class lookup failures before repeatedly following swapped variables.
     *
     * <p>
     * For an upper wildcard bound, {@code F} is swapped and {@code V} maps to {@code Class<M>} in
     * {@code V extends Class<? extends List<F>>}. For a lower wildcard bound, {@code V} maps to {@code M} and {@code W} maps to
     * {@code Class<List<F>>} in {@code W extends Class<? super V>}. The member {@code M} inherits {@code List<Integer>}.
     * The bounded swap fixture makes repeated resolution fail promptly.
     * </p>
     *
     * @param error The expected declaring-class lookup failure.
     * @param upper Whether to test the upper wildcard bound.
     * @throws IOException If reading the member fixture fails.
     * @see Class#getDeclaringClass()
     * @see NoClassDefFoundError
     * @see IncompatibleClassChangeError
     * @see UnsupportedClassVersionError
     * @see #addSwappedVariables(Map, TypeVariable)
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     */
    @ParameterizedTest(name = "[{index}] error = {0}, upper = {1}")
    @MethodSource
    void testTypesSatisfyVariablesSwappedClassWildcardUnavailableOwner(final Class<? extends LinkageError> error, final boolean upper) throws IOException {
        final FixtureClassLoader loader = new FixtureClassLoader() {
            @Override
            protected Class<?> findClass(final String name) throws ClassNotFoundException {
                if (name.equals(WildcardUpperBounds.ListOwner.class.getName())) {
                    if (error == IncompatibleClassChangeError.class) {
                        throw new IncompatibleClassChangeError(name);
                    }
                    if (error == UnsupportedClassVersionError.class) {
                        throw new UnsupportedClassVersionError(name);
                    }
                }
                return super.findClass(name);
            }
        };
        final Class<?> member = loader.define(classBytes(WildcardUpperBounds.ListOwner.IntegerList.class));
        final TypeVariable<?>[] variables = (upper ? SwappedClassUpperBound.class : SwappedClassLowerBound.class).getTypeParameters();
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
        addSwappedVariables(assignments, variables[0]);
        if (upper) {
            assignments.put(variables[2], TypeUtils.parameterize(Class.class, member));
        } else {
            assignments.put(variables[2], member);
            assignments.put(variables[3], TypeUtils.parameterize(Class.class, TypeUtils.parameterize(List.class, variables[0])));
        }
        assertThrowsExactly(error, () -> TypeUtils.typesSatisfyVariables(assignments));
        assertThrowsExactly(error, member::getDeclaringClass);
    }

    /**
     * Tests type variable equality when a swap changes the bound of {@code P} from {@code List<F>} to {@code List<G>} (JLS 4.5).
     *
     * <p>
     * A candidate {@code List<G>} satisfies the substituted bound even when its {@code G} is a distinct {@link TypeVariable} instance
     * representing the same synthetic variable. The {@code G} declared by {@link ChainedListBound} is a different variable with the same name (JLS 4.4).
     * </p>
     *
     * @param sameDeclaration Whether the candidate's {@code G} has the same declaration as the replacement for {@code F}.
     * @see #addSwappedVariables(Map, TypeVariable)
     * @see TypeVariable#getGenericDeclaration()
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.4">JLS 4.4, Type Variables</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     */
    @ParameterizedTest(name = "[{index}] sameDeclaration = {0}")
    @ValueSource(booleans = { false, true })
    void testTypesSatisfyVariablesSwappedListBoundEquality(final boolean sameDeclaration) {
        final TypeVariable<?>[] variables = ChainedListBound.class.getTypeParameters();
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
        addSwappedVariables(assignments, variables[0]);
        final TypeVariable<?> required = (TypeVariable<?>) assignments.get(variables[0]);
        final TypeVariable<?> candidate = sameDeclaration ? newTypeVariable(required.getName(), Object.class, false, required::hashCode) : variables[1];
        assertNotSame(required, candidate);
        assertEquals(required.getName(), candidate.getName());
        assertEquals(sameDeclaration, required.equals(candidate));
        assignments.put(variables[3], TypeUtils.parameterize(List.class, candidate));
        assertEquals(sameDeclaration, TypeUtils.typesSatisfyVariables(assignments));
    }

    /**
     * Tests that an inherited list argument retains the variable supplied by the candidate.
     *
     * <p>
     * Swapping {@code F} with the synthetic variable {@code G} changes the bound of {@code P} from {@code List<F>} to {@code List<G>} (JLS 4.5).
     * Since {@code ArrayList<E>} implements {@code List<E>}, {@code ArrayList<G>} satisfies the substituted bound and {@code ArrayList<F>} does not
     * (JLS 4.5.1 and 4.10.2).
     * </p>
     *
     * @param valid Whether the candidate supplies the replacement variable {@code G} instead of the original variable {@code F}.
     * @see ChainedListBound
     * @see #addSwappedVariables(Map, TypeVariable)
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     */
    @ParameterizedTest(name = "[{index}] valid = {0}")
    @ValueSource(booleans = { false, true })
    void testTypesSatisfyVariablesSwappedListBoundInherited(final boolean valid) {
        final TypeVariable<?>[] variables = ChainedListBound.class.getTypeParameters();
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
        addSwappedVariables(assignments, variables[0]);
        assignments.put(variables[3], TypeUtils.parameterize(ArrayList.class, valid ? assignments.get(variables[0]) : variables[0]));
        assertEquals(valid, TypeUtils.typesSatisfyVariables(assignments));
    }

    /**
     * Tests inherited list arguments when each read returns a distinct but equal {@link TypeVariable} instance.
     *
     * <p>
     * Swapping {@code F} with the synthetic variable {@code G} changes the bound of {@code P} to {@code List<G>} (JLS 4.5).
     * Since {@code ArrayList<X>} implements {@code List<X>} (JLS 4.10.2), the inherited argument equals the supplied argument for both
     * {@code ArrayList<G>} and {@code ArrayList<H>}. Only {@code G} matches the substituted bound's argument.
     * </p>
     *
     * @param name The name of the synthetic element type variable.
     * @param expected Whether the candidate satisfies the substituted bound.
     * @see #addSwappedVariables(Map, TypeVariable)
     * @see #newTypeVariable(String, Type, boolean, IntSupplier)
     * @see ParameterizedType#getActualTypeArguments()
     * @see TypeVariable
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     */
    @ParameterizedTest(name = "[{index}] ArrayList<{0}>")
    @CsvSource({ "G, true", "H, false" })
    void testTypesSatisfyVariablesSwappedListBoundInheritedEquality(final String name, final boolean expected) {
        final TypeVariable<?>[] variables = ChainedListBound.class.getTypeParameters();
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
        addSwappedVariables(assignments, variables[0]);
        final Type required = assignments.get(variables[0]);
        // Delegate each call to a fresh parameterization so successive reads cannot share the same variable instance.
        final ParameterizedType candidate = (ParameterizedType) Proxy.newProxyInstance(getClass().getClassLoader(), new Class<?>[] { ParameterizedType.class },
                (proxy, method, args) -> {
                    final TypeVariable<?> argument = newTypeVariable(name, Object.class, false, required::hashCode);
                    return method.invoke(TypeUtils.parameterize(ArrayList.class, argument), args);
                });
        final Type first = candidate.getActualTypeArguments()[0];
        final Type second = candidate.getActualTypeArguments()[0];
        assertNotSame(first, second);
        assertEquals(first, second);
        assertEquals(expected, required.equals(first));
        assignments.put(variables[3], candidate);
        assertEquals(expected, TypeUtils.typesSatisfyVariables(assignments));
    }

    /**
     * Tests that a swap in a required list argument does not make the element type optional.
     *
     * <p>
     * Swapping {@code F} with the synthetic variable {@code G} changes {@code List<F>} to {@code List<G>} (JLS 4.5).
     * Neither {@code List<String>} nor {@code ArrayList<String>} supplies the required {@code G} (JLS 4.5.1 and 4.10.2).
     * </p>
     *
     * @param listType The raw type of the candidate list.
     * @see ChainedListBound
     * @see #addSwappedVariables(Map, TypeVariable)
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     */
    @ParameterizedTest
    @ValueSource(classes = { List.class, ArrayList.class })
    void testTypesSatisfyVariablesSwappedListBoundMismatch(final Class<?> listType) {
        final TypeVariable<?>[] variables = ChainedListBound.class.getTypeParameters();
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
        addSwappedVariables(assignments, variables[0]);
        assignments.put(variables[3], TypeUtils.parameterize(listType, String.class));
        assertFalse(TypeUtils.typesSatisfyVariables(assignments));
    }

    /**
     * Tests that a pair satisfies its declared bound when the first argument is also a substitution variable.
     *
     * <p>
     * With {@code F = G} and {@code G = String}, simultaneous substitution changes {@code DirectPair<F, G>} to
     * {@code DirectPair<G, String>} (JLS 4.5). The supplied pair has exactly these arguments (JLS 4.5.1 and 4.10.2).
     * </p>
     *
     * @see DirectPair
     * @see DirectPairBounds
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     */
    @Test
    void testTypesSatisfyVariablesDirectPairChainedArguments() {
        final TypeVariable<?>[] variables = DirectPairBounds.class.getTypeParameters();
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
        assignments.put(variables[0], variables[1]);
        assignments.put(variables[1], String.class);
        assignments.put(variables[2], TypeUtils.parameterize(DirectPair.class, variables[1], String.class));
        assertTrue(TypeUtils.typesSatisfyVariables(assignments));
    }

    /**
     * Preserves Commons Lang's existing pair validation behavior when a sorted map denies direct lookup of either bound variable.
     *
     * <p>
     * The entries remain readable even when {@link TreeMap#get(Object)} throws. Commons Lang follows the chain
     * {@code F -> G -> String}, accepting {@code DirectPair<String, String>} and rejecting {@code DirectPair<Number, String>}.
     * The test checks the result without requiring validation to call {@code get}.
     * </p>
     *
     * <p>
     * In Java source, simultaneous substitution of {@code F = G} and {@code G = String} gives the bound
     * {@code DirectPair<G, String>} (JLS 4.5). The first argument remains {@code G}, so {@code DirectPair<String, String>}
     * would fail that bound (JLS 4.5.1 and 4.10.2).
     * </p>
     *
     * @param second Whether to deny lookup of {@code G} instead of {@code F}.
     * @param matching Whether to supply {@code String} instead of {@code Number} in the first position.
     * @see #testTypesSatisfyVariablesDirectPairChainedArguments()
     * @see TreeMap#get(Object)
     * @see Map#entrySet()
     * @see SecurityException
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     */
    @ParameterizedTest(name = "[{index}] second = {0}, matching = {1}")
    @CsvSource({ "false, false", "false, true", "true, false", "true, true" })
    void testTypesSatisfyVariablesDirectPairDeniedLookup(final boolean second, final boolean matching) {
        final TypeVariable<?>[] variables = DirectPairBounds.class.getTypeParameters();
        final TypeVariable<?> denied = variables[second ? 1 : 0];
        final Map<TypeVariable<?>, Type> assignments = new TreeMap<TypeVariable<?>, Type>(Comparator.comparing(TypeVariable::getName)) {
            private static final long serialVersionUID = 1L;

            @Override
            public Type get(final Object key) {
                if (denied.equals(key)) {
                    throw new SecurityException("Pair lookup denied");
                }
                return super.get(key);
            }
        };
        assignments.put(variables[0], variables[1]);
        assignments.put(variables[1], String.class);
        assignments.put(variables[2], TypeUtils.parameterize(DirectPair.class, matching ? String.class : Number.class, String.class));
        assertThrowsExactly(SecurityException.class, () -> assignments.get(denied));
        assertEquals(matching, TypeUtils.typesSatisfyVariables(assignments));
    }

    /**
     * Tests existing chain resolution when the caller explicitly assigns a pair declaration's own parameter.
     *
     * <p>
     * With explicit assignments {@code A = G}, {@code F = G}, and {@code G = String}, Commons Lang follows
     * the chain to {@code String} when checking the first argument of {@code DirectPair}.
     * </p>
     *
     * @param matching Whether the first candidate argument is {@code String} instead of {@code Integer}.
     * @see #testTypesSatisfyVariablesRestrictedListArgument(boolean, boolean)
     * @see TypeUtils#typesSatisfyVariables(Map)
     */
    @ParameterizedTest(name = "[{index}] matching = {0}")
    @ValueSource(booleans = { false, true })
    void testTypesSatisfyVariablesDirectPairExplicitFormalChain(final boolean matching) {
        final TypeVariable<?>[] variables = DirectPairBounds.class.getTypeParameters();
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
        assignments.put(DirectPair.class.getTypeParameters()[0], variables[1]);
        assignments.put(variables[0], variables[1]);
        assignments.put(variables[1], String.class);
        assignments.put(variables[2], TypeUtils.parameterize(DirectPair.class, matching ? String.class : Integer.class, String.class));
        assertEquals(matching, TypeUtils.typesSatisfyVariables(assignments));
    }

    /**
     * Tests that a reversed pair assigned to a wildcard bound does not affect a repeated pair bound in either assignment order.
     *
     * <p>
     * The unbounded wildcards in {@code Q extends DirectPair<?, ?>} accept {@code DirectPair<B, A>} (JLS 4.5.1 and 4.10.2).
     * Swapping {@code F} with {@code B} changes the bound of {@code R} from {@code DirectPair<F, F>} to {@code DirectPair<B, B>} (JLS 4.5).
     * {@code InheritedPair<B, B>} has that direct superclass (JLS 4.10.2). The raw {@code DirectPair} case preserves Commons Lang's acceptance of
     * unchecked conversion (JLS 5.1.9).
     * </p>
     *
     * @param candidate The type assigned to {@code R}.
     * @param wildcardFirst Whether to assign {@code Q} before {@code R}.
     * @see RestrictedPairBounds
     * @see InheritedPair
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.9">JLS 5.1.9, Unchecked Conversion</a>
     */
    @ParameterizedTest(name = "[{index}] R = {0}, Q first = {1}")
    @MethodSource
    void testTypesSatisfyVariablesDirectPairIndependentBounds(final Type candidate, final boolean wildcardFirst) {
        final TypeVariable<?>[] variables = RestrictedPairBounds.class.getTypeParameters();
        final TypeVariable<?>[] parameters = DirectPair.class.getTypeParameters();
        final TypeVariable<?> q = variables[2];
        final TypeVariable<?> r = variables[3];
        final ParameterizedType reversed = TypeUtils.parameterize(DirectPair.class, parameters[1], parameters[0]);
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
        assignments.put(variables[0], parameters[1]);
        assignments.put(parameters[1], variables[0]);
        if (wildcardFirst) {
            assignments.put(q, reversed);
            assignments.put(r, candidate);
        } else {
            assignments.put(r, candidate);
            assignments.put(q, reversed);
        }
        assertTrue(TypeUtils.typesSatisfyVariables(assignments));
    }

    /**
     * Tests that an unassigned pair-bound variable retains the existing partial-assignment behavior.
     *
     * @param matching Whether the assigned second position matches {@code String}.
     * @see TypeUtils#typesSatisfyVariables(Map)
     */
    @ParameterizedTest(name = "[{index}] matching = {0}")
    @ValueSource(booleans = { false, true })
    void testTypesSatisfyVariablesDirectPairMissingAssignment(final boolean matching) {
        final TypeVariable<?>[] variables = DirectPairBounds.class.getTypeParameters();
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
        assignments.put(variables[1], String.class);
        assignments.put(variables[2], TypeUtils.parameterize(DirectPair.class, Integer.class, matching ? String.class : Integer.class));
        assertEquals(matching, TypeUtils.typesSatisfyVariables(assignments));
    }

    /**
     * Tests that pair validation preserves its result when package access is limited.
     *
     * <p>
     * Comparing a method variable {@code X} with a class parameter by equality can check access to the parameter's package.
     * The child JVM permits one such check for {@code DirectPair<X, String>}, three for {@code DirectPair<B, X>} and
     * six for {@code DirectPair<B, A>} with {@code B -> F -> X}.
     * </p>
     *
     * <p>
     * The swap cases also deny access to the private method declaring {@code X}. Comparing a class parameter with {@code X}
     * can consume a package check before method access is denied. The child JVM permits nine checks for the direct swap.
     * For a reversed {@link BiConsumer}, validation of a later {@code DirectPair<X, String>} needs the only permitted check.
     * The final {@code N extends Number} bound must then accept {@code Integer} and reject {@code String}.
     * </p>
     *
     * @param scenario The position or assignment involving {@code X}.
     * @param limit The number of package checks the child JVM permits during validation.
     * @param expected Whether validation accepts the assignments under these restrictions.
     * @param tempDir The directory for the child JVM security properties, policy and log.
     * @throws Exception If writing the files or running the child JVM fails.
     * @see RestrictedPairBounds.LimitedAccess
     * @see TypeVariable#getGenericDeclaration()
     * @see ProtectionDomain#implies(Permission)
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see #testTypesSatisfyVariablesDirectPairRestrictedMethod(String, boolean, Path)
     * @see #testTypesSatisfyVariablesDirectPairSingleDeclarationRead(String, boolean, Path)
     * @see #assertChildJvm(Class, Path, List, String...)
     */
    @ParameterizedTest(name = "[{index}] {0}, permitted checks = {1}, expected = {2}")
    @CsvSource({ "firstString, 1, true", "second, 3, true", "chain, 6, true", "swap, 9, true", "swapInteger, 1, true", "swapString, 1, false" })
    @EnabledForJreRange(max = JRE.JAVA_23)
    void testTypesSatisfyVariablesDirectPairPackageAccess(final String scenario, final int limit, final boolean expected, @TempDir final Path tempDir)
            throws Exception {
        final String packageName = DirectPair.class.getPackage().getName();
        final String permission = "accessClassInPackage." + packageName;
        final Path properties = tempDir.resolve("package.properties");
        Files.write(properties, Collections.singletonList("package.access=" + packageName), StandardCharsets.UTF_8);
        final Path policy = tempDir.resolve("package.policy");
        final List<String> grants = new ArrayList<>();
        grants.add("grant {");
        grants.add("  permission java.lang.RuntimePermission \"createClassLoader\";");
        if (!scenario.startsWith("swap")) {
            grants.add("  permission java.lang.RuntimePermission \"accessDeclaredMembers\";");
        }
        grants.add("  permission java.lang.RuntimePermission \"" + permission + "\";");
        grants.add("};");
        Files.write(policy, grants, StandardCharsets.UTF_8);
        final List<String> options = Arrays.asList("-Djava.security.manager=default", "-Djava.security.policy==" + policy.toUri().toASCIIString(),
                "-Djava.security.properties=" + properties.toUri().toASCIIString());
        assertChildJvm(RestrictedPairBounds.LimitedAccess.class, tempDir, options, scenario, permission, Integer.toString(limit), Boolean.toString(expected));
    }

    /**
     * Tests pair arguments against a repeated bound after swapping either parameter.
     *
     * <p>
     * Substituting {@code A} or {@code B} for {@code F} changes {@code DirectPair<F, F>} to {@code DirectPair<A, A>} or
     * {@code DirectPair<B, B>} (JLS 4.5). Both positions must match the substituted argument (JLS 4.5.1 and 4.10.2).
     * With {@code F = B}, {@code DirectPair<B, String>} matches only the first position.
     * </p>
     *
     * @param swapped The pair parameter swapped with {@code F}.
     * @param first The candidate's first argument.
     * @param second The candidate's second argument.
     * @param expected Whether both arguments match the substituted bound.
     * @see DirectPair
     * @see DirectPairBounds
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     */
    @ParameterizedTest(name = "[{index}] F = {0}, DirectPair<{1}, {2}>, expected = {3}")
    @MethodSource
    void testTypesSatisfyVariablesDirectPairRepeatedArguments(final TypeVariable<?> swapped, final Type first, final Type second, final boolean expected) {
        final TypeVariable<?>[] variables = DirectPairBounds.class.getTypeParameters();
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
        assignments.put(variables[0], swapped);
        assignments.put(swapped, variables[0]);
        assignments.put(variables[3], TypeUtils.parameterize(DirectPair.class, first, second));
        assertEquals(expected, TypeUtils.typesSatisfyVariables(assignments));
    }

    /**
     * Tests that checking for a swap preserves the one permitted read of a variable's declaration.
     *
     * <p>
     * Resolving a distinct but equal copy of {@code G} requires access to the declaration of the map key {@code G}.
     * For {@code DirectPair<G, G>}, the first argument uses the copy. For {@code DirectPair<F, G>}, a subsequent
     * {@code List<G>} bound uses the copy. Neither pair involves a swap.
     * </p>
     *
     * @param repeated Whether the pair repeats {@code G} instead of using independent variables.
     * @param valid Whether the argument supplied for the copy of {@code G} matches {@link Integer}.
     * @see #newTypeVariable(String, Type, Supplier, IntSupplier)
     * @see TypeVariable#getGenericDeclaration()
     * @see SecurityException
     * @see TypeUtils#typesSatisfyVariables(Map)
     */
    @ParameterizedTest(name = "[{index}] repeated = {0}, valid = {1}")
    @CsvSource({ "false, false", "false, true", "true, false", "true, true" })
    void testTypesSatisfyVariablesDirectPairRestrictedDeclaration(final boolean repeated, final boolean valid) {
        final AtomicInteger reads = new AtomicInteger();
        final TypeVariable<?> g = newTypeVariable("G", Object.class,
                () -> reads.incrementAndGet() == 1 ? null : new SecurityException("Repeated declaration access"), "G"::hashCode);
        final TypeVariable<?> copy = newTypeVariable("G", Object.class, false);
        final TypeVariable<?> f = newTypeVariable("F", Object.class, false);
        final TypeVariable<?> p = newTypeVariable("P", TypeUtils.parameterize(DirectPair.class, repeated ? copy : f, g), false);
        final Class<?> argument = valid ? Integer.class : String.class;
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
        if (!repeated) {
            assignments.put(f, String.class);
        }
        assignments.put(g, Integer.class);
        assignments.put(p, TypeUtils.parameterize(DirectPair.class, repeated ? argument : String.class, Integer.class));
        if (!repeated) {
            final TypeVariable<?> list = newTypeVariable("L", TypeUtils.parameterize(List.class, copy), false);
            assignments.put(list, TypeUtils.parameterize(List.class, argument));
        }
        assertEquals(valid, TypeUtils.typesSatisfyVariables(assignments));
        assertEquals(1, reads.get());
    }

    /**
     * Tests a repeated pair bound when the second pair parameter maps to a variable but no assignment maps back to it.
     *
     * <p>
     * The first occurrence of {@code F} is the map key. The second is a distinct, equal copy whose lookup reads the
     * key's declaration. Comparing the assignment for {@code B} with the first occurrence would consume that read.
     * </p>
     *
     * @param unrelated Whether {@code B} maps to an unrelated variable instead of the copy of {@code F}.
     * @param valid Whether both arguments match the assignment for {@code F}.
     * @see #newTypeVariable(String, Type, Supplier, IntSupplier)
     * @see TypeVariable#getGenericDeclaration()
     * @see TypeUtils#typesSatisfyVariables(Map)
     */
    @ParameterizedTest(name = "[{index}] unrelated = {0}, valid = {1}")
    @CsvSource({ "false, false", "false, true", "true, false", "true, true" })
    void testTypesSatisfyVariablesDirectPairRestrictedDeclarationWithoutSwap(final boolean unrelated, final boolean valid) {
        final AtomicInteger reads = new AtomicInteger();
        final TypeVariable<?> f = newTypeVariable("F", Object.class,
                () -> reads.incrementAndGet() == 1 ? null : new SecurityException("Repeated declaration access"), "F"::hashCode);
        final TypeVariable<?> copy = newTypeVariable("F", Object.class, false);
        final TypeVariable<?> q = newTypeVariable("Q", TypeUtils.parameterize(DirectPair.class, f, copy), false);
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
        assignments.put(f, String.class);
        assignments.put(DirectPair.class.getTypeParameters()[1], unrelated ? newTypeVariable("G", Object.class, false) : copy);
        assignments.put(q, TypeUtils.parameterize(DirectPair.class, String.class, valid ? String.class : Integer.class));
        assertEquals(valid, TypeUtils.typesSatisfyVariables(assignments));
        assertTrue(reads.get() <= 1, () -> "Declaration reads = " + reads.get());
    }

    /**
     * Tests direct and inherited pairs with limited access to the candidate's raw type or owner.
     *
     * <p>
     * With {@code F = String}, the repeated bound requires {@code DirectPair<String, String>}. Assigning {@code G = Number}
     * for the independent bound requires {@code DirectPair<String, Number>}. {@link InheritedPair} passes both arguments unchanged to {@link DirectPair}.
     * </p>
     *
     * @param raw The candidate declaration.
     * @param restricted The property with limited access.
     * @param repeated Whether the bound repeats {@code F} in the second position.
     * @param valid Whether the second argument matches its bound.
     * @see DirectPairBounds
     * @see #assertRestrictedCandidate(Map, TypeVariable, ParameterizedType, TypeAccess, boolean)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     */
    @ParameterizedTest(name = "[{index}] {0}, {1}, repeated = {2}, valid = {3}")
    @MethodSource
    void testTypesSatisfyVariablesDirectPairRestrictedMetadata(final Class<?> raw, final TypeAccess restricted, final boolean repeated, final boolean valid) {
        final TypeVariable<?>[] variables = DirectPairBounds.class.getTypeParameters();
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
        assignments.put(variables[0], String.class);
        if (!repeated) {
            assignments.put(variables[1], Number.class);
        }
        final Class<?> second = repeated ? String.class : Number.class;
        final ParameterizedType candidate = TypeUtils.parameterize(raw, String.class, valid ? second : Integer.class);
        assertRestrictedCandidate(assignments, variables[repeated ? 3 : 2], candidate, restricted, valid);
    }

    /**
     * Supplies both pair bounds and both outcomes for each restricted candidate lookup.
     *
     * @return The candidate declaration, restricted property, bound choice, and expected result.
     */
    static Stream<Arguments> testTypesSatisfyVariablesDirectPairRestrictedMetadata() {
        return Stream.of(false, true).flatMap(repeated -> Stream.of(false, true).flatMap(valid -> Stream.of(
                Arguments.of(DirectPair.class, TypeAccess.RAW_TYPE, repeated, valid),
                Arguments.of(InheritedPair.class, TypeAccess.RAW_TYPE, repeated, valid),
                Arguments.of(DirectPair.class, TypeAccess.OWNER, repeated, valid))));
    }

    /**
     * Tests direct pair validation when access to a type variable's declaring method is denied.
     *
     * <p>
     * The private method's {@code X} occurs in either candidate position or in the assignments {@code B -> F -> X} and {@code B -> X -> B}.
     * Comparing variables can require access to the private method and throw {@link SecurityException}. These cases preserve the existing
     * validation results under that restriction. In particular, Commons Lang accepts the swap and still rejects {@code DirectPair<X, Integer>}
     * for the bound {@code DirectPair<?, String>}.
     * </p>
     *
     * <p>
     * A JDK type variable can skip equality checks against a proxy. Use real variables in a child JVM with an empty policy
     * so the restriction cannot affect other tests. JDK 24 permanently disabled the Security Manager.
     * </p>
     *
     * @param scenario The position or assignment involving the restricted variable.
     * @param expected Whether validation accepts the assignments when access to the private method is denied.
     * @param tempDir The directory for the empty policy and child JVM log.
     * @throws Exception If creating the policy or running the child JVM fails.
     * @see RestrictedPairBounds
     * @see TypeVariable#getGenericDeclaration()
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see #assertChildJvm(Class, Path, List, String...)
     * @see <a href="https://openjdk.org/jeps/486">JEP 486, Permanently Disable the Security Manager</a>
     */
    @ParameterizedTest(name = "[{index}] {0}, expected = {1}")
    @CsvSource({ "firstString, true", "firstInteger, false", "second, true", "chain, true", "swap, true" })
    @EnabledForJreRange(max = JRE.JAVA_23)
    void testTypesSatisfyVariablesDirectPairRestrictedMethod(final String scenario, final boolean expected, @TempDir final Path tempDir) throws Exception {
        final Path policy = Files.createFile(tempDir.resolve("empty.policy"));
        final List<String> options = Arrays.asList("-Djava.security.manager=default", "-Djava.security.policy==" + policy.toUri().toASCIIString());
        assertChildJvm(RestrictedPairBounds.class, tempDir, options, scenario, Boolean.toString(expected));
    }

    /**
     * Tests that reversing the pair's parameters satisfies bounds that allow the original second argument.
     *
     * <p>
     * Substituting {@code B} for {@code F} gives {@code DirectPair<B, A>} or {@code DirectPair<B, ?>} (JLS 4.5).
     * The candidate {@code DirectPair<B, A>} matches the first exactly. The second accepts {@code A} through its
     * unbounded wildcard (JLS 4.5.1 and 4.10.2).
     * </p>
     *
     * @param wildcard Whether the second bound argument is {@code ?} instead of {@code A}.
     * @see DirectPair.ReversedBounds
     * @see #testTypesSatisfyVariablesDirectPairRepeatedArguments(TypeVariable, Type, Type, boolean)
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     */
    @ParameterizedTest(name = "[{index}] wildcard = {0}")
    @ValueSource(booleans = { false, true })
    void testTypesSatisfyVariablesDirectPairReversedArguments(final boolean wildcard) {
        final TypeVariable<?>[] parameters = DirectPair.class.getTypeParameters();
        final TypeVariable<?>[] variables = DirectPair.ReversedBounds.class.getTypeParameters();
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
        assignments.put(variables[0], parameters[1]);
        assignments.put(parameters[1], variables[0]);
        assignments.put(variables[wildcard ? 2 : 1], TypeUtils.parameterize(DirectPair.class, parameters[1], parameters[0]));
        assertTrue(TypeUtils.typesSatisfyVariables(assignments));
    }

    /**
     * Tests that checking a direct pair preserves the one declaration read needed to validate a later list bound.
     *
     * <p>
     * The private method's {@code X} appears in {@code DirectPair<X, String>}, {@code DirectPair<B, X>} or the chain
     * {@code B -> F -> X} for {@code DirectPair<B, A>}. Commons Lang accepts all three pairs with these assignments.
     * With {@code T = String}, the subsequent bound {@code L extends List<T>} must accept {@code List<String>} and reject {@code List<Integer>}.
     * </p>
     *
     * <p>
     * This test assumes that separate method lookups yield distinct but equal {@link TypeVariable} instances for {@code T}.
     * Comparing them when resolving the list bound requires one read of the method declaration. The reflection API permits the JVM to reuse
     * the same instance, in which case the lookup can skip that read and the test fails even if validation returns the expected result.
     * </p>
     *
     * @param scenario The position or assignment involving {@code X}.
     * @param matching Whether to supply {@code List<String>} instead of {@code List<Integer>}.
     * @param tempDir The directory for the child JVM policy and log.
     * @throws Exception If writing the policy or running the child JVM fails.
     * @see RestrictedPairBounds.LimitedAccess
     * @see TypeVariable#getGenericDeclaration()
     * @see ProtectionDomain#implies(Permission)
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see #testTypesSatisfyVariablesDirectPairRestrictedMethod(String, boolean, Path)
     * @see #assertChildJvm(Class, Path, List, String...)
     */
    @ParameterizedTest(name = "[{index}] {0}, matching = {1}")
    @CsvSource({ "firstString, true", "firstString, false", "second, true", "second, false", "chain, true", "chain, false" })
    @EnabledForJreRange(max = JRE.JAVA_23)
    void testTypesSatisfyVariablesDirectPairSingleDeclarationRead(final String scenario, final boolean matching, @TempDir final Path tempDir) throws Exception {
        final Path policy = tempDir.resolve("single-read.policy");
        Files.write(policy, Arrays.asList("grant {", "  permission java.lang.RuntimePermission \"createClassLoader\";",
                "  permission java.lang.RuntimePermission \"accessDeclaredMembers\";", "};"), StandardCharsets.UTF_8);
        final List<String> options = Arrays.asList("-Djava.security.manager=default", "-Djava.security.policy==" + policy.toUri().toASCIIString());
        assertChildJvm(RestrictedPairBounds.LimitedAccess.class, tempDir, options, scenario, "accessDeclaredMembers", "1", Boolean.toString(matching));
    }

    /**
     * Tests pair validation when the sorted assignment map cannot look up a type parameter used only as a value.
     *
     * <p>
     * Only the method variables {@code F} and {@code Q} have entries. The comparator either casts each declaration to
     * {@link Method} or unboxes the variable's rank. Looking up the class variable {@code DirectPair.B} fails in both cases.
     * </p>
     *
     * @param <F> The variable assigned the second parameter of {@link DirectPair}.
     * @param <Q> The candidate subject to the repeated bound.
     * @param ranked Whether to order keys by rank instead of by declaring method and variable name.
     * @param valid Whether the candidate supplies {@code B} in both positions.
     * @param testInfo Supplies the method declaring the variables.
     * @see TreeMap#get(Object)
     * @see TypeVariable#getGenericDeclaration()
     * @see TypeUtils#typesSatisfyVariables(Map)
     */
    @ParameterizedTest(name = "[{index}] ranked = {0}, valid = {1}")
    @CsvSource({ "false, false", "false, true", "true, false", "true, true" })
    <F, Q extends DirectPair<F, F>> void testTypesSatisfyVariablesDirectPairSortedMap(final boolean ranked, final boolean valid, final TestInfo testInfo) {
        final TypeVariable<?>[] variables = testInfo.getTestMethod().get().getTypeParameters();
        final TypeVariable<?> b = DirectPair.class.getTypeParameters()[1];
        final Comparator<TypeVariable<?>> comparator;
        if (ranked) {
            final Map<TypeVariable<?>, Integer> ranks = new HashMap<>();
            ranks.put(variables[0], 0);
            ranks.put(variables[1], 1);
            comparator = Comparator.comparingInt(ranks::get);
        } else {
            comparator = Comparator.comparing((TypeVariable<?> variable) -> ((Method) variable.getGenericDeclaration()).getName())
                    .thenComparing(TypeVariable::getName);
        }
        final Map<TypeVariable<?>, Type> assignments = new TreeMap<>(comparator);
        assignments.put(variables[0], b);
        assignments.put(variables[1], TypeUtils.parameterize(DirectPair.class, b, valid ? b : String.class));
        final Class<? extends RuntimeException> failure = ranked ? NullPointerException.class : ClassCastException.class;
        assertThrowsExactly(failure, () -> assignments.get(b));
        assertEquals(valid, TypeUtils.typesSatisfyVariables(assignments));
    }

    /**
     * Tests that a candidate with an incompatible raw type is rejected without resolving the bound's arguments.
     *
     * <p>
     * {@code Set<String>} cannot satisfy a list or pair bound regardless of its type arguments. Swapping {@code F} from
     * {@link DirectPairBounds} with {@code B} from {@link DirectPair} does not change that result. Record the attempted
     * access separately so that catching a resolution failure cannot hide an unnecessary lookup.
     * </p>
     *
     * @param raw The declaration of the lazy bound.
     * @param failure The exception thrown on access to the bound's arguments.
     * @param swapped Whether to include the reciprocal assignments for {@code F} and {@code B}.
     * @see ParameterizedType#getActualTypeArguments()
     * @see Class#getTypeParameters()
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see TypeNotPresentException
     * @see MalformedParameterizedTypeException
     * @see SecurityException
     */
    @ParameterizedTest(name = "[{index}] {0}, {1}, swapped = {2}")
    @MethodSource
    void testTypesSatisfyVariablesIncompatibleRawTypeUnresolvedBound(final Class<?> raw, final RuntimeException failure, final boolean swapped) {
        final AtomicBoolean requested = new AtomicBoolean();
        final ParameterizedType bound = new ParameterizedType() {
            @Override
            public Type[] getActualTypeArguments() {
                requested.set(true);
                throw failure;
            }

            @Override
            public Type getOwnerType() {
                return null;
            }

            @Override
            public Type getRawType() {
                return raw;
            }
        };
        final TypeVariable<?> variable = newTypeVariable("P", bound, false);
        final Type candidate = TypeUtils.parameterize(Set.class, String.class);
        final Map<TypeVariable<?>, Type> assignments;
        if (swapped) {
            final TypeVariable<?> f = DirectPairBounds.class.getTypeParameters()[0];
            final TypeVariable<?> b = DirectPair.class.getTypeParameters()[1];
            assignments = new LinkedHashMap<>();
            assignments.put(f, b);
            assignments.put(b, f);
            assignments.put(variable, candidate);
        } else {
            assignments = Collections.singletonMap(variable, candidate);
        }
        assertFalse(TypeUtils.typesSatisfyVariables(assignments));
        assertFalse(requested.get(), "Incompatible raw types should rule out the candidate");
    }

    /**
     * Supplies argument resolution failures for one- and two-parameter declarations with and without a swap.
     *
     * @return The bound declaration, the failure on argument access, and whether to include the swap.
     */
    static Stream<Arguments> testTypesSatisfyVariablesIncompatibleRawTypeUnresolvedBound() {
        return Stream.of(false, true).flatMap(swapped -> Stream.of(List.class, DirectPair.class).flatMap(raw -> Stream.of(
                Arguments.of(raw, new TypeNotPresentException("missing.Type", null), swapped),
                Arguments.of(raw, new MalformedParameterizedTypeException(), swapped),
                Arguments.of(raw, new SecurityException("Argument access denied"), swapped))));
    }

    /**
     * Tests validation of the collected arguments for two nested lower bounds before and after replacing the list argument.
     *
     * <p>
     * For {@code DoubleLowerBound<B, A, A, P>}, substituting the declared parameters once gives
     * {@code P extends List<? super List<? super Class<B>>>} (JLS 4.5). Each lower bound reverses the subtype check (JLS 4.5.1).
     * Replacing {@code Class<B>} in the supplied argument with {@code Class<C>} would require {@code Class<C>} to be a subtype of
     * {@code Class<B>}. The independent variables do not satisfy that requirement, including when the element is inherited
     * through {@link ArrayList} (JLS 4.10.2).
     * </p>
     *
     * @param field The field supplying a direct or inherited list with a fixed or wildcard element.
     * @param tempDir The directory for the child JVM log.
     * @throws Exception If running the child JVM or reading its log fails.
     * @see DoubleLowerBound
     * @see #assertChildJvm(Class, Path, String...)
     * @see TypeUtils#getTypeArguments(ParameterizedType)
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     */
    @ParameterizedTest
    @ValueSource(strings = { "direct", "directWildcard", "inherited", "inheritedWildcard" })
    void testTypesSatisfyVariablesDoubleLowerBound(final String field, @TempDir final Path tempDir) throws Exception {
        assertChildJvm(DoubleLowerBound.class, tempDir, DoubleLowerBound.class.getName(), field);
    }

    /**
     * Tests validation of the collected arguments when a fixed declared argument is compared with a supplied wildcard.
     *
     * <p>
     * Substitution gives {@code P extends List<? super List<Class<B>>>} (JLS 4.5). The outer lower bound requires
     * {@code List<Class<B>>} to be a subtype of the supplied element type (JLS 4.5.1 and 4.10.2). This holds for
     * {@code List<? super Class<B>>}. Using {@code List<? super Class<C>>} instead would require {@code Class<C>} to be
     * a subtype of {@code Class<B>}. The assignment for {@code C} must not rewrite the supplied argument.
     * </p>
     *
     * @param field The field supplying a direct or inherited list with a fixed or wildcard element.
     * @param tempDir The directory for the child JVM log.
     * @throws Exception If running the child JVM or reading its log fails.
     * @see MixedLowerBound
     * @see DoubleLowerBound
     * @see DoubleLowerBound#main(String[])
     * @see TypeUtils#getTypeArguments(ParameterizedType)
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     */
    @ParameterizedTest
    @ValueSource(strings = { "direct", "directWildcard", "inherited", "inheritedWildcard" })
    void testTypesSatisfyVariablesMixedLowerBound(final String field, @TempDir final Path tempDir) throws Exception {
        assertChildJvm(DoubleLowerBound.class, tempDir, MixedLowerBound.class.getName(), field);
    }

    /**
     * Tests that validation accepts the arguments collected from compiler-checked fields with nested wildcard bounds.
     *
     * <p>
     * In the field declarations, exchanging {@code X} and {@code Y} while assigning {@code X} to {@code Z} changes {@code List<Z>} to
     * {@code List<X>} in the bound (JLS 4.5). Upper bounds preserve the direction of the subtype check and each
     * lower bound reverses it (JLS 4.5.1). After one or two upper bounds or two lower bounds, the declaration is
     * again the target. Its {@code ? super List<X>} contains both {@code List<X>} and {@code ? super List<X>},
     * including when the list argument is inherited through {@link ArrayList} (JLS 4.10.2).
     * </p>
     *
     * @param field A compiler-checked parameterization of the declaration.
     * @param tempDir The directory for the child JVM log.
     * @throws Exception If running the child JVM or reading its log fails.
     * @see SwappedArguments
     * @see SwappedArguments#main(String[])
     * @see TypeUtils#getTypeArguments(ParameterizedType)
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     */
    @ParameterizedTest
    @MethodSource
    void testTypesSatisfyVariablesNestedWildcardDirection(final Field field, @TempDir final Path tempDir) throws Exception {
        assertChildJvm(SwappedArguments.class, tempDir, field.getDeclaringClass().getName(), field.getName());
    }

    /**
     * Supplies each compiler-checked field with a lower bound nested beneath two lower bounds or one or two upper bounds.
     *
     * @return The fields whose type arguments must satisfy their bounds.
     */
    static Stream<Field> testTypesSatisfyVariablesNestedWildcardDirection() {
        return Stream.of(SwappedArguments.ThreeLower.class, SwappedArguments.TwoUpperLower.class, SwappedArguments.UpperLower.class)
                .flatMap(declaration -> Arrays.stream(declaration.getDeclaredFields())).filter(field -> !field.isSynthetic());
    }

    /**
     * Tests bound validation after collecting the arguments of a compiler-checked parameterization.
     *
     * <p>
     * Exchanging {@code A} and {@code B} simultaneously changes the bound of {@code P} from {@code Map<A, B>} to
     * {@code Map<B, A>} (JLS 4.5). Both {@code Map<B, A>} and {@code HashMap<B, A>} satisfy this bound because the
     * latter implements the former with the same argument positions (JLS 4.10.2).
     * </p>
     *
     * <p>
     * In the nested field, {@code List<Class<Y>>} satisfies {@code List<? extends Class<Y>>} because the wildcard
     * contains {@code Class<Y>} (JLS 4.5.1).
     * </p>
     *
     * @param field The field supplying the direct, inherited, or nested argument.
     * @param tempDir The directory for the child JVM log.
     * @throws Exception If running the child JVM or reading its log fails.
     * @see SwappedArguments
     * @see #assertChildJvm(Class, Path, String...)
     * @see TypeUtils#getTypeArguments(ParameterizedType)
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     */
    @ParameterizedTest
    @ValueSource(strings = { "direct", "inherited", "nested" })
    void testTypesSatisfyVariablesSwappedFieldArguments(final String field, @TempDir final Path tempDir) throws Exception {
        final Class<?> declaration = "nested".equals(field) ? SwappedArguments.Nested.class : SwappedArguments.class;
        assertChildJvm(SwappedArguments.class, tempDir, declaration.getName(), field);
    }

    /**
     * Tests that validation accepts direct and inherited list arguments collected from fields that swap or rotate variables.
     *
     * <p>
     * Substituting once changes {@code List<Z>} to {@code List<X>} in {@link SwappedArguments.ListLower} and
     * {@code Class<Z>} to {@code Class<Y>} in {@link SwappedArguments.ClassLower} (JLS 4.5). For either result {@code S},
     * {@code ? super S} contains both {@code S} and {@code ? super S} (JLS 4.5.1). The same arguments are inherited
     * through {@link ArrayList} (JLS 4.10.2). Reversing the subtype check must leave the supplied argument unchanged.
     * </p>
     *
     * @param declaration The declaration with a nested list or class bound.
     * @param field The compiler-checked parameterization.
     * @param tempDir The directory for the child JVM log.
     * @throws Exception If running the child JVM or reading its log fails.
     * @see SwappedArguments
     * @see TypeUtils#getTypeArguments(ParameterizedType)
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     */
    @ParameterizedTest
    @MethodSource
    void testTypesSatisfyVariablesSwappedNestedLowerBound(final Class<?> declaration, final String field, @TempDir final Path tempDir) throws Exception {
        assertChildJvm(SwappedArguments.class, tempDir, declaration.getName(), field);
    }

    /**
     * Supplies each nested lower bound with fixed and wildcard arguments, directly and through {@link ArrayList}.
     *
     * @return The declaration and name of each field to check.
     */
    static Stream<Arguments> testTypesSatisfyVariablesSwappedNestedLowerBound() {
        return Stream.of(SwappedArguments.ListLower.class, SwappedArguments.ClassLower.class).flatMap(declaration ->
                Stream.of("direct", "directWildcard", "inherited", "inheritedWildcard").map(field -> Arguments.of(declaration, field)));
    }

    /**
     * Tests direct map arguments against bounds involving swapped variables.
     *
     * <p>
     * Swapping {@code F} with {@code Map.V} changes {@code Map<F, F>} to {@code Map<V, V>} through simultaneous substitution
     * (JLS 4.5). Only {@code Map<V, V>} supplies both required arguments. In {@code Map<V, K>}, the key argument cannot replace
     * the independent value argument {@code K} (JLS 4.5.1).
     * </p>
     *
     * <p>
     * Swapping {@code F} with {@code Map.K} instead changes {@code Map<String, F>} to {@code Map<String, K>},
     * which the matching candidate continues to satisfy.
     * </p>
     *
     * @param variable The bounded variable {@code P} or {@code Q}.
     * @param swapped The type parameter of {@link Map} swapped with {@code F}.
     * @param candidate The direct map type to check.
     * @param expected Whether the candidate satisfies the substituted bound.
     * @see SwappedMapBounds
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see TypeUtils#parameterize(Class, Type...)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     */
    @ParameterizedTest(name = "[{index}] F = {1}, {0} = {2}, expected = {3}")
    @MethodSource
    void testTypesSatisfyVariablesSwappedMapBoundDirect(final TypeVariable<?> variable, final TypeVariable<?> swapped, final Type candidate,
            final boolean expected) {
        final TypeVariable<?> f = SwappedMapBounds.class.getTypeParameters()[0];
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
        assignments.put(f, swapped);
        assignments.put(swapped, f);
        assignments.put(variable, candidate);
        assertEquals(expected, TypeUtils.typesSatisfyVariables(assignments));
    }

    /**
     * Tests a swap when the caller's sorted map compares type variables by name alone.
     *
     * <p>
     * The map can store {@code F} or {@code V} from another declaration. Its comparator treats those keys as
     * equivalent to the variables used in the swap even though the variables are unequal according to {@code equals}.
     * The assignments still require {@code Map<V, V>} for {@code Q extends Map<F, F>}.
     * </p>
     *
     * @param otherF Whether to store {@code F} from {@link DirectPairBounds}.
     * @param otherV Whether to store {@code V} from {@link HashMap}.
     * @param value The candidate map's value argument.
     * @see SwappedMapBounds
     * @see SortedMap#comparator()
     * @see TreeMap#get(Object)
     * @see TypeVariable#getGenericDeclaration()
     * @see TypeUtils#typesSatisfyVariables(Map)
     */
    @ParameterizedTest(name = "[{index}] other F = {0}, other V = {1}, Map<V, {2}>")
    @MethodSource
    void testTypesSatisfyVariablesSwappedMapBoundDirectComparator(final boolean otherF, final boolean otherV, final Type value) {
        final TypeVariable<?>[] variables = SwappedMapBounds.class.getTypeParameters();
        final TypeVariable<?> f = variables[0];
        final TypeVariable<?> v = Map.class.getTypeParameters()[1];
        final Map<TypeVariable<?>, Type> assignments = new TreeMap<>(Comparator.comparing(TypeVariable::getName));
        assignments.put(otherF ? DirectPairBounds.class.getTypeParameters()[0] : f, v);
        assignments.put(otherV ? HashMap.class.getTypeParameters()[1] : v, f);
        assignments.put(variables[2], TypeUtils.parameterize(Map.class, v, value));
        assertSame(v, assignments.get(f));
        assertSame(f, assignments.get(v));
        assertEquals(v.equals(value), TypeUtils.typesSatisfyVariables(assignments));
    }

    /**
     * Supplies matching and mismatching value arguments with a comparator-equivalent key on either side of the swap or both.
     *
     * @return The two key choices and the candidate value argument.
     */
    static Stream<Arguments> testTypesSatisfyVariablesSwappedMapBoundDirectComparator() {
        final TypeVariable<?>[] parameters = Map.class.getTypeParameters();
        return Stream.of(parameters[1], parameters[0], String.class).flatMap(value -> Stream.of(
                Arguments.of(true, false, value),
                Arguments.of(false, true, value),
                Arguments.of(true, true, value)));
    }

    /**
     * Tests mapped bounds when a sorted map permits entry iteration but denies lookup of a bound variable.
     *
     * @param reciprocal Whether the denied lookup is for {@code Map.V}.
     * @see Map#get(Object)
     * @see Map#entrySet()
     * @see SortedMap
     * @see SecurityException
     * @see TypeUtils#typesSatisfyVariables(Map)
     */
    @ParameterizedTest(name = "[{index}] reciprocal = {0}")
    @ValueSource(booleans = { false, true })
    void testTypesSatisfyVariablesSwappedMapBoundDirectDeniedLookup(final boolean reciprocal) {
        final TypeVariable<?>[] variables = SwappedMapBounds.class.getTypeParameters();
        final TypeVariable<?> f = variables[0];
        final TypeVariable<?> v = Map.class.getTypeParameters()[1];
        final TypeVariable<?> denied = reciprocal ? v : f;
        final Map<TypeVariable<?>, Type> assignments = new TreeMap<TypeVariable<?>, Type>(Comparator.comparing(TypeVariable::getName)) {
            private static final long serialVersionUID = 1L;

            @Override
            public Type get(final Object key) {
                if (denied.equals(key)) {
                    throw new SecurityException("Lookup denied for " + denied.getName());
                }
                return super.get(key);
            }
        };
        assignments.put(f, v);
        assignments.put(v, f);
        assignments.put(variables[2], TypeUtils.parameterize(Map.class, v, v));
        assertThrowsExactly(SecurityException.class, () -> assignments.get(denied));
        assertTrue(TypeUtils.typesSatisfyVariables(assignments));
    }

    /**
     * Tests equal, distinct representations of a repeated map-bound variable when either declaration is restricted.
     *
     * <p>
     * Both representations denote {@code F}, so swapping {@code F} with {@code Map.V} requires {@code Map<V, V>}.
     * The caller map stores a third, accessible representation. Comparing the bound representations can require declaration
     * access even though the existing assignment lookup can resolve both through the accessible caller-map key.
     * </p>
     *
     * @param restrictedFirst Whether the first bound representation denies declaration access.
     * @param restrictedSecond Whether the second bound representation denies declaration access.
     * @see TypeVariable#getGenericDeclaration()
     * @see SecurityException
     * @see #newTypeVariable(String, Type, Supplier, IntSupplier, Class)
     * @see TypeUtils#typesSatisfyVariables(Map)
     */
    @ParameterizedTest(name = "[{index}] restrictedFirst = {0}, restrictedSecond = {1}")
    @CsvSource({ "false, false", "false, true", "true, false", "true, true" })
    void testTypesSatisfyVariablesSwappedMapBoundDirectEquality(final boolean restrictedFirst, final boolean restrictedSecond) {
        final TypeVariable<?>[] variables = SwappedMapBounds.class.getTypeParameters();
        final Class<?> declaration = SwappedMapBounds.class;
        final TypeVariable<?> key = newTypeVariable("F", Object.class, () -> null, variables[0]::hashCode, declaration);
        final TypeVariable<?> f = newTypeVariable("F", Object.class, () -> restrictedFirst ? new SecurityException("first F") : null,
                variables[0]::hashCode, declaration);
        final TypeVariable<?> copy = newTypeVariable("F", Object.class, () -> restrictedSecond ? new SecurityException("second F") : null,
                variables[0]::hashCode, declaration);
        final TypeVariable<?> q = newTypeVariable("Q", TypeUtils.parameterize(Map.class, f, copy), () -> null, variables[2]::hashCode, declaration);
        final TypeVariable<?> v = Map.class.getTypeParameters()[1];
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
        assignments.put(key, v);
        assignments.put(v, key);
        assignments.put(q, TypeUtils.parameterize(Map.class, v, v));
        assertNotSame(key, f);
        assertNotSame(key, copy);
        assertNotSame(f, copy);
        assertEquals(f, key);
        assertEquals(copy, key);
        if (restrictedFirst) {
            assertThrows(SecurityException.class, () -> key.equals(f));
        } else {
            assertEquals(key, f);
        }
        if (restrictedSecond) {
            assertThrows(SecurityException.class, () -> f.equals(copy));
        } else {
            assertEquals(f, copy);
        }
        assertTrue(TypeUtils.typesSatisfyVariables(assignments));
    }

    /**
     * Tests repeated bounds with a restricted declaration when {@code F} and the second type parameter exchange places.
     *
     * <p>
     * The first occurrence of {@code F} is a distinct, equal copy of the key used in the second position.
     * Comparing the copy with the key reads the key's declaration. The candidate must supply the second parameter
     * of the declaration in both positions after substitution (JLS 4.5).
     * </p>
     *
     * @param raw The declaration of the candidate and the bound.
     * @param sorted Whether the assignments are ordered by variable name.
     * @param valid Whether the second argument matches the substituted variable.
     * @param limit The maximum permitted reads of the key's declaration.
     * @see #newTypeVariable(String, Type, Supplier, IntSupplier)
     * @see TypeVariable#getGenericDeclaration()
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     */
    @ParameterizedTest(name = "[{index}] {0}, sorted = {1}, valid = {2}, limit = {3}")
    @MethodSource
    void testTypesSatisfyVariablesSwappedPairRestrictedDeclaration(final Class<?> raw, final boolean sorted, final boolean valid, final int limit) {
        final AtomicInteger reads = new AtomicInteger();
        final TypeVariable<?> f = newTypeVariable("F", Object.class,
                () -> reads.incrementAndGet() <= limit ? null : new SecurityException("Repeated declaration access"), "F"::hashCode);
        final TypeVariable<?> copy = newTypeVariable("F", Object.class, false);
        final TypeVariable<?> q = newTypeVariable("Q", TypeUtils.parameterize(raw, copy, f), false);
        final TypeVariable<?>[] parameters = raw.getTypeParameters();
        final TypeVariable<?> second = parameters[1];
        final Type mismatch = raw == Map.class ? parameters[0] : String.class;
        final Map<TypeVariable<?>, Type> assignments = sorted ? new TreeMap<>(Comparator.comparing(TypeVariable::getName)) : new LinkedHashMap<>();
        assignments.put(f, second);
        assignments.put(second, f);
        assignments.put(q, TypeUtils.parameterize(raw, second, valid ? second : mismatch));
        assertEquals(valid, TypeUtils.typesSatisfyVariables(assignments));
        assertTrue(reads.get() <= limit, () -> "Declaration reads = " + reads.get());
    }

    /**
     * Supplies the declaration read limits for swapped pairs and maps.
     *
     * <p>
     * Pair validation resolves the copy once. The direct map check compares the repeated arguments and, for an
     * insertion-ordered map, looks up the copy by equality. Only matching maps continue to argument collection.
     * </p>
     *
     * @return The declaration, assignment order, expected result, and maximum declaration reads.
     */
    static Stream<Arguments> testTypesSatisfyVariablesSwappedPairRestrictedDeclaration() {
        return Stream.of(
                Arguments.of(DirectPair.class, false, false, 1),
                Arguments.of(DirectPair.class, false, true, 1),
                Arguments.of(DirectPair.class, true, false, 1),
                Arguments.of(DirectPair.class, true, true, 1),
                Arguments.of(Map.class, false, false, 2),
                Arguments.of(Map.class, false, true, 3),
                Arguments.of(Map.class, true, false, 1),
                Arguments.of(Map.class, true, true, 2));
    }

    /**
     * Tests candidate metadata access when swapping {@code F} with {@code B} in {@code Q extends DirectPair<F, F>}.
     *
     * <p>
     * The matching {@code DirectPair<B, B>} and mismatching {@code DirectPair<B, Integer>} must be checked without
     * an extra read of the raw type, owner, or actual arguments.
     * </p>
     *
     * @param restricted The property with limited access.
     * @param valid Whether to supply {@code B} as the second argument.
     * @see DirectPairBounds
     * @see #assertRestrictedCandidate(Map, TypeVariable, ParameterizedType, TypeAccess, boolean)
     */
    @ParameterizedTest(name = "[{index}] {0}, valid = {1}")
    @CsvSource({ "RAW_TYPE, false", "RAW_TYPE, true", "OWNER, false", "OWNER, true", "ARGUMENTS, false", "ARGUMENTS, true" })
    void testTypesSatisfyVariablesSwappedPairRestrictedMetadata(final TypeAccess restricted, final boolean valid) {
        final TypeVariable<?>[] variables = DirectPairBounds.class.getTypeParameters();
        final TypeVariable<?> b = DirectPair.class.getTypeParameters()[1];
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
        assignments.put(variables[0], b);
        assignments.put(b, variables[0]);
        final ParameterizedType candidate = TypeUtils.parameterize(DirectPair.class, b, valid ? b : Integer.class);
        assertRestrictedCandidate(assignments, variables[3], candidate, restricted, valid);
    }

    /**
     * Tests direct map supertypes against a repeated bound after swapping variables.
     *
     * <p>
     * Swapping {@code F} with {@code Map.V} changes {@code Map<F, F>} to {@code Map<V, V>} (JLS 4.5).
     * {@code HashMap<V, V>} supplies both required arguments. {@code HashMap<V, String>} supplies the required key but
     * has the wrong value type. Neither {@code HashMap<K, V>} nor {@code HashMap<K, K>} supplies the required key
     * (JLS 4.5.1 and 4.10.2).
     * </p>
     *
     * <p>
     * {@code DuplicatedMapArguments<String, V>} directly implements {@code Map<V, V>}, so it satisfies the repeated bound.
     * Its independent first argument {@code String} must not be mistaken for the inherited map key (JLS 4.10.2).
     * </p>
     *
     * <p>
     * Swapping {@code F} with {@code Map.K} gives {@code Q} the bound {@code Map<K, K>} (JLS 4.5).
     * Both {@code HashMap<K, K>} and {@code HashMap<K, String>} supply the required key. Only {@code HashMap<K, K>}
     * supplies the required value type (JLS 4.5.1 and 4.10.2).
     * </p>
     *
     * @param swapped The type parameter of {@link Map} swapped with {@code F}.
     * @param candidate The type with a direct map supertype to check.
     * @param expected Whether the candidate satisfies the substituted bound.
     * @see SwappedMapBounds
     * @see DuplicatedMapArguments
     * @see #testTypesSatisfyVariablesSwappedMapBoundInherited(Class)
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see TypeUtils#parameterize(Class, Type...)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     */
    @ParameterizedTest(name = "[{index}] F = {0}, Q = {1}, expected = {2}")
    @MethodSource
    void testTypesSatisfyVariablesSwappedMapBoundDirectParent(final TypeVariable<?> swapped, final Type candidate, final boolean expected) {
        final TypeVariable<?>[] variables = SwappedMapBounds.class.getTypeParameters();
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
        assignments.put(variables[0], swapped);
        assignments.put(swapped, variables[0]);
        assignments.put(variables[2], candidate);
        assertEquals(expected, TypeUtils.typesSatisfyVariables(assignments));
    }

    /**
     * Tests that Commons Lang accepts map implementations that satisfy the substituted bound after swapping type variables.
     *
     * <p>
     * Swapping {@code F} with {@code Map}'s key parameter {@code K} changes the bound of {@code P} to {@code Map<String, K>}
     * (JLS 4.5). Each candidate implements {@code Map<String, K>} with {@code String} as its key type and {@code K}
     * as its value type (JLS 4.10.2).
     * </p>
     *
     * @param mapType The map implementation to check.
     * @see SwappedMapBounds
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     */
    @ParameterizedTest
    @ValueSource(classes = { HashMap.class, LinkedHashMap.class, TreeMap.class })
    void testTypesSatisfyVariablesSwappedMapBoundInherited(final Class<?> mapType) {
        final TypeVariable<?>[] variables = SwappedMapBounds.class.getTypeParameters();
        final TypeVariable<?> k = Map.class.getTypeParameters()[0];
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
        assignments.put(variables[0], k);
        assignments.put(k, variables[0]);
        assignments.put(variables[1], TypeUtils.parameterize(mapType, String.class, k));
        assertTrue(TypeUtils.typesSatisfyVariables(assignments));
    }

    /**
     * Tests that Commons Lang accepts member types whose enclosing type supplies the required map value type.
     *
     * <p>
     * Swapping {@code F} with {@code Map}'s key parameter {@code K} changes the bound of {@code P} to {@code Map<String, K>} (JLS 4.5).
     * For {@code SwappedMapOwner<Object, K>}, both {@code Child<String>} and {@code Simple} inherit {@code Map<String, K>}
     * (JLS 4.5.2 and 4.10.2).
     * </p>
     *
     * @param k The key parameter of {@link Map} swapped with {@code F}.
     * @param candidate The member type to check.
     * @see SwappedMapBounds
     * @see SwappedMapOwner.Child
     * @see SwappedMapOwner.Simple
     * @see TypeUtils#typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.2">JLS 4.5.2, Members and Constructors of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     */
    @ParameterizedTest
    @MethodSource
    void testTypesSatisfyVariablesSwappedMapBoundOwner(final TypeVariable<?> k, final Type candidate) {
        final TypeVariable<?>[] variables = SwappedMapBounds.class.getTypeParameters();
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
        assignments.put(variables[0], k);
        assignments.put(k, variables[0]);
        assignments.put(variables[1], candidate);
        assertTrue(TypeUtils.typesSatisfyVariables(assignments));
    }

    /**
     * Tests upper and lower wildcard bounds when a non-generic type is represented by a synthetic {@link ParameterizedType}.
     *
     * <p>
     * Commons Lang can represent {@code CharSequence} with {@code TypeUtils.parameterize(CharSequence.class)} as well as {@code CharSequence.class}.
     * In either representation, {@code String} is a subtype of {@code CharSequence} and {@code Integer} is not (JLS 4.5.1 and 4.10.2).
     * Even a raw {@code ArrayList} implements {@code Serializable} without unchecked conversion (JLS 4.8 and 5.1.9).
     * </p>
     *
     * <p>
     * {@code Outer.Inner.class} and {@code TypeUtils.parameterize(Outer.Inner.class)} represent the same raw member type (JLS 4.8).
     * This also applies to {@code Outer.Inner.Deep}. The type {@code Outer<String>.Inner} requires the owner's type argument
     * even though {@code Inner} declares no type parameters (JLS 4.5).
     * </p>
     *
     * <p>
     * Raw {@code Outer.Inner} is not a subtype of {@code Outer<String>.Inner} (JLS 4.10.2 and 5.1.9).
     * Consequently, {@code List<Outer.Inner>} fails {@code List<? extends Outer<String>.Inner>}, and
     * {@code List<Outer<String>.Inner>} fails {@code List<? super Outer.Inner>} (JLS 4.5.1).
     * </p>
     *
     * @param declaration The declaration with an upper or lower wildcard bound.
     * @param bound The assignment for {@code T}.
     * @param elementType The element type of the candidate list.
     * @param expected Whether the candidate satisfies the bound.
     * @see TypeUtils#parameterize(Class, Type...)
     * @see TypeUtils#parameterizeWithOwner(Type, Class, Type...)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.8">JLS 4.8, Raw Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.9">JLS 5.1.9, Unchecked Conversion</a>
     */
    @ParameterizedTest(name = "[{index}] {0}, T = {1}, V = List<{2}>: {3}")
    @MethodSource({ "testTypesSatisfyVariablesSyntheticNonGenericType", "testTypesSatisfyVariablesSyntheticRawOwner",
            "testTypesSatisfyVariablesSyntheticInheritedOwner", "testTypesSatisfyVariablesSyntheticDeclaringClass",
            "testTypesSatisfyVariablesSyntheticTypeVariableOwner" })
    void testTypesSatisfyVariablesSyntheticNonGenericType(final Class<?> declaration, final Type bound, final Type elementType, final boolean expected) {
        final Type candidate = TypeUtils.parameterize(List.class, elementType);
        final ParameterizedType type = TypeUtils.parameterize(declaration, bound, Object.class, candidate);
        assertEquals(expected, TypeUtils.typesSatisfyVariables(TypeUtils.getTypeArguments(type)));
    }

    /**
     * Tests that a missing or malformed owner preserves the assignability result for both wildcard directions.
     * The declaring class is available, but the synthetic member cannot resolve its owner type.
     *
     * @param declaration The class declaring the upper or lower wildcard bound.
     * @param failure The exception type thrown by the owner lookup.
     * @see ParameterizedType#getOwnerType()
     * @see TypeNotPresentException
     * @see MalformedParameterizedTypeException
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     */
    @ParameterizedTest
    @MethodSource
    void testTypesSatisfyVariablesUnresolvedOwner(final Class<?> declaration, final Class<? extends RuntimeException> failure) {
        assertInaccessibleOwner(declaration, Outer.Inner.class, () -> {
            if (failure == TypeNotPresentException.class) {
                throw new TypeNotPresentException("missing.Outer", null);
            }
            throw new MalformedParameterizedTypeException();
        }, failure);
    }

    /**
     * Tests both list bounds with a hidden copy of a member class. The original owner does not declare the hidden copy,
     * so asking for its declaring class can throw {@link IncompatibleClassChangeError}.
     *
     * @param declaration The class declaring the list bound.
     * @throws IOException If reading the member class fails.
     * @throws ReflectiveOperationException If defining the hidden class fails.
     * @see Class#getDeclaringClass()
     * @see <a href="https://openjdk.org/jeps/371">JEP 371, Hidden Classes</a>
     */
    @EnabledForJreRange(min = JRE.JAVA_15)
    @ParameterizedTest
    @ValueSource(classes = { WildcardUpperBounds.Owner.class, WildcardUpperBounds.ListBound.class })
    void testTypesSatisfyVariablesWildcardHiddenMember(final Class<?> declaration) throws IOException, ReflectiveOperationException {
        assertWildcardListElement(declaration, hiddenIntegerList());
    }

    /**
     * Tests that assigning a variable its own bound leaves the identical wildcard's upper bound unresolved.
     * Only an explicit lookup of {@code VersionedList<Integer>} should fail when {@code VersionedList} is missing.
     *
     * @throws IOException If reading the box class fails.
     * @throws NoSuchMethodException If the fixture method cannot be found.
     * @see WildcardType#getUpperBounds()
     * @see TypeNotPresentException
     */
    @Test
    void testTypesSatisfyVariablesWildcardIdenticalArgument() throws IOException, NoSuchMethodException {
        final Class<?> box = new FixtureClassLoader().define(classBytes(VersionedBox.class));
        final TypeVariable<?> variable = box.getDeclaredMethod("checkSelf").getTypeParameters()[0];
        final ParameterizedType bound = (ParameterizedType) variable.getBounds()[0];
        assertTrue(TypeUtils.typesSatisfyVariables(Collections.singletonMap(variable, bound)));
        final WildcardType wildcard = (WildcardType) bound.getActualTypeArguments()[0];
        assertEquals(VersionedList.class.getName(), assertThrows(TypeNotPresentException.class, wildcard::getUpperBounds).typeName());
    }

    /**
     * Tests that assigning {@code N} its own map bound leaves the wildcard unresolved even when the other argument is a type variable.
     *
     * <p>
     * Leaving {@code F} unassigned or mapping it to itself preserves the map type.
     * Validation succeeds despite the missing {@code VersionedList}. Explicitly
     * resolving the wildcard's upper or lower bound throws {@link TypeNotPresentException}.
     * </p>
     *
     * @param upper Whether the wildcard has an explicit upper bound.
     * @param selfAssignment Whether to map {@code F} to itself.
     * @throws IOException If reading the box class fails.
     * @throws NoSuchMethodException If the fixture method cannot be found.
     * @see WildcardType#getLowerBounds()
     * @see WildcardType#getUpperBounds()
     * @see TypeNotPresentException
     * @see TypeUtils#typesSatisfyVariables(Map)
     */
    @ParameterizedTest(name = "[{index}] upper = {0}, selfAssignment = {1}")
    @CsvSource({ "false, false", "false, true", "true, false", "true, true" })
    void testTypesSatisfyVariablesWildcardIdenticalArgumentWithVariable(final boolean upper, final boolean selfAssignment)
            throws IOException, NoSuchMethodException {
        final Class<?> box = new FixtureClassLoader().define(classBytes(VersionedBox.class));
        final TypeVariable<?>[] variables = box.getDeclaredMethod(upper ? "checkSelfUpper" : "checkSelfLower").getTypeParameters();
        final ParameterizedType bound = (ParameterizedType) variables[1].getBounds()[0];
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>();
        if (selfAssignment) {
            assignments.put(variables[0], variables[0]);
        }
        assignments.put(variables[1], bound);
        assertTrue(TypeUtils.typesSatisfyVariables(assignments));
        final WildcardType wildcard = (WildcardType) bound.getActualTypeArguments()[upper ? 1 : 0];
        final TypeNotPresentException failure = assertThrows(TypeNotPresentException.class, upper ? wildcard::getUpperBounds : wildcard::getLowerBounds);
        assertEquals(VersionedList.class.getName(), failure.typeName());
    }

    /**
     * Tests a box compiled against {@code VersionedList<Integer>} when the runtime version of {@code VersionedList} is no longer generic.
     *
     * @param tempDir The directory for compiling the replacement list.
     * @throws IOException If writing the source or reading a class file fails.
     * @throws NoSuchMethodException If the fixture method cannot be found.
     * @see TypeVariable#getBounds()
     * @see MalformedParameterizedTypeException
     */
    @Test
    void testTypesSatisfyVariablesWildcardMalformedBound(@TempDir final Path tempDir) throws IOException, NoSuchMethodException {
        final JavaCompiler compiler = ToolProvider.getSystemJavaCompiler();
        assertNotNull(compiler, "A JDK compiler is required to create the non-generic list");
        final Path source = tempDir.resolve("VersionedList.java");
        final String code = "package " + VersionedList.class.getPackage().getName() + "; interface VersionedList extends java.util.List<Integer> {}";
        Files.write(source, code.getBytes(StandardCharsets.UTF_8));
        assertEquals(0, compiler.run(null, null, null, "-proc:none", "-encoding", "UTF-8", "-d", tempDir.toString(), source.toString()));
        final FixtureClassLoader loader = new FixtureClassLoader();
        final Path classFile = tempDir.resolve(VersionedList.class.getName().replace('.', '/') + ".class");
        loader.define(Files.readAllBytes(classFile));
        assertUnresolvedBoxBound(loader.define(classBytes(VersionedBox.class)), MalformedParameterizedTypeException.class);
    }

    /**
     * Tests a box whose declared bound refers to a missing {@code VersionedList}.
     *
     * @throws IOException If reading the box class fails.
     * @throws NoSuchMethodException If the fixture method cannot be found.
     * @see TypeVariable#getBounds()
     * @see TypeNotPresentException
     */
    @Test
    void testTypesSatisfyVariablesWildcardMissingBound() throws IOException, NoSuchMethodException {
        final Class<?> box = new FixtureClassLoader().define(classBytes(VersionedBox.class));
        assertUnresolvedBoxBound(box, TypeNotPresentException.class);
    }

    /**
     * Tests both list bounds with a member whose loader cannot load its owner.
     * Checking {@code List<?>} must avoid the owner lookup entirely. A parameterized upper bound may require
     * the lookup, which throws {@link NoClassDefFoundError} when the owner is missing.
     *
     * @param declaration The class declaring the list bound.
     * @throws IOException If reading the member class fails.
     * @see Class#getDeclaringClass()
     */
    @ParameterizedTest
    @ValueSource(classes = { WildcardUpperBounds.Owner.class, WildcardUpperBounds.ListBound.class })
    void testTypesSatisfyVariablesWildcardMissingOwner(final Class<?> declaration) throws IOException {
        final Set<String> requestedClasses = new HashSet<>();
        final Class<?> member = new FixtureClassLoader() {
            @Override
            protected Class<?> findClass(final String name) throws ClassNotFoundException {
                requestedClasses.add(name);
                return super.findClass(name);
            }
        }.define(classBytes(WildcardUpperBounds.ListOwner.IntegerList.class));
        requestedClasses.clear();
        assertWildcardListElement(declaration, member);
        if (declaration == WildcardUpperBounds.Owner.class) {
            assertFalse(requestedClasses.contains(WildcardUpperBounds.ListOwner.class.getName()),
                    "Checking List<?> should not request the member's declaring class");
        }
    }

    /**
     * Tests a box whose declared bound refers to a version of {@code VersionedList} compiled for a newer Java release.
     *
     * @throws IOException If reading the box class fails.
     * @throws NoSuchMethodException If the fixture method cannot be found.
     * @see TypeVariable#getBounds()
     * @see UnsupportedClassVersionError
     */
    @Test
    void testTypesSatisfyVariablesWildcardUnsupportedBoundVersion() throws IOException, NoSuchMethodException {
        final Class<?> box = loadWithUnsupportedDependency(VersionedBox.class, VersionedList.class);
        assertUnresolvedBoxBound(box, UnsupportedClassVersionError.class);
    }

    /**
     * Tests that {@code List<? extends IntegerList>} still satisfies the list bound when the member's declaring class
     * has an unsupported class version. The member inherits {@code List<Integer>} independently of its owner.
     *
     * @throws IOException If reading the member class fails.
     * @see Class#getDeclaringClass()
     * @see UnsupportedClassVersionError
     */
    @Test
    void testTypesSatisfyVariablesWildcardUnsupportedOwnerVersion() throws IOException {
        final Class<?> member = loadWithUnsupportedDependency(WildcardUpperBounds.ListOwner.IntegerList.class, WildcardUpperBounds.ListOwner.class);
        final TypeVariable<?> variable = WildcardUpperBounds.ListBound.class.getTypeParameters()[0];
        assertTrue(TypeUtils.typesSatisfyVariables(Collections.singletonMap(variable, listExtending(member))));
        assertThrows(UnsupportedClassVersionError.class, member::getDeclaringClass);
    }

    /**
     * Tests that generic wrappers preserve access order when a denied comparison precedes an accessible match.
     * The matching key is followed by another entry, so a native lookup would move it and invalidate the iterator.
     *
     * @param valid Whether the dependent variable's assignment satisfies its substituted bound.
     * @see #newMapWrappers(Map)
     * @see LinkedHashMap#LinkedHashMap(int, float, boolean)
     * @see TypeVariable#getGenericDeclaration()
     * @see TypeUtils#typesSatisfyVariables(Map)
     */
    @ParameterizedTest
    @ValueSource(booleans = { false, true })
    void testTypesSatisfyVariablesWrappedAccessOrderCollision(final boolean valid) {
        final TypeVariable<?> key = newTypeVariable("BB", Object.class, false);
        final TypeVariable<?> restricted = newTypeVariable("Aa", Object.class, true);
        final TypeVariable<?> bound = newTypeVariable("BB", Object.class, false);
        final TypeVariable<?> last = newTypeVariable("X", Object.class, false);
        final Map<TypeVariable<?>, Type> assignments = new LinkedHashMap<>(16, 0.75f, true);
        assignments.put(key, Number.class);
        assignments.put(restricted, Object.class);
        assignments.put(newTypeVariable("U", bound, false), valid ? Integer.class : String.class);
        assignments.put(last, Object.class);
        assignments.get(key);
        assignments.get(last);
        assertSame(restricted, assignments.keySet().iterator().next());
        assertThrows(SecurityException.class, () -> bound.equals(restricted));
        for (final Map<TypeVariable<?>, Type> map : newMapWrappers(assignments)) {
            final Object[] order = map.keySet().toArray();
            assertEquals(valid, TypeUtils.typesSatisfyVariables(map), map.getClass().getName());
            assertArrayEquals(order, map.keySet().toArray());
        }
    }

    /**
     * Tests comparator lookup through generic wrappers that conceal the sorted-map interface.
     *
     * @param valid Whether the dependent variable's assignment satisfies its substituted bound.
     * @see #newMapWrappers(Map)
     * @see SortedMap#comparator()
     * @see TreeMap#descendingMap()
     * @see TreeMap#subMap(Object, boolean, Object, boolean)
     * @see TypeVariable#getGenericDeclaration()
     * @see TypeUtils#typesSatisfyVariables(Map)
     */
    @ParameterizedTest
    @ValueSource(booleans = { false, true })
    void testTypesSatisfyVariablesWrappedSortedMapRestrictedAssignment(final boolean valid) {
        final TypeVariable<?> key = newTypeVariable("BB", Object.class, true);
        final TypeVariable<?> bound = newTypeVariable("BB", Object.class, false);
        final TypeVariable<?> variable = newTypeVariable("U", bound, false);
        final TreeMap<TypeVariable<?>, Type> assignments = new TreeMap<>(Comparator.comparing(TypeVariable::getName));
        assignments.put(key, Number.class);
        assignments.put(variable, valid ? Integer.class : String.class);
        assertNotSame(key, bound);
        assertThrows(SecurityException.class, () -> bound.equals(key));
        for (final Map<TypeVariable<?>, Type> sorted : Arrays.asList(assignments, assignments.descendingMap(),
                assignments.subMap(key, true, variable, true))) {
            for (final Map<TypeVariable<?>, Type> map : newMapWrappers(sorted)) {
                assertFalse(map instanceof SortedMap<?, ?>);
                assertSame(Number.class, map.get(bound));
                final Object[] order = map.keySet().toArray();
                assertEquals(valid, TypeUtils.typesSatisfyVariables(map), map.getClass().getName());
                assertArrayEquals(order, map.keySet().toArray());
            }
        }
    }

    /**
     * Tests that a comparator lookup returning no assignment retains the missing-assignment exception through generic wrappers.
     *
     * @see #newMapWrappers(Map)
     * @see SortedMap#comparator()
     * @see IllegalArgumentException
     * @see TypeUtils#typesSatisfyVariables(Map)
     */
    @Test
    void testTypesSatisfyVariablesWrappedSortedMapUnassigned() {
        final TypeVariable<?> restricted = newTypeVariable("Aa", Object.class, true);
        final TypeVariable<?> bound = newTypeVariable("BB", Object.class, false);
        final Map<TypeVariable<?>, Type> assignments = new TreeMap<>(Comparator.comparing(TypeVariable::getName));
        assignments.put(restricted, Object.class);
        assignments.put(newTypeVariable("U", bound, false), Integer.class);
        assertEquals(restricted.hashCode(), bound.hashCode());
        assertThrows(SecurityException.class, () -> bound.equals(restricted));
        for (final Map<TypeVariable<?>, Type> map : newMapWrappers(assignments)) {
            assertNull(map.get(bound));
            final Object[] order = map.keySet().toArray();
            assertThrows(IllegalArgumentException.class, () -> TypeUtils.typesSatisfyVariables(map));
            assertArrayEquals(order, map.keySet().toArray());
        }
    }

    @ParameterizedTest
    @MethodSource
    void testTypeToString(final Type type) {
        // No stack overflow
        assertNotNull(TypeUtils.toString(type));
    }

    @Test
    void testUnboundedWildcardType() {
        final WildcardType unbounded = TypeUtils.wildcardType().withLowerBounds((Type) null).withUpperBounds().build();
        assertTrue(TypeUtils.equals(TypeUtils.WILDCARD_ALL, unbounded));
        assertEquals(TypeUtils.WILDCARD_ALL.hashCode(), unbounded.hashCode());
        assertArrayEquals(new Type[] { Object.class }, TypeUtils.getImplicitUpperBounds(unbounded));
        assertArrayEquals(new Type[] { null }, TypeUtils.getImplicitLowerBounds(unbounded));
        assertEquals("?", TypeUtils.toString(unbounded));
        assertEquals("?", unbounded.toString());
        assertNullPointerException(() -> TypeUtils.getImplicitLowerBounds(null));
        assertNullPointerException(() -> TypeUtils.getImplicitUpperBounds(null));
    }

    @Test
    void testUnrollVariables() {
        final TypeVariable<?>[] variables = ArrayList.class.getTypeParameters();
        final ParameterizedType parameterizedType = TypeUtils.parameterize(ArrayList.class, variables);
        assertEquals("java.util.ArrayList<E>", TypeUtils.unrollVariables(null, parameterizedType).getTypeName());
        final Map<TypeVariable<?>, Type> mapping = Collections.<TypeVariable<?>, Type>singletonMap(variables[0], String.class);
        assertEquals("java.util.ArrayList<java.lang.String>", TypeUtils.unrollVariables(mapping, parameterizedType).getTypeName());
    }

    @Test
    void testUnrollVariablesCycleThroughTypeArgumentAndOwner() {
        // LANG-1836: Map<Inner, T> whose argument Inner has the Map as its owner. The cycle is left as it is instead of overflowing the stack, while T is unrolled.
        final TypeVariable<?> t = Outer.class.getTypeParameters()[0];
        final CyclicParameterizedType inner = new CyclicParameterizedType(Outer.Inner.class);
        final CyclicParameterizedType map = new CyclicParameterizedType(Map.class, inner, t);
        inner.setOwnerType(map);
        final Map<TypeVariable<?>, Type> mapping = Collections.<TypeVariable<?>, Type>singletonMap(t, String.class);
        final Type[] unrolledArguments = ((ParameterizedType) TypeUtils.unrollVariables(mapping, map)).getActualTypeArguments();
        assertSame(inner, unrolledArguments[0]);
        assertEquals(String.class, unrolledArguments[1]);
    }

    @Test
    void testUnrollVariablesCyclicOwnerChain() {
        // LANG-1836: A -> owner B<T> -> owner A is left as it is and must not cause a StackOverflowError.
        final TypeVariable<?> t = Outer.class.getTypeParameters()[0];
        final CyclicParameterizedType a = new CyclicParameterizedType(Outer.Inner.class);
        final CyclicParameterizedType b = new CyclicParameterizedType(Outer.class, t);
        a.setOwnerType(b);
        b.setOwnerType(a);
        final Map<TypeVariable<?>, Type> mapping = Collections.<TypeVariable<?>, Type>singletonMap(t, String.class);
        final ParameterizedType unrolled = (ParameterizedType) TypeUtils.unrollVariables(mapping, a);
        assertEquals(Outer.Inner.class, unrolled.getRawType());
        assertSame(b, unrolled.getOwnerType());
    }

    @Test
    void testUnrollVariablesCyclicOwnerChainFromEitherType() {
        // LANG-1836: the cycle is left alone whichever type of the cycle is unrolled first.
        final TypeVariable<?> t = Outer.class.getTypeParameters()[0];
        final CyclicParameterizedType a = new CyclicParameterizedType(Outer.Inner.class);
        final CyclicParameterizedType b = new CyclicParameterizedType(Outer.class, t);
        a.setOwnerType(b);
        b.setOwnerType(a);
        final Map<TypeVariable<?>, Type> mapping = Collections.<TypeVariable<?>, Type>singletonMap(t, String.class);
        assertSame(b, TypeUtils.unrollVariables(mapping, b));
    }

    @Test
    void testUnrollVariablesGenericArray() {
        final TypeVariable<?> variable = ArrayValues.class.getTypeParameters()[0];
        final GenericArrayType array = TypeUtils.genericArrayType(variable);
        assertSame(array, TypeUtils.unrollVariables(Collections.emptyMap(), array));
        assertSame(array, TypeUtils.unrollVariables(Collections.singletonMap(variable, variable), array));
        assertEquals(String[].class, TypeUtils.unrollVariables(Collections.singletonMap(variable, String.class), array));
        final Type list = TypeUtils.parameterize(List.class, String.class);
        assertEquals(TypeUtils.genericArrayType(list), TypeUtils.unrollVariables(Collections.singletonMap(variable, list), array));
        assertEquals(String[][].class,
                TypeUtils.unrollVariables(Collections.singletonMap(variable, String.class), TypeUtils.genericArrayType(array)));
    }

    @Test
    void testUnrollVariablesGenericArrayCyclicAssignment() {
        final TypeVariable<?> variable = ArrayValues.class.getTypeParameters()[0];
        final GenericArrayType array = TypeUtils.genericArrayType(variable);
        final Map<TypeVariable<?>, Type> mapping = Collections.singletonMap(variable, array);
        assertSame(array, TypeUtils.unrollVariables(mapping, variable));
        assertSame(variable, array.getGenericComponentType());
    }

    @Test
    void testUnrollVariablesGenericArraySelfReference() {
        final GenericArrayType array = new GenericArrayType() {
            @Override
            public Type getGenericComponentType() {
                return this;
            }
        };
        assertSame(array, TypeUtils.unrollVariables(Collections.emptyMap(), array));
        assertSame(array, array.getGenericComponentType());
    }

    @Test
    void testUnrollVariablesMultiLevelOwnerType() throws NoSuchFieldException {
        final TypeVariable<?> t = Outer.class.getTypeParameters()[0];
        final TypeVariable<?> u = Outer.InnerU.class.getTypeParameters()[0];
        final Map<TypeVariable<?>, Type> mapping = new HashMap<>();
        mapping.put(t, String.class);
        mapping.put(u, Integer.class);
        final Type original = Outer.InnerU.class.getDeclaredField("deep").getGenericType();
        final Type outer = TypeUtils.parameterize(Outer.class, String.class);
        final Type inner = TypeUtils.parameterizeWithOwner(outer, Outer.InnerU.class, Integer.class);
        final Type expected = TypeUtils.parameterizeWithOwner(inner, Outer.InnerU.Deep.class, String.class);
        assertEquals(expected, TypeUtils.unrollVariables(mapping, original));
        assertTrue(TypeUtils.containsTypeVariables(original));
    }

    @Test
    void testUnrollVariablesMutuallyCyclicAssignments() {
        final TypeVariable<?> t = Outer.class.getTypeParameters()[0];
        final TypeVariable<?> u = Outer.InnerU.class.getTypeParameters()[0];
        final Map<TypeVariable<?>, Type> mapping = new HashMap<>();
        mapping.put(t, u);
        mapping.put(u, t);
        assertSame(t, TypeUtils.unrollVariables(mapping, t));
        assertSame(u, TypeUtils.unrollVariables(mapping, u));
        final Type repeated = TypeUtils.parameterize(Map.class, t, t);
        assertSame(repeated, TypeUtils.unrollVariables(mapping, repeated));
    }

    @Test
    void testUnrollVariablesOwnerType() throws NoSuchFieldException {
        // LANG-1836
        final TypeVariable<?> t = Outer.class.getTypeParameters()[0];
        final Map<TypeVariable<?>, Type> mapping = Collections.<TypeVariable<?>, Type>singletonMap(t, String.class);
        final ParameterizedType outerString = TypeUtils.parameterize(Outer.class, String.class);
        // Outer<T>.Inner -> Outer<String>.Inner
        assertEquals(TypeUtils.parameterizeWithOwner(outerString, Outer.Inner.class),
                TypeUtils.unrollVariables(mapping, Outer.class.getDeclaredField("inner").getGenericType()));
        // Outer<T>.InnerU<Integer> -> Outer<String>.InnerU<Integer>
        assertEquals(TypeUtils.parameterizeWithOwner(outerString, Outer.InnerU.class, Integer.class),
                TypeUtils.unrollVariables(mapping, Outer.class.getDeclaredField("innerUInteger").getGenericType()));
        // Outer<T>.InnerU<T> -> Outer<String>.InnerU<String>
        assertEquals(TypeUtils.parameterizeWithOwner(outerString, Outer.InnerU.class, String.class),
                TypeUtils.unrollVariables(mapping, Outer.class.getDeclaredField("innerUT").getGenericType()));
        // Map.Entry<T, Integer> -> Map.Entry<String, Integer>: the raw owner Map.class is left unchanged.
        assertEquals(TypeUtils.parameterizeWithOwner(Map.class, Map.Entry.class, String.class, Integer.class),
                TypeUtils.unrollVariables(mapping, Outer.class.getDeclaredField("entry").getGenericType()));
    }

    @Test
    void testUnrollVariablesRepeatedVariable() throws NoSuchFieldException {
        final TypeVariable<?> t = Outer.class.getTypeParameters()[0];
        final Map<TypeVariable<?>, Type> mapping = Collections.<TypeVariable<?>, Type>singletonMap(t, String.class);
        // Map<T, T> -> Map<String, String>: every occurrence of T is unrolled, not only the first.
        assertEquals(TypeUtils.parameterize(Map.class, String.class, String.class),
                TypeUtils.unrollVariables(mapping, Outer.class.getDeclaredField("map").getGenericType()));
    }

    @Test
    void testUnrollVariablesReturnsTheSameTypeWhenNothingChanges() {
        // LANG-1836: a type that unrolling does not change is returned as it is instead of being rebuilt.
        final TypeVariable<?> t = Outer.class.getTypeParameters()[0];
        final Type listOfT = TypeUtils.parameterize(List.class, t);
        assertSame(listOfT, TypeUtils.unrollVariables(Collections.emptyMap(), listOfT));
        final Type listOfString = TypeUtils.parameterize(List.class, String.class);
        assertSame(listOfString, TypeUtils.unrollVariables(Collections.emptyMap(), listOfString));
    }

    @Test
    void testUnrollVariablesReturnsTheSameWildcardWhenNothingChanges() {
        final WildcardType concrete = TypeUtils.wildcardType().withUpperBounds(Number.class).build();
        assertSame(concrete, TypeUtils.unrollVariables(Collections.emptyMap(), concrete));
        final TypeVariable<?> t = Outer.class.getTypeParameters()[0];
        final WildcardType variable = TypeUtils.wildcardType().withLowerBounds(t).build();
        assertSame(variable, TypeUtils.unrollVariables(Collections.singletonMap(t, t), variable));
    }

    @Test
    void testUnrollVariablesSelfCyclicAssignment() {
        final TypeVariable<?> t = Outer.class.getTypeParameters()[0];
        final Map<TypeVariable<?>, Type> mapping = Collections.singletonMap(t, t);
        assertSame(t, TypeUtils.unrollVariables(mapping, t));
        final Type repeated = TypeUtils.parameterize(Map.class, t, t);
        assertSame(repeated, TypeUtils.unrollVariables(mapping, repeated));
    }

    @Test
    void testUnrollVariablesSelfOwnedTypeWithTypeVariable() {
        // LANG-1836
        final TypeVariable<?> t = Outer.class.getTypeParameters()[0];
        final CyclicParameterizedType self = new CyclicParameterizedType(Outer.InnerU.class, t);
        self.setOwnerType(self);
        final Map<TypeVariable<?>, Type> mapping = Collections.<TypeVariable<?>, Type>singletonMap(t, String.class);
        assertSame(self, TypeUtils.unrollVariables(mapping, self));
    }

    @Test
    void testUnrollVariablesSelfReferencingTypeArgument() {
        // LANG-1836: the cycle through the type argument is left as it is while the variable is still unrolled.
        final TypeVariable<?> t = Outer.class.getTypeParameters()[0];
        final CyclicParameterizedType self = new CyclicParameterizedType(Map.class);
        self.setTypeArguments(self, t);
        final Map<TypeVariable<?>, Type> mapping = Collections.<TypeVariable<?>, Type>singletonMap(t, String.class);
        final Type[] unrolledArguments = ((ParameterizedType) TypeUtils.unrollVariables(mapping, self)).getActualTypeArguments();
        assertSame(self, unrolledArguments[0]);
        assertEquals(String.class, unrolledArguments[1]);
    }

    /**
     * Tests that unrolling {@code K} returns {@code null} when {@code K} maps to {@code V} and {@code V} has no assignment.
     */
    @Test
    void testUnrollVariablesUnresolvedAssignmentChain() {
        final TypeVariable<?>[] variables = Map.class.getTypeParameters();
        final TypeVariable<?> k = variables[0];
        final TypeVariable<?> v = variables[1];
        assertNull(TypeUtils.unrollVariables(Collections.singletonMap(k, v), k));
    }

    @Test
    void testUnrollVariablesWildcardBounds() {
        final TypeVariable<?> t = Outer.class.getTypeParameters()[0];
        final Map<TypeVariable<?>, Type> mapping = Collections.singletonMap(t, String.class);
        final WildcardType upper = TypeUtils.wildcardType().withUpperBounds(t).build();
        final WildcardType lower = TypeUtils.wildcardType().withLowerBounds(t).build();
        final Type original = TypeUtils.parameterize(Map.class, upper, lower);
        final Type expected = TypeUtils.parameterize(Map.class,
                TypeUtils.wildcardType().withUpperBounds(String.class).build(),
                TypeUtils.wildcardType().withLowerBounds(String.class).build());
        assertEquals(expected, TypeUtils.unrollVariables(mapping, original));
        assertArrayEquals(new Type[] { t }, upper.getUpperBounds());
        assertArrayEquals(new Type[0], upper.getLowerBounds());
        assertArrayEquals(new Type[] { Object.class }, lower.getUpperBounds());
        assertArrayEquals(new Type[] { t }, lower.getLowerBounds());
        assertArrayEquals(new Type[] { upper, lower }, ((ParameterizedType) original).getActualTypeArguments());
    }

    @Test
    void testUnrollVariablesWildcardCycleThroughOwnerType() {
        // LANG-1836: {T -> Outer<? extends T>.Inner} must not cause a StackOverflowError when T is unrolled.
        final TypeVariable<?> t = Outer.class.getTypeParameters()[0];
        final WildcardType extendsT = TypeUtils.wildcardType().withUpperBounds(t).build();
        final Type outerExtendsT = TypeUtils.parameterizeWithOwner(TypeUtils.parameterize(Outer.class, extendsT), Outer.Inner.class);
        final Map<TypeVariable<?>, Type> mapping = Collections.<TypeVariable<?>, Type>singletonMap(t, outerExtendsT);
        assertEquals(outerExtendsT, TypeUtils.unrollVariables(mapping, t));
    }

    @SuppressWarnings("unlikely-arg-type")
    @Test
    void testWildcardType() throws NoSuchFieldException {
        final WildcardType simpleWildcard = TypeUtils.wildcardType().withUpperBounds(String.class).build();
        final Field cClass = AClass.class.getField("cClass");
        assertTrue(TypeUtils.equals(((ParameterizedType) cClass.getGenericType()).getActualTypeArguments()[0], simpleWildcard));
        assertEquals(String.format("? extends %s", String.class.getName()), TypeUtils.toString(simpleWildcard));
        assertEquals(String.format("? extends %s", String.class.getName()), simpleWildcard.toString());
        assertNotEquals(0, simpleWildcard.hashCode());
        assertEquals(simpleWildcard, simpleWildcard);
        assertFalse(simpleWildcard.equals(null));
        assertFalse(simpleWildcard.equals(TypeUtils.genericArrayType(String.class)));
    }

    @Test
    void testWildcardTypeBuilderDefensiveCopy() {
        // Upper bounds defensive copying on input array and getter
        final Type[] upperBounds = { String.class };
        final WildcardType wildcardUpper = TypeUtils.wildcardType().withUpperBounds(upperBounds).build();
        upperBounds[0] = Integer.class;
        assertArrayEquals(new Type[] { String.class }, wildcardUpper.getUpperBounds());
        wildcardUpper.getUpperBounds()[0] = Integer.class;
        assertArrayEquals(new Type[] { String.class }, wildcardUpper.getUpperBounds());

        // Lower bounds defensive copying on input array and getter
        final Type[] lowerBounds = { String.class };
        final WildcardType wildcardLower = TypeUtils.wildcardType().withLowerBounds(lowerBounds).build();
        lowerBounds[0] = Integer.class;
        assertArrayEquals(new Type[] { String.class }, wildcardLower.getLowerBounds());
        wildcardLower.getLowerBounds()[0] = Integer.class;
        assertArrayEquals(new Type[] { String.class }, wildcardLower.getLowerBounds());
    }

    @Test
    void testWildcardTypeImplicitUpperBound() throws NoSuchFieldException {
        final WildcardType built = TypeUtils.wildcardType().build();
        // An unbounded wildcard has an implicit upper bound of Object, per WildcardType.getUpperBounds().
        assertArrayEquals(new Type[] { Object.class }, built.getUpperBounds());
        // equals() must be symmetric with a JDK unbounded wildcard.
        final WildcardType jdk = (WildcardType) ((ParameterizedType) TypeUtilsTest.class.getField("wildcardComparable")
                .getGenericType()).getActualTypeArguments()[0];
        assertEquals(built, jdk);
        assertEquals(jdk, built);
        // Equal wildcards must share a hash code.
        assertEquals(jdk.hashCode(), built.hashCode());
        assertEquals(TypeUtils.WILDCARD_ALL, built);
        assertEquals(TypeUtils.WILDCARD_ALL.hashCode(), built.hashCode());
    }

    @Test
    void testWildcardTypeRedundantUpperBound() {
        // equals() ignores a redundant upper bound, so hashCode() must ignore it too.
        final WildcardType redundant = TypeUtils.wildcardType().withUpperBounds(Collection.class, List.class).build();
        final WildcardType simple = TypeUtils.wildcardType().withUpperBounds(List.class).build();
        assertEquals(simple, redundant);
        assertEquals(redundant, simple);
        assertEquals(simple.hashCode(), redundant.hashCode());
    }

    @Test
    void testWrap() {
        final Type t = getClass().getTypeParameters()[0];
        assertTrue(TypeUtils.equals(t, TypeUtils.wrap(t).getType()));
        assertEquals(String.class, TypeUtils.wrap(String.class).getType());
    }
}
