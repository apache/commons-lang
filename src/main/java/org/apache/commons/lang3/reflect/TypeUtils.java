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

import java.io.Serializable;
import java.lang.reflect.Array;
import java.lang.reflect.GenericArrayType;
import java.lang.reflect.GenericDeclaration;
import java.lang.reflect.MalformedParameterizedTypeException;
import java.lang.reflect.Modifier;
import java.lang.reflect.ParameterizedType;
import java.lang.reflect.Type;
import java.lang.reflect.TypeVariable;
import java.lang.reflect.WildcardType;
import java.util.Arrays;
import java.util.Collection;
import java.util.Collections;
import java.util.HashMap;
import java.util.HashSet;
import java.util.IdentityHashMap;
import java.util.List;
import java.util.Map;
import java.util.Objects;
import java.util.Set;
import java.util.SortedMap;
import java.util.TreeSet;
import java.util.function.BiPredicate;

import org.apache.commons.lang3.AppendableJoiner;
import org.apache.commons.lang3.ArrayUtils;
import org.apache.commons.lang3.ClassUtils;
import org.apache.commons.lang3.ObjectUtils;
import org.apache.commons.lang3.Validate;
import org.apache.commons.lang3.builder.Builder;

/**
 * Utility methods focusing on type inspection, particularly with regard to generics.
 *
 * @since 3.0
 */
public class TypeUtils {

    /**
     * Specifies how to compare a type with a parameterized target.
     *
     * <p>
     * Only the initial check of a directly declared bound can compare a swapped argument after one substitution (JLS 4.5).
     * Recursive comparisons may allow unchecked conversions, but they no longer compare the original argument with its declared bound.
     * </p>
     *
     * @see #typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.9">JLS 5.1.9, Unchecked Conversion</a>
     */
    private enum AssignmentMode {

        /**
         * Requires subtyping without unchecked conversion.
         */
        STRICT,

        /**
         * Allows unchecked conversion.
         */
        UNCHECKED,

        /**
         * Allows unchecked conversion when checking the original argument against a directly declared parameterized bound.
         */
        DIRECT_BOUND;

        /**
         * Tests whether this comparison allows unchecked conversion.
         *
         * @return Whether unchecked conversion is allowed.
         */
        boolean allowsUnchecked() {
            return this != STRICT;
        }
    }

    /**
     * GenericArrayType implementation class.
     */
    private static final class GenericArrayTypeImpl implements GenericArrayType {
        private final Type componentType;

        /**
         * Constructs a new instance.
         *
         * @param componentType of this array type.
         */
        private GenericArrayTypeImpl(final Type componentType) {
            this.componentType = componentType;
        }

        /**
         * {@inheritDoc}
         */
        @Override
        public boolean equals(final Object obj) {
            return obj == this || obj instanceof GenericArrayType && TypeUtils.equals(this, (GenericArrayType) obj);
        }

        /**
         * {@inheritDoc}
         */
        @Override
        public Type getGenericComponentType() {
            return componentType;
        }

        /**
         * {@inheritDoc}
         */
        @Override
        public int hashCode() {
            // Match the JDK's hash code for an equal generic array type.
            return componentType.hashCode();
        }

        /**
         * {@inheritDoc}
         */
        @Override
        public String toString() {
            return TypeUtils.toString(this);
        }
    }

    /**
     * ParameterizedType implementation class.
     */
    private static final class ParameterizedTypeImpl implements ParameterizedType {
        private final Class<?> raw;
        private final Type useOwner;
        private final Type[] typeArguments;

        /**
         * Constructs a new instance.
         *
         * @param rawClass      type.
         * @param useOwner      owner type to use, if any.
         * @param typeArguments formal type arguments.
         */
        private ParameterizedTypeImpl(final Class<?> rawClass, final Type useOwner, final Type[] typeArguments) {
            this.raw = rawClass;
            this.useOwner = useOwner;
            this.typeArguments = Arrays.copyOf(typeArguments, typeArguments.length, Type[].class);
        }

        /**
         * {@inheritDoc}
         */
        @Override
        public boolean equals(final Object obj) {
            return obj == this || obj instanceof ParameterizedType && TypeUtils.equals(this, (ParameterizedType) obj);
        }

        /**
         * {@inheritDoc}
         */
        @Override
        public Type[] getActualTypeArguments() {
            return typeArguments.clone();
        }

        /**
         * {@inheritDoc}
         */
        @Override
        public Type getOwnerType() {
            return useOwner;
        }

        /**
         * {@inheritDoc}
         */
        @Override
        public Type getRawType() {
            return raw;
        }

        /**
         * {@inheritDoc}
         */
        @Override
        public int hashCode() {
            // Match the JDK's hash code for an equal parameterized type.
            return Arrays.hashCode(typeArguments) ^ Objects.hashCode(useOwner) ^ raw.hashCode();
        }

        /**
         * {@inheritDoc}
         */
        @Override
        public String toString() {
            return TypeUtils.toString(this);
        }
    }

    /**
     * Selects how to follow a supertype path and handle an unresolved owner when checking for raw types.
     *
     * @see #hasRawSupertype(Type, Class, RawSupertypeMode)
     */
    private enum RawSupertypeMode {

        /** Follow the closest parent type for a wildcard check, tolerating an unsupported declaring class version. */
        NORMAL,

        /** Follow superclasses toward the declaring class of an inherited member. */
        OWNER,

        /** Check an inherited argument after a swap, propagating an unsupported declaring class version. */
        FIXED_ARGUMENT
    }

    /**
     * {@link WildcardType} builder.
     *
     * @since 3.2
     */
    public static class WildcardTypeBuilder implements Builder<WildcardType> {
        private Type[] upperBounds;

        private Type[] lowerBounds;

        /**
         * Constructor.
         */
        private WildcardTypeBuilder() {
        }

        /**
         * {@inheritDoc}
         */
        @Override
        public WildcardType build() {
            return new WildcardTypeImpl(upperBounds, lowerBounds);
        }

        /**
         * Specify lower bounds of the wildcard type to build.
         *
         * @param bounds to set.
         * @return {@code this} instance.
         */
        public WildcardTypeBuilder withLowerBounds(final Type... bounds) {
            this.lowerBounds = bounds;
            return this;
        }

        /**
         * Specify upper bounds of the wildcard type to build.
         *
         * @param bounds to set.
         * @return {@code this} instance.
         */
        public WildcardTypeBuilder withUpperBounds(final Type... bounds) {
            this.upperBounds = bounds;
            return this;
        }
    }

    /**
     * WildcardType implementation class.
     */
    private static final class WildcardTypeImpl implements WildcardType {
        private final Type[] upperBounds;
        private final Type[] lowerBounds;

        /**
         * Constructs a new instance.
         *
         * @param upperBounds of this type.
         * @param lowerBounds of this type.
         */
        private WildcardTypeImpl(final Type[] upperBounds, final Type[] lowerBounds) {
            // A wildcard with no explicit upper bound has an implicit upper bound of Object, per
            // WildcardType.getUpperBounds(); returning an empty array breaks equals() with a JDK wildcard.
            this.upperBounds = ArrayUtils.isNotEmpty(upperBounds) ? upperBounds.clone() : new Type[] {Object.class};
            this.lowerBounds = lowerBounds != null ? lowerBounds.clone() : ArrayUtils.EMPTY_TYPE_ARRAY;
        }

        /**
         * {@inheritDoc}
         */
        @Override
        public boolean equals(final Object obj) {
            return obj == this || obj instanceof WildcardType && TypeUtils.equals(this, (WildcardType) obj);
        }

        /**
         * {@inheritDoc}
         */
        @Override
        public Type[] getLowerBounds() {
            return lowerBounds.clone();
        }

        /**
         * {@inheritDoc}
         */
        @Override
        public Type[] getUpperBounds() {
            return upperBounds.clone();
        }

        /**
         * {@inheritDoc}
         */
        @Override
        public int hashCode() {
            // Same algorithm as the JDK's WildcardType, over the bounds that equals() compares, so that equal wildcards share a hash code.
            // A lone null lower bound means no lower bound, which the JDK reports as an empty array.
            final Type[] lower = lowerBounds.length == 1 && lowerBounds[0] == null ? ArrayUtils.EMPTY_TYPE_ARRAY : lowerBounds;
            return Arrays.hashCode(lower) ^ Arrays.hashCode(getImplicitUpperBounds(this));
        }

        /**
         * {@inheritDoc}
         */
        @Override
        public String toString() {
            return TypeUtils.toString(this);
        }
    }

    /**
     * Ampersand sign joiner.
     */
    // @formatter:off
    private static final AppendableJoiner<Type> AMP_JOINER = AppendableJoiner.<Type>builder()
            .setDelimiter(" & ")
            .setElementAppender((a, e) -> a.append(toReferenceString(e)))
            .get();
    // @formatter:on

    /**
     * Method classToString joiner.
     */
    // @formatter:off
//    private static final AppendableJoiner<TypeVariable<Class<?>>> CTJ_JOINER = AppendableJoiner.<TypeVariable<Class<?>>>builder()
//        .setDelimiter(", ")
//        .setElementAppender((a, e) -> a.append(anyToString(e)))
//        .get();
    // @formatter:on

    /**
     * Greater than and lesser than sign joiner.
     */
    // @formatter:off
    private static final AppendableJoiner<Object> GT_JOINER = AppendableJoiner.builder()
            .setPrefix("<")
            .setSuffix(">")
            .setDelimiter(", ")
            .setElementAppender((a, e) -> a.append(anyToString(e)))
            .get();
    // @formatter:on

    /**
     * Type arguments joiner.
     */
    // @formatter:off
    private static final AppendableJoiner<Type> TYPE_ARG_JOINER = AppendableJoiner.<Type>builder()
            .setPrefix("<")
            .setSuffix(">")
            .setDelimiter(", ")
            .setElementAppender((a, e) -> a.append(toReferenceString(e)))
            .get();
    // @formatter:on

    /**
     * A wildcard instance matching {@code ?}.
     *
     * @since 3.2
     */
    public static final WildcardType WILDCARD_ALL = wildcardType().withUpperBounds(Object.class).build();

    private static final ThreadLocal<Set<Type>> VISITING = ThreadLocal.withInitial(() -> Collections.newSetFromMap(new IdentityHashMap<>()));

    private static <T> String anyToString(final T object) {
        return object instanceof Type ? toString((Type) object) : object.toString();
    }


    /**
     * Formats a {@link Class} as a {@link String}.
     *
     * @param cls {@link Class} to format.
     * @return The class as a String.
     */
    private static <T> String classToString(final Class<T> cls) {
        if (cls.isArray()) {
            return toString(cls.getComponentType()) + "[]";
        }
        if (isCyclical(cls)) {
            return cls.getSimpleName() + "(cycle)";
        }
        final StringBuilder buf = new StringBuilder();
        if (cls.getEnclosingClass() != null) {
            buf.append(classToString(cls.getEnclosingClass())).append('.').append(cls.getSimpleName());
        } else {
            buf.append(cls.getName());
        }
        if (cls.getTypeParameters().length > 0) {
            GT_JOINER.join(buf, (Object[]) cls.getTypeParameters());
        }
        return buf.toString();
    }

    /**
     * Tests, recursively, whether any of the type parameters associated with {@code type} are bound to variables.
     * <p>
     * The owner type of a parameterized type, for example {@code Outer<T>} of {@code Outer<T>.Inner}, is checked as well.
     * </p>
     *
     * @param type The type to check for type variables.
     * @return Whether any of the type parameters associated with {@code type} are bound to variables.
     * @since 3.2
     */
    public static boolean containsTypeVariables(final Type type) {
        return containsTypeVariables(type, newIdentitySet());
    }

    private static boolean containsTypeVariables(final Type type, final Set<Type> visited) {
        if (type instanceof TypeVariable<?>) {
            return true;
        }
        if (type instanceof Class<?>) {
            return ((Class<?>) type).getTypeParameters().length > 0;
        }
        if (!visited.add(type)) {
            // A custom Type can contain itself, through its owner or its arguments. A type seen before, or still being examined, holds no variable that
            // would not have ended the search already.
            return false;
        }
        if (type instanceof ParameterizedType) {
            final ParameterizedType parameterizedType = (ParameterizedType) type;
            for (final Type arg : parameterizedType.getActualTypeArguments()) {
                if (containsTypeVariables(arg, visited)) {
                    return true;
                }
            }
            // A raw Class owner (for example Map.class for Map.Entry<String, Integer>) binds no variables.
            final Type ownerType = parameterizedType.getOwnerType();
            return ownerType != null && !(ownerType instanceof Class<?>) && containsTypeVariables(ownerType, visited);
        }
        if (type instanceof WildcardType) {
            final WildcardType wild = (WildcardType) type;
            for (final Type bound : getImplicitLowerBounds(wild)) {
                if (containsTypeVariables(bound, visited)) {
                    return true;
                }
            }
            for (final Type bound : getImplicitUpperBounds(wild)) {
                if (containsTypeVariables(bound, visited)) {
                    return true;
                }
            }
            return false;
        }
        if (type instanceof GenericArrayType) {
            return containsTypeVariables(((GenericArrayType) type).getGenericComponentType(), visited);
        }
        return false;
    }

    /**
     * Tries to determine the type arguments of a class/interface based on a super parameterized type's type arguments. This method is the inverse of
     * {@link #getTypeArguments(Type, Class)} which gets a class/interface's type arguments based on a subtype. It is far more limited in determining the type
     * arguments for the subject class's type variables in that it can only determine those parameters that map from the subject {@link Class} object to the
     * supertype.
     *
     * <p>
     * Example: {@link java.util.TreeSet TreeSet} sets its parameter as the parameter for {@link java.util.NavigableSet NavigableSet}, which in turn sets the
     * parameter of {@link java.util.SortedSet}, which in turn sets the parameter of {@link Set}, which in turn sets the parameter of
     * {@link java.util.Collection}, which in turn sets the parameter of {@link Iterable}. Since {@link TreeSet}'s parameter maps (indirectly) to
     * {@link Iterable}'s parameter, it will be able to determine that based on the super type {@code Iterable<? extends
     * Map<Integer, ? extends Collection<?>>>}, the parameter of {@link TreeSet} is {@code ? extends Map<Integer, ? extends
     * Collection<?>>}.
     * </p>
     *
     * @param cls                    The class whose type parameters are to be determined, not {@code null}.
     * @param superParameterizedType The super type from which {@code cls}'s type arguments are to be determined, not {@code null}.
     * @return A {@link Map} of the type assignments that could be determined for the type variables in each type in the inheritance hierarchy from {@code type}
     *         to {@code toClass} inclusive.
     * @throws NullPointerException Thrown if either {@code cls} or {@code superParameterizedType} is {@code null}.
     */
    public static Map<TypeVariable<?>, Type> determineTypeArguments(final Class<?> cls, final ParameterizedType superParameterizedType) {
        Objects.requireNonNull(cls, "cls");
        Objects.requireNonNull(superParameterizedType, "superParameterizedType");
        final Class<?> superClass = getRawType(superParameterizedType);
        // compatibility check
        if (!isAssignable(cls, superClass)) {
            return null;
        }
        if (cls.equals(superClass)) {
            return getTypeArguments(superParameterizedType, superClass, null);
        }
        // get the next class in the inheritance hierarchy
        final Type midType = getClosestParentType(cls, superClass);
        // can only be a class or a parameterized type
        if (midType instanceof Class<?>) {
            return determineTypeArguments((Class<?>) midType, superParameterizedType);
        }
        final ParameterizedType midParameterizedType = (ParameterizedType) midType;
        final Class<?> midClass = getRawType(midParameterizedType);
        // get the type variables of the mid class that map to the type
        // arguments of the super class
        final Map<TypeVariable<?>, Type> typeVarAssigns = determineTypeArguments(midClass, superParameterizedType);
        // map the arguments of the mid type to the class type variables
        mapTypeVariablesToArguments(cls, midParameterizedType, typeVarAssigns);
        return typeVarAssigns;
    }

    /**
     * Tests whether {@code t} equals {@code a}.
     *
     * @param genericArrayType LHS.
     * @param type             RHS.
     * @return boolean.
     */
    private static boolean equals(final GenericArrayType genericArrayType, final Type type) {
        return type instanceof GenericArrayType && equals(genericArrayType.getGenericComponentType(), ((GenericArrayType) type).getGenericComponentType());
    }

    /**
     * Tests whether {@code t} equals {@code p}.
     *
     * @param parameterizedType LHS.
     * @param type              RHS.
     * @return boolean.
     */
    private static boolean equals(final ParameterizedType parameterizedType, final Type type) {
        if (type instanceof ParameterizedType) {
            final ParameterizedType other = (ParameterizedType) type;
            if (equals(parameterizedType.getRawType(), other.getRawType()) && equals(parameterizedType.getOwnerType(), other.getOwnerType())) {
                return equals(parameterizedType.getActualTypeArguments(), other.getActualTypeArguments());
            }
        }
        return false;
    }

    /**
     * Tests whether the given types are equal.
     *
     * @param type1 The first type.
     * @param type2 The second type.
     * @return Whether the given types are equal.
     * @since 3.2
     */
    public static boolean equals(final Type type1, final Type type2) {
        if (Objects.equals(type1, type2)) {
            return true;
        }
        if (type1 instanceof ParameterizedType) {
            return equals((ParameterizedType) type1, type2);
        }
        if (type1 instanceof GenericArrayType) {
            return equals((GenericArrayType) type1, type2);
        }
        if (type1 instanceof WildcardType) {
            return equals((WildcardType) type1, type2);
        }
        return false;
    }

    /**
     * Tests whether the given type arrays are equal.
     *
     * @param type1 LHS.
     * @param type2 RHS.
     * @return Whether the given type arrays are equal.
     */
    private static boolean equals(final Type[] type1, final Type[] type2) {
        if (type1.length == type2.length) {
            for (int i = 0; i < type1.length; i++) {
                if (!equals(type1[i], type2[i])) {
                    return false;
                }
            }
            return true;
        }
        return false;
    }

    /**
     * Tests whether {@code wildcardType} equals {@code type}.
     *
     * @param wildcardType LHS.
     * @param type         RHS.
     * @return Whether {@code wildcardType} equals {@code type}.
     */
    private static boolean equals(final WildcardType wildcardType, final Type type) {
        if (type instanceof WildcardType) {
            final WildcardType other = (WildcardType) type;
            return equals(getImplicitLowerBounds(wildcardType), getImplicitLowerBounds(other))
                    && equals(getImplicitUpperBounds(wildcardType), getImplicitUpperBounds(other));
        }
        return false;
    }

    /**
     * Helper method to establish the formal parameters for a parameterized type.
     *
     * @param mappings  map containing the assignments.
     * @param variables expected map keys.
     * @return array of map values corresponding to specified keys.
     */
    private static Type[] extractTypeArgumentsFrom(final Map<TypeVariable<?>, Type> mappings, final TypeVariable<?>[] variables) {
        final Type[] result = new Type[variables.length];
        int index = 0;
        for (final TypeVariable<?> var : variables) {
            Validate.isTrue(mappings.containsKey(var), () -> String.format("missing argument mapping for %s", toString(var)));
            result[index++] = mappings.get(var);
        }
        return result;
    }

    /**
     * Creates a generic array type with the specified component type.
     *
     * <p>
     * The Java reflection API defines {@link GenericArrayType} for arrays whose component type is a parameterized type or a type variable.
     * This method also supports primitive component types. For example, {@code genericArrayType(boolean.class)} creates a synthetic
     * representation of {@code boolean[]}, which the Java reflection API represents as {@code boolean[].class}.
     * </p>
     *
     * @param componentType The component type of the array.
     * @return A generic array type with the specified component type.
     * @throws NullPointerException if {@code componentType} is {@code null}.
     * @since 3.2
     */
    public static GenericArrayType genericArrayType(final Type componentType) {
        return new GenericArrayTypeImpl(Objects.requireNonNull(componentType, "componentType"));
    }


    /**
     * Formats a {@link GenericArrayType} as a {@link String}.
     *
     * @param genericArrayType {@link GenericArrayType} to format.
     * @return String.
     */
    private static String genericArrayTypeToString(final GenericArrayType genericArrayType) {
        return String.format("%s[]", toReferenceString(genericArrayType.getGenericComponentType()));
    }

    /**
     * Gets the array component type of {@code type}.
     *
     * @param type The type to be checked.
     * @return component type or null if type is not an array type.
     */
    public static Type getArrayComponentType(final Type type) {
        if (type instanceof Class<?>) {
            final Class<?> cls = (Class<?>) type;
            return cls.isArray() ? cls.getComponentType() : null;
        }
        if (type instanceof GenericArrayType) {
            return ((GenericArrayType) type).getGenericComponentType();
        }
        return null;
    }

    /**
     * Gets the closest parent type to the super class specified by {@code superClass}.
     *
     * @param cls        The class in question.
     * @param superClass The super class.
     * @return The closes parent type.
     */
    private static Type getClosestParentType(final Class<?> cls, final Class<?> superClass) {
        // only look at the interfaces if the super class is also an interface
        if (superClass.isInterface()) {
            // get the generic interfaces of the subject class
            final Type[] interfaceTypes = cls.getGenericInterfaces();
            // will hold the best generic interface match found
            Type genericInterface = null;
            // find the interface closest to the super class
            for (final Type midType : interfaceTypes) {
                final Class<?> midClass;
                if (midType instanceof ParameterizedType) {
                    midClass = getRawType((ParameterizedType) midType);
                } else if (midType instanceof Class<?>) {
                    midClass = (Class<?>) midType;
                } else {
                    throw new IllegalStateException("Unexpected generic interface type found: " + midType);
                }
                // check if this interface is further up the inheritance chain
                // than the previously found match
                if (isAssignable(midClass, superClass) && isAssignable(genericInterface, (Type) midClass)) {
                    genericInterface = midType;
                }
            }
            // found a match?
            if (genericInterface != null) {
                return genericInterface;
            }
        }
        // none of the interfaces were descendants of the target class, so the
        // super class has to be one, instead
        return cls.getGenericSuperclass();
    }

    /**
     * Gets an array containing the sole type of {@link Object} if {@link TypeVariable#getBounds()} returns an empty array. Otherwise, it returns the result of
     * {@link TypeVariable#getBounds()} passed into {@link #normalizeUpperBounds}.
     *
     * @param typeVariable The subject type variable, not {@code null}.
     * @return A non-empty array containing the bounds of the type variable, which could be {@link Object}.
     * @throws NullPointerException Thrown if {@code typeVariable} is {@code null}.
     */
    public static Type[] getImplicitBounds(final TypeVariable<?> typeVariable) {
        return normalizeUpperToObject(Objects.requireNonNull(typeVariable, "typeVariable").getBounds());
    }

    /**
     * Gets an array containing a single value of {@code null} if {@link WildcardType#getLowerBounds()} returns an empty array. Otherwise, it returns the result
     * of {@link WildcardType#getLowerBounds()}.
     *
     * @param wildcardType The subject wildcard type, not {@code null}.
     * @return A non-empty array containing the lower bounds of the wildcard type, which could be null.
     * @throws NullPointerException Thrown if {@code wildcardType} is {@code null}.
     */
    public static Type[] getImplicitLowerBounds(final WildcardType wildcardType) {
        Objects.requireNonNull(wildcardType, "wildcardType");
        final Type[] bounds = wildcardType.getLowerBounds();
        return bounds.length == 0 ? new Type[] { null } : bounds;
    }

    /**
     * Gets an array containing the sole value of {@link Object} if {@link WildcardType#getUpperBounds()} returns an empty array. Otherwise, it returns the
     * result of {@link WildcardType#getUpperBounds()} passed into {@link #normalizeUpperBounds}.
     *
     * @param wildcardType The subject wildcard type, not {@code null}.
     * @return A non-empty array containing the upper bounds of the wildcard type.
     * @throws NullPointerException Thrown if {@code wildcardType} is {@code null}.
     */
    public static Type[] getImplicitUpperBounds(final WildcardType wildcardType) {
        return normalizeUpperToObject(Objects.requireNonNull(wildcardType, "wildcardType").getUpperBounds());
    }

    /**
     * Gets the generic superclass while checking an inherited member's owner. Resolving a type variable declared
     * by an enclosing method or constructor can throw {@link InternalError} if that executable has changed
     * since the local class was compiled.
     *
     * @param cls The class whose superclass is needed.
     * @return The generic superclass, or {@code null} if absent or unresolved.
     * @see Class#getEnclosingConstructor()
     * @see Class#getEnclosingMethod()
     * @see Class#getGenericSuperclass()
     * @see <a href="https://docs.oracle.com/javase/specs/jvms/se8/html/jvms-4.html#jvms-4.7.7">JVMS 4.7.7, The EnclosingMethod Attribute</a>
     */
    private static Type getOwnerSuperclass(final Class<?> cls) {
        try {
            return cls.getGenericSuperclass();
        } catch (final InternalError ex) {
            return null;
        }
    }

    /**
     * Gets the parameterized declaration of a non-static member's owner, which may inherit the member (JLS 8.5).
     * For example, if {@code Child<T> extends Outer<T>}, the superclass signature {@code Outer<T>} suffices for
     * {@code Child<String>.Inner}. The unchecked conversion check only needs to know whether the owner retains
     * its type arguments (JLS 4.5.2 and 4.10.2).
     * Resolving a qualifier's declaring class or generic superclass can violate a loading constraint
     * if two class loaders disagree on the identity of a class (JVMS 5.3.4).
     *
     * @param owner The type qualifying the member.
     * @param declaring The class declaring the member.
     * @return The parameterized declaring type, or {@code null} if the declaring type is raw or cannot be determined.
     * @see Class#getDeclaringClass()
     * @see Class#getGenericSuperclass()
     * @see LinkageError
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.2">JLS 4.5.2, Members and Constructors of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.8">JLS 4.8, Raw Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-8.html#jls-8.5">JLS 8.5, Member Type Declarations</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jvms/se8/html/jvms-5.html#jvms-5.3.4">JVMS 5.3.4, Loading Constraints</a>
     */
    private static ParameterizedType getParameterizedDeclaringType(Type owner, final Class<?> declaring) {
        final Type raw = owner instanceof ParameterizedType ? ((ParameterizedType) owner).getRawType() : owner;
        if (!(raw instanceof Class<?>) || !declaring.isAssignableFrom((Class<?>) raw)) {
            return null;
        }
        try {
            for (Class<?> cls = (Class<?>) raw; cls != declaring; cls = cls.getSuperclass()) {
                // A raw subclass erases its superclass even when the declaration supplies type arguments (JLS 4.8).
                if (isRawQualifier(owner, cls)) {
                    return null;
                }
                owner = getOwnerSuperclass(cls);
                if (owner == null) {
                    return null;
                }
            }
        } catch (final LinkageError ex) {
            // An unresolved owner cannot establish an unchecked conversion.
            return null;
        }
        return owner instanceof ParameterizedType ? (ParameterizedType) owner : null;
    }

    /**
     * Gets the raw {@link Class} corresponding to the given type.
     *
     * @param parameterizedType The type to be converted.
     * @return The corresponding {@link Class} object.
     * @throws IllegalStateException Thrown if the conversion fails.
     */
    private static Class<?> getRawType(final ParameterizedType parameterizedType) {
        final Type rawType = parameterizedType.getRawType();
        // check if raw type is a Class object
        // not currently necessary, but since the return type is Type instead of
        // Class, there's enough reason to believe that future versions of Java
        // may return other Type implementations. And type-safety checking is
        // rarely a bad idea.
        if (!(rawType instanceof Class<?>)) {
            throw new IllegalStateException("Type of rawType: " + rawType);
        }
        return (Class<?>) rawType;
    }

    /**
     * Gets the raw type of a Java type, given its context. Primarily for use with {@link TypeVariable}s and {@link GenericArrayType}s, or when you do not know
     * the runtime type of {@code type}: if you know you have a {@link Class} instance, it is already raw; if you know you have a {@link ParameterizedType}, its
     * raw type is only a method call away.
     *
     * @param type          to resolve.
     * @param assigningType type to be resolved against.
     * @return The resolved {@link Class} object or {@code null} if the type could not be resolved.
     */
    public static Class<?> getRawType(final Type type, final Type assigningType) {
        if (type instanceof Class<?>) {
            // it is raw, no problem
            return (Class<?>) type;
        }
        if (type instanceof ParameterizedType) {
            // simple enough to get the raw type of a ParameterizedType
            return getRawType((ParameterizedType) type);
        }
        if (type instanceof TypeVariable<?>) {
            if (assigningType == null) {
                return null;
            }
            // get the entity declaring this type variable
            final Object genericDeclaration = ((TypeVariable<?>) type).getGenericDeclaration();
            // can't get the raw type of a method- or constructor-declared type
            // variable
            if (!(genericDeclaration instanceof Class<?>)) {
                return null;
            }
            // get the type arguments for the declaring class/interface based
            // on the enclosing type
            final Map<TypeVariable<?>, Type> typeVarAssigns = getTypeArguments(assigningType, (Class<?>) genericDeclaration);
            // enclosingType has to be a subclass (or subinterface) of the
            // declaring type
            if (typeVarAssigns == null) {
                return null;
            }
            // get the argument assigned to this type variable
            final Type typeArgument = typeVarAssigns.get(type);
            if (typeArgument == null) {
                return null;
            }
            // get the argument for this type variable
            return getRawType(typeArgument, assigningType);
        }
        if (type instanceof GenericArrayType) {
            // get raw component type
            final Class<?> rawComponentType = getRawType(((GenericArrayType) type).getGenericComponentType(), assigningType);
            // create array type from raw component type and return its class
            return rawComponentType != null ? Array.newInstance(rawComponentType, 0).getClass() : null;
        }
        // (hand-waving) this is not the method you're looking for
        if (type instanceof WildcardType) {
            return null;
        }
        throw new IllegalArgumentException("unknown type: " + type);
    }

    /**
     * Gets the sole type argument of a parameterized type.
     *
     * @param type The type to inspect.
     * @return The type argument, or {@code null} if there is not exactly one.
     * @see ParameterizedType#getActualTypeArguments()
     */
    private static Type getSingleTypeArgument(final ParameterizedType type) {
        final Type[] arguments = type.getActualTypeArguments();
        return arguments.length == 1 ? arguments[0] : null;
    }

    /**
     * Gets the sole implicit or explicit upper bound of a wildcard with no lower bound.
     *
     * @param wildcard The wildcard to inspect.
     * @return The sole normalized upper bound if there is no lower bound, otherwise {@code null}.
     */
    private static Type getSingleUpperBound(final WildcardType wildcard) {
        final Type[] upperBounds = getImplicitUpperBounds(wildcard);
        final Type[] lowerBounds = getImplicitLowerBounds(wildcard);
        return upperBounds.length == 1 && lowerBounds.length == 1 && lowerBounds[0] == null ? upperBounds[0] : null;
    }

    /**
     * Gets the argument of a parameterized type such as {@code List<? extends E>} if its only argument is a wildcard.
     *
     * @param type The type to inspect.
     * @return The wildcard, or {@code null} for any other argument list.
     * @see ParameterizedType#getActualTypeArguments()
     */
    private static WildcardType getSingleWildcardArgument(final ParameterizedType type) {
        final Type argument = getSingleTypeArgument(type);
        return argument instanceof WildcardType ? (WildcardType) argument : null;
    }

    /**
     * Gets the source argument to compare after a swap in a directly declared bound.
     *
     * <p>
     * A direct match such as {@code List<X>} has one assignment. For {@code ArrayList<X>}, the source and {@code List} each contribute
     * one assignment (JLS 4.10.2). Only the target parameter is relevant, and its resolved argument must equal the source's sole argument.
     * </p>
     *
     * @param source The candidate parameterized type.
     * @param target The raw type of the bound.
     * @param assignments The source assignments up to and including the target.
     * @param parameter The parameter being checked.
     * @return The class or type variable supplied directly or inherited unchanged, or {@code null} if the comparison does not apply.
     * @see #getTypeArguments(ParameterizedType, Class, Map)
     * @see #typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     */
    private static Type getSourceArgumentForSwap(final ParameterizedType source, final Class<?> target, final Map<TypeVariable<?>, Type> assignments,
            final TypeVariable<?> parameter) {
        final boolean direct = assignments.size() == 1 && source.getRawType() == target;
        if (!direct && (assignments.size() != 2 || !ArrayUtils.contains(target.getTypeParameters(), parameter))) {
            return null;
        }
        final Type argument = assignments.get(parameter);
        if (!(argument instanceof Class<?> || argument instanceof TypeVariable<?>)) {
            return null;
        }
        return direct || Objects.equals(argument, getSingleTypeArgument(source)) ? argument : null;
    }

    /**
     * Gets a map of the type arguments of a class in the context of {@code toClass}.
     *
     * @param cls               The class in question.
     * @param toClass           The context class.
     * @param subtypeVarAssigns A map with type variables.
     * @return The {@link Map} with type arguments.
     */
    private static Map<TypeVariable<?>, Type> getTypeArguments(Class<?> cls, final Class<?> toClass, final Map<TypeVariable<?>, Type> subtypeVarAssigns) {
        // make sure they're assignable
        if (!isAssignable(cls, toClass)) {
            return null;
        }
        // can't work with primitives
        if (cls.isPrimitive()) {
            // both classes are primitives?
            if (toClass.isPrimitive()) {
                // dealing with widening here. No type arguments to be
                // harvested with these two types.
                return new HashMap<>();
            }
            // work with wrapper the wrapper class instead of the primitive
            cls = ClassUtils.primitiveToWrapper(cls);
        }
        // create a copy of the incoming map, or an empty one if it's null
        final HashMap<TypeVariable<?>, Type> typeVarAssigns = subtypeVarAssigns == null ? new HashMap<>() : new HashMap<>(subtypeVarAssigns);
        // has target class been reached?
        if (toClass.equals(cls)) {
            return typeVarAssigns;
        }
        // walk the inheritance hierarchy until the target class is reached
        return getTypeArguments(getClosestParentType(cls, toClass), toClass, typeVarAssigns);
    }

    /**
     * Gets all the type arguments for this parameterized type including owner hierarchy arguments such as {@code Outer<K, V>.Inner<T>.DeepInner<E>} . The
     * arguments are returned in a {@link Map} specifying the argument type for each {@link TypeVariable}.
     *
     * @param type specifies the subject parameterized type from which to harvest the parameters.
     * @return A {@link Map} of the type arguments to their respective type variables.
     */
    public static Map<TypeVariable<?>, Type> getTypeArguments(final ParameterizedType type) {
        return getTypeArguments(type, getRawType(type), null);
    }

    /**
     * Gets a map of the type arguments of a parameterized type in the context of {@code toClass}.
     *
     * @param parameterizedType The parameterized type.
     * @param toClass           The class.
     * @param subtypeVarAssigns A map with type variables.
     * @return The {@link Map} with type arguments.
     */
    private static Map<TypeVariable<?>, Type> getTypeArguments(final ParameterizedType parameterizedType, final Class<?> toClass,
            final Map<TypeVariable<?>, Type> subtypeVarAssigns) {
        final Class<?> cls = getRawType(parameterizedType);
        // make sure they're assignable
        if (!isAssignable(cls, toClass)) {
            return null;
        }
        final Type ownerType = parameterizedType.getOwnerType();
        final Map<TypeVariable<?>, Type> typeVarAssigns;
        if (ownerType instanceof ParameterizedType) {
            // get the owner type arguments first
            final ParameterizedType parameterizedOwnerType = (ParameterizedType) ownerType;
            typeVarAssigns = getTypeArguments(parameterizedOwnerType, getRawType(parameterizedOwnerType), subtypeVarAssigns);
        } else {
            // no owner, prep the type variable assignments map
            typeVarAssigns = subtypeVarAssigns == null ? new HashMap<>() : new HashMap<>(subtypeVarAssigns);
        }
        // get the subject parameterized type's arguments
        final Type[] typeArgs = parameterizedType.getActualTypeArguments();
        // and get the corresponding type variables from the raw class
        final TypeVariable<?>[] typeParams = cls.getTypeParameters();
        // map the arguments to their respective type variables
        for (int i = 0; i < typeParams.length; i++) {
            final Type typeArg = typeArgs[i];
            typeVarAssigns.put(typeParams[i], typeVarAssigns.getOrDefault(typeArg, typeArg));
        }
        if (toClass.equals(cls)) {
            // target class has been reached. Done.
            return typeVarAssigns;
        }
        // walk the inheritance hierarchy until the target class is reached
        final Type parentType = getClosestParentType(cls, toClass);
        if (parentType instanceof ParameterizedType) {
            final ParameterizedType parameterizedParentType = (ParameterizedType) parentType;
            final Type[] parentTypeArgs = parameterizedParentType.getActualTypeArguments().clone();
            for (int i = 0; i < parentTypeArgs.length; i++) {
                final Type unrolled = unrollVariables(typeVarAssigns, parentTypeArgs[i], new HashSet<>(), newIdentitySet(), true);
                if (unrolled != null) {
                    parentTypeArgs[i] = unrolled;
                }
            }
            return getTypeArguments(parameterizeWithOwner(parameterizedParentType.getOwnerType(), (Class<?>) parameterizedParentType.getRawType(), parentTypeArgs), toClass, typeVarAssigns);
        }
        return getTypeArguments(parentType, toClass, typeVarAssigns);
    }

    /**
     * Gets the type arguments of a class/interface based on a subtype. For instance, this method will determine that both of the parameters for the interface
     * {@link Map} are {@link Object} for the subtype {@link java.util.Properties Properties} even though the subtype does not directly implement the
     * {@link Map} interface.
     *
     * <p>
     * This method returns {@code null} if {@code type} is not assignable to {@code toClass}. It returns an empty map if none of the classes or interfaces in
     * its inheritance hierarchy specify any type arguments.
     * </p>
     *
     * <p>
     * A side effect of this method is that it also retrieves the type arguments for the classes and interfaces that are part of the hierarchy between
     * {@code type} and {@code toClass}. So with the above example, this method will also determine that the type arguments for {@link java.util.Hashtable
     * Hashtable} are also both {@link Object}. In cases where the interface specified by {@code toClass} is (indirectly) implemented more than once
     * (for example, where {@code toClass} specifies the interface {@link Iterable Iterable} and {@code type} specifies a parameterized type that implements
     * both {@link java.util.Set Set} and {@link java.util.Collection Collection}), this method will look at the inheritance hierarchy of only one of the
     * implementations/subclasses; the first interface encountered that isn't a subinterface to one of the others in the {@code type} to {@code toClass}
     * hierarchy.
     * </p>
     *
     * @param type    The type from which to determine the type parameters of {@code toClass}
     * @param toClass The class whose type parameters are to be determined based on the subtype {@code type}
     * @return A {@link Map} of the type assignments for the type variables in each type in the inheritance hierarchy from {@code type} to {@code toClass}
     *         inclusive.
     */
    public static Map<TypeVariable<?>, Type> getTypeArguments(final Type type, final Class<?> toClass) {
        return getTypeArguments(type, toClass, null);
    }

    /**
     * Gets a map of the type arguments of {@code type} in the context of {@code toClass}.
     *
     * @param type              The type in question.
     * @param toClass           The class.
     * @param subtypeVarAssigns A map with type variables.
     * @return The {@link Map} with type arguments.
     */
    private static Map<TypeVariable<?>, Type> getTypeArguments(final Type type, final Class<?> toClass, final Map<TypeVariable<?>, Type> subtypeVarAssigns) {
        if (type instanceof Class<?>) {
            return getTypeArguments((Class<?>) type, toClass, subtypeVarAssigns);
        }
        if (type instanceof ParameterizedType) {
            return getTypeArguments((ParameterizedType) type, toClass, subtypeVarAssigns);
        }
        if (type instanceof GenericArrayType) {
            return getTypeArguments(((GenericArrayType) type).getGenericComponentType(), toClass.isArray() ? toClass.getComponentType() : toClass,
                    subtypeVarAssigns);
        }
        // since wildcard types are not assignable to classes, should this just
        // return null?
        if (type instanceof WildcardType) {
            for (final Type bound : getImplicitUpperBounds((WildcardType) type)) {
                // find the first bound that is assignable to the target class
                if (isAssignable(bound, toClass)) {
                    return getTypeArguments(bound, toClass, subtypeVarAssigns);
                }
            }
            return null;
        }
        if (type instanceof TypeVariable<?>) {
            for (final Type bound : getImplicitBounds((TypeVariable<?>) type)) {
                // find the first bound that is assignable to the target class
                if (isAssignable(bound, toClass)) {
                    return getTypeArguments(bound, toClass, subtypeVarAssigns);
                }
            }
            return null;
        }
        throw new IllegalStateException("found an unhandled type: " + type);
    }

    /**
     * Gets a type variable's assignment without changing the map's iteration order.
     *
     * <p>
     * Sorted maps use their own lookup to preserve the comparator's key equivalence and sorted iteration order.
     * </p>
     *
     * <p>
     * Calling {@link Map#get(Object)} on an access-ordered {@link java.util.LinkedHashMap} can invalidate the iterator
     * used by {@link #typesSatisfyVariables(Map)}. For other maps, search the entries by identity first to avoid inspecting a restricted declaration.
     * Reflection can return distinct but equal instances of the same variable, so fall back to comparing keys with matching
     * hash codes in the caller's order.
     * </p>
     *
     * <p>
     * If entry comparisons are denied and no match is found, try the map's native lookup. This preserves comparator-based lookup
     * through generic wrappers around sorted maps. If native lookup also throws {@link SecurityException}, rethrow the first denied comparison.
     * </p>
     *
     * @param variable The type variable to look up.
     * @param assignments The type variable assignments.
     * @return The assigned type, or {@code null} if the variable is unassigned.
     * @throws SecurityException If access restrictions prevent lookup.
     * @see Map#get(Object)
     * @see Map#entrySet()
     * @see Collections#unmodifiableMap(Map)
     * @see Collections#synchronizedMap(Map)
     * @see Collections#checkedMap(Map, Class, Class)
     * @see SortedMap
     * @see SortedMap#comparator()
     * @see java.util.LinkedHashMap#LinkedHashMap(int, float, boolean)
     * @see TypeVariable#getGenericDeclaration()
     * @see SecurityException
     */
    private static Type getTypeVariableAssignment(final TypeVariable<?> variable, final Map<TypeVariable<?>, Type> assignments) {
        if (assignments instanceof SortedMap<?, ?>) {
            return assignments.get(variable);
        }
        for (final Map.Entry<TypeVariable<?>, Type> entry : assignments.entrySet()) {
            if (entry.getKey() == variable) {
                return entry.getValue();
            }
        }
        final int hash = variable.hashCode();
        SecurityException denied = null;
        for (final Map.Entry<TypeVariable<?>, Type> entry : assignments.entrySet()) {
            final TypeVariable<?> key = entry.getKey();
            if (hash == Objects.hashCode(key)) {
                final boolean matches;
                try {
                    matches = variable.equals(key);
                } catch (final SecurityException ex) {
                    if (denied == null) {
                        denied = ex;
                    }
                    continue;
                }
                if (matches) {
                    return entry.getValue();
                }
            }
        }
        if (denied != null) {
            try {
                return assignments.get(variable);
            } catch (final SecurityException ex) {
                throw denied;
            }
        }
        return null;
    }

    /**
     * Tests whether two parameterizations have conflicting fixed arguments or inherited wildcard bounds.
     *
     * <p>
     * A fixed type argument contains only itself (JLS 4.5.1 and 4.10.2). For example, {@code List<Integer>} is not a subtype
     * of {@code List<Number>}, even though {@code Integer} is a subtype of {@code Number}.
     * </p>
     *
     * <p>
     * A {@link ParameterizedType} that resolves its raw type or actual type arguments lazily can encounter an {@link InternalError}
     * if a type variable was declared by an enclosing method or constructor that has changed since the local class was compiled.
     * In that case, preserve the initial assignability result.
     * </p>
     *
     * @param source The mapped array component or nested wildcard upper bound.
     * @param target The corresponding component or upper bound in the candidate.
     * @param arrayComponent Whether to check for an inherited array argument when comparing array components.
     * @return Whether the arguments rule out subtyping.
     * @see #hasConflictingInheritedArgument(ParameterizedType, Class, ParameterizedType, Class, boolean)
     * @see Class#getEnclosingConstructor()
     * @see Class#getEnclosingMethod()
     * @see ParameterizedType#getActualTypeArguments()
     * @see ParameterizedType#getRawType()
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.10">JLS 5.1.10, Capture Conversion</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jvms/se8/html/jvms-4.html#jvms-4.7.7">JVMS 4.7.7, The EnclosingMethod Attribute</a>
     */
    private static boolean hasConflictingTypeArguments(final ParameterizedType source, final ParameterizedType target, final boolean arrayComponent) {
        if (source == target) {
            return false;
        }
        final Type[] sourceArguments;
        final Type[] targetArguments;
        try {
            final Type declaration = source.getRawType();
            if (!(declaration instanceof Class<?>)) {
                return false;
            }
            final Type targetDeclaration = target.getRawType();
            if (declaration != targetDeclaration) {
                return targetDeclaration instanceof Class<?>
                        && hasConflictingInheritedArgument(source, (Class<?>) declaration, target, (Class<?>) targetDeclaration, arrayComponent);
            }
            sourceArguments = source.getActualTypeArguments();
            targetArguments = target.getActualTypeArguments();
        } catch (final InternalError ex) {
            return false;
        }
        if (sourceArguments.length != targetArguments.length) {
            return false;
        }
        for (int i = 0; i < sourceArguments.length; i++) {
            if (sourceArguments[i] instanceof Class<?> && targetArguments[i] instanceof Class<?> && sourceArguments[i] != targetArguments[i]) {
                return true;
            }
        }
        return false;
    }

    /**
     * Tests whether an inherited type argument conflicts with the corresponding argument in the target type.
     *
     * <p>
     * If {@code S<E>} inherits {@code List<E[]>}, then {@code S<E>[]} cannot be a subtype of {@code List<String>[]}
     * (JLS 4.5.1, 4.10.2 and 4.10.3). A fixed non-array class argument cannot equal {@code E[]}. Inspecting the declaration
     * avoids constructing an array class when {@code E} already has 255 dimensions (JVMS 4.3.2).
     * </p>
     *
     * <p>
     * Resolving the target arguments or the source hierarchy can also expose an unrelated array type in a generic signature
     * (JVMS 4.7.9.1). If reflection cannot create its array class because it exceeds 255 dimensions, preserve the initial
     * assignability result.
     * </p>
     *
     * <p>
     * Suppose {@code S<E>} inherits {@code List<List<? extends E>>} and {@code E} is unbounded. For {@code S<? extends Number>},
     * the capture of {@code ? extends Number} has upper bound {@code Number} (JLS 5.1.10). This does not satisfy the narrower
     * bound in {@code List<? extends List<? extends Integer>>}.
     * For {@code ? super E}, containment reverses the comparison of the lower bounds (JLS 4.5.1).
     * </p>
     *
     * @param source The mapped array component or nested wildcard upper bound.
     * @param sourceClass Its generic declaration.
     * @param target The corresponding component or upper bound in the candidate.
     * @param targetClass Its generic declaration.
     * @param arrayComponent Whether the types being compared are array components.
     * @return Whether the inherited argument rules out subtyping.
     * @see #inheritsTypeArgument(Class, Class, boolean, BiPredicate)
     * @see Array#newInstance(Class, int)
     * @see Class#getGenericInterfaces()
     * @see Class#getGenericSuperclass()
     * @see GenericArrayType#getGenericComponentType()
     * @see ParameterizedType#getActualTypeArguments()
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.3">JLS 4.10.3, Subtyping among Array Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.10">JLS 5.1.10, Capture Conversion</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jvms/se8/html/jvms-4.html#jvms-4.3.2">JVMS 4.3.2, Field Descriptors</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jvms/se8/html/jvms-4.html#jvms-4.7.9.1">JVMS 4.7.9.1, Signatures</a>
     */
    private static boolean hasConflictingInheritedArgument(final ParameterizedType source, final Class<?> sourceClass,
            final ParameterizedType target, final Class<?> targetClass, final boolean arrayComponent) {
        if (!targetClass.isAssignableFrom(sourceClass)) {
            return false;
        }
        final Type sourceArgument = getSingleTypeArgument(source);
        if (arrayComponent && sourceArgument instanceof Class<?>) {
            try {
                final Type targetArgument = getSingleTypeArgument(target);
                return targetArgument instanceof Class<?> && !((Class<?>) targetArgument).isArray()
                        && inheritsTypeArgument(sourceClass, targetClass, false, (parameter, argument) -> argument instanceof GenericArrayType
                                && parameter.equals(((GenericArrayType) argument).getGenericComponentType()));
            } catch (final IllegalArgumentException | UnsupportedOperationException ex) {
                // Some JDKs wrap the array creation failure when resolving a generic signature (JVMS 4.3.2 and 4.7.9.1).
                return false;
            }
        }
        if (!(sourceArgument instanceof WildcardType)) {
            return false;
        }
        final WildcardType actual = (WildcardType) sourceArgument;
        final WildcardType outer = getSingleWildcardArgument(target);
        if (outer == null || outer.getLowerBounds().length != 0) {
            return false;
        }
        final Type[] upperBounds = outer.getUpperBounds();
        if (upperBounds.length != 1 || !(upperBounds[0] instanceof ParameterizedType)) {
            return false;
        }
        final ParameterizedType upper = (ParameterizedType) upperBounds[0];
        final WildcardType required = getSingleWildcardArgument(upper);
        if (required == null) {
            return false;
        }
        final Type[] actualLower = actual.getLowerBounds();
        final Type[] requiredLower = required.getLowerBounds();
        if (actualLower.length != requiredLower.length) {
            return false;
        }
        final boolean lower = actualLower.length != 0;
        final Type[] from = lower ? actualLower : actual.getUpperBounds();
        final Type[] to = lower ? requiredLower : required.getUpperBounds();
        if (from.length != 1 || to.length != 1 || !(from[0] instanceof Class<?>) || !(to[0] instanceof Class<?>)) {
            return false;
        }
        final Class<?> fromClass = (Class<?>) from[0];
        final Class<?> toClass = (Class<?>) to[0];
        final boolean contained = lower ? fromClass.isAssignableFrom(toClass) : toClass.isAssignableFrom(fromClass);
        if (contained) {
            return false;
        }
        final Type nested = upper.getRawType();
        return inheritsTypeArgument(sourceClass, targetClass, true, (parameter, argument) -> {
            if (!(argument instanceof ParameterizedType) || ((ParameterizedType) argument).getRawType() != nested) {
                return false;
            }
            final WildcardType wildcard = getSingleWildcardArgument((ParameterizedType) argument);
            if (wildcard == null) {
                return false;
            }
            final Type[] bounds = lower ? wildcard.getLowerBounds() : wildcard.getUpperBounds();
            return bounds.length == 1 && parameter.equals(bounds[0]);
        });
    }

    /**
     * Tests whether following the owner types of the given type leads back to a type that was already seen. Only a custom {@link ParameterizedType} can do that.
     *
     * @param type The type whose owner chain to check.
     * @return Whether the owner chain of {@code type} is cyclic.
     */
    private static boolean hasCyclicOwnerChain(final ParameterizedType type) {
        final Set<Type> seen = newIdentitySet();
        seen.add(type);
        for (Type owner = type.getOwnerType(); owner instanceof ParameterizedType; owner = ((ParameterizedType) owner).getOwnerType()) {
            if (!seen.add(owner)) {
                return true;
            }
        }
        return false;
    }

    /**
     * Tests whether a class inherits a fixed class argument for a directly declared bound after a swap.
     *
     * <p>
     * Consider a non-generic class that directly extends {@code ArrayList<Object>}. When the selected inheritance path reaches
     * {@code List<Object>} through {@code ArrayList<Object>}, the source map assigns {@code Object} to both {@code ArrayList.E}
     * and {@code List.E} (JLS 4.10.2). A raw source or intermediate type can yield the same two assignments, so check the inheritance
     * path before treating the argument as fixed (JLS 4.8 and 5.1.9).
     * </p>
     *
     * <p>
     * If the class also declares {@code implements List<Object>}, {@link #getClosestParentType(Class, Class)} selects that interface
     * directly, so the map contains only the assignment for {@code List.E}.
     * </p>
     *
     * <p>
     * A missing or incompatible declaring class does not establish that a member is raw. If the remaining inheritance path shows no
     * raw type, use the inherited class argument to reject the mismatch without following the swap again.
     * Propagate an unsupported declaring class version because continuing to a raw superclass can restart the same swap.
     * </p>
     *
     * @param source The candidate type.
     * @param target The raw type of the bound.
     * @param bound The directly declared parameterized bound.
     * @param assignments The source assignments up to and including the target.
     * @param parameter The parameter being checked.
     * @return Whether the two-entry map resolves the target parameter to a class and the check finds no raw type on the inheritance path.
     * @throws UnsupportedClassVersionError If the declaring class has an unsupported class file version.
     * @see Class#getDeclaringClass()
     * @see NoClassDefFoundError
     * @see IncompatibleClassChangeError
     * @see #getTypeArguments(Type, Class)
     * @see #hasRawSupertype(Type, Class, RawSupertypeMode)
     * @see #typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.8">JLS 4.8, Raw Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.9">JLS 5.1.9, Unchecked Conversion</a>
     */
    private static boolean hasFixedSourceArgument(final Type source, final Class<?> target, final ParameterizedType bound,
            final Map<TypeVariable<?>, Type> assignments, final TypeVariable<?> parameter) {
        return source instanceof Class<?> && assignments.size() == 2 && bound.getOwnerType() == null
                && getSingleTypeArgument(bound) instanceof TypeVariable<?> && ArrayUtils.contains(target.getTypeParameters(), parameter)
                && assignments.get(parameter) instanceof Class<?> && !hasRawSupertype(source, target, RawSupertypeMode.FIXED_ARGUMENT);
    }

    /**
     * Tests whether the source or a supertype on the path to {@code toClass} is raw.
     * A missing or incompatible declaring class does not establish that a member is raw.
     * Continue along the inheritance path so that wildcard checks can use the inherited type arguments.
     *
     * @param type The source type, assignable to {@code toClass}.
     * @param toClass The target class or interface.
     * @return Whether the path to the target includes a raw type.
     * @see Class#getDeclaringClass()
     * @see #isAssignable(Type, Type)
     * @see #isRawGenericClass(Type, boolean, boolean)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.8">JLS 4.8, Raw Types</a>
     */
    private static boolean hasRawSupertype(final Type type, final Class<?> toClass) {
        return hasRawSupertype(type, toClass, RawSupertypeMode.NORMAL);
    }

    /**
     * Tests for a raw type on the path to {@code toClass}. Follows superclasses and bounds iteratively so that
     * each step does not retain a stack frame. When checking an inherited member's owner,
     * an unresolved superclass also stops the check because it cannot establish an unchecked conversion.
     * Only the first bound of a type variable can lead to the declaring class of a non-static member
     * since any additional bounds are interfaces (JLS 4.4).
     *
     * @param type The source type, assignable to {@code toClass}.
     * @param toClass The target class or interface.
     * @param mode How to select the next supertype and handle an unresolved declaring class.
     * @return Whether the path contains a raw type or an owner superclass could not be resolved.
     * @see #getOwnerSuperclass(Class)
     * @see #isRawGenericClass(Type, boolean, boolean)
     * @see TypeVariable#getBounds()
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.4">JLS 4.4, Type Variables</a>
     */
    private static boolean hasRawSupertype(Type type, final Class<?> toClass, final RawSupertypeMode mode) {
        final boolean owner = mode == RawSupertypeMode.OWNER;
        Type firstSupertype = null;
        Type secondSupertype = null;
        Type thirdSupertype = null;
        Type fourthSupertype = null;
        Set<Type> seen = null;
        while (true) {
            if (type instanceof Class<?> || type instanceof ParameterizedType) {
                if (isRawGenericClass(type, !owner, mode == RawSupertypeMode.NORMAL)) {
                    return true;
                }
                final Class<?> cls = getRawType(type, null);
                if (cls.isPrimitive() || toClass.equals(cls)) {
                    return false;
                }
                type = owner ? getOwnerSuperclass(cls) : getClosestParentType(cls, toClass);
                if (type == null) {
                    return owner;
                }
            } else {
                final Type[] bounds;
                if (type instanceof TypeVariable<?>) {
                    final TypeVariable<?> variable = (TypeVariable<?>) type;
                    // Normalizing an intersection can resolve a local class's superclass before the guarded owner lookup.
                    bounds = owner ? variable.getBounds() : getImplicitBounds(variable);
                } else if (type instanceof WildcardType) {
                    bounds = getImplicitUpperBounds((WildcardType) type);
                } else {
                    return false;
                }
                // Follow only the first bound assignable to the target.
                type = null;
                for (final Type bound : bounds) {
                    if (isAssignable(bound, toClass)) {
                        type = bound;
                        break;
                    }
                }
                if (type == null) {
                    return false;
                }
            }
            // Avoid allocating a set for short paths. On Java 21+, ArrayList reaches Iterable through List, SequencedCollection and Collection.
            // Treat a cycle in the generic metadata like an unresolved path.
            if (type == firstSupertype || type == secondSupertype || type == thirdSupertype || type == fourthSupertype) {
                return owner;
            }
            if (firstSupertype == null) {
                firstSupertype = type;
            } else if (secondSupertype == null) {
                secondSupertype = type;
            } else if (thirdSupertype == null) {
                thirdSupertype = type;
            } else if (fourthSupertype == null) {
                fourthSupertype = type;
            } else {
                if (seen == null) {
                    seen = newIdentitySet();
                }
                if (!seen.add(type)) {
                    return owner;
                }
            }
        }
    }

    /**
     * Tests whether a wildcard's raw upper bound is the only constraint on its capture.
     * A declared bound can supply a more specific type, as in {@code E extends List<Integer>} with argument
     * {@code ? extends List} (JLS 5.1.10).
     *
     * @param wildcard The wildcard argument of a concrete parameterized type.
     * @param parameter The corresponding type parameter.
     * @return Whether the wildcard has a raw upper bound and the parameter is unbounded.
     * @see Class#getDeclaringClass()
     * @see TypeVariable#getBounds()
     * @see UnsupportedClassVersionError
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.4">JLS 4.4, Type Variables</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.10">JLS 5.1.10, Capture Conversion</a>
     */
    private static boolean hasRawWildcardUpperBound(final WildcardType wildcard, final TypeVariable<?> parameter) {
        final Type upperBound = getSingleUpperBound(wildcard);
        final Type[] bounds;
        try {
            if (!isRawGenericClass(upperBound, true)) {
                return false;
            }
            bounds = parameter.getBounds();
        } catch (final MalformedParameterizedTypeException | TypeNotPresentException | NoClassDefFoundError | IncompatibleClassChangeError
                | UnsupportedClassVersionError ex) {
            // Preserve the assignability result if the declaring class or a declared bound cannot be resolved.
            return false;
        }
        return bounds.length == 1 && bounds[0] == Object.class;
    }

    /**
     * Tests the original arguments of a direct map against a repeated variable bound after a reciprocal swap.
     *
     * <p>
     * For {@code Q extends Map<F, F>}, swapping {@code F} with {@code Map.V} requires {@code Map<V, V>} (JLS 4.5).
     * A candidate {@code Map<V, K>} retains its independent value argument {@code K}, so it fails that bound (JLS 4.5.1).
     * Compare the original arguments before collecting assignments can replace the value through the key assignment.
     * If an optional assignment lookup or equality comparison is denied, defer to the existing argument comparison.
     * </p>
     *
     * @param source The candidate type.
     * @param bound The directly declared bound whose raw type is {@link Map}.
     * @param assignments The caller's type variable assignments.
     * @return Whether an ownerless direct map supplies a different class or variable argument for the repeated bound.
     * @see ParameterizedType#getActualTypeArguments()
     * @see TypeVariable#getGenericDeclaration()
     * @see SecurityException
     * @see #getTypeVariableAssignment(TypeVariable, Map)
     * @see #typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     */
    private static boolean hasIncompatibleDirectMapArguments(final Type source, final ParameterizedType bound,
            final Map<TypeVariable<?>, Type> assignments) {
        if (!(source instanceof ParameterizedType) || assignments == null) {
            return false;
        }
        final ParameterizedType parameterized = (ParameterizedType) source;
        if (parameterized.getRawType() != Map.class || parameterized.getOwnerType() != null || bound.getOwnerType() != null) {
            return false;
        }
        final Type[] bounds = bound.getActualTypeArguments();
        if (bounds.length != 2 || !(bounds[0] instanceof TypeVariable<?>) || !(bounds[1] instanceof TypeVariable<?>)) {
            return false;
        }
        final Type replacement;
        try {
            replacement = getTypeVariableAssignment((TypeVariable<?>) bounds[0], assignments);
            if (!(replacement instanceof TypeVariable<?>) || !Map.class.getTypeParameters()[1].equals(replacement)
                    || !Objects.equals(getTypeVariableAssignment((TypeVariable<?>) replacement, assignments), bounds[0])
                    || !Objects.equals(bounds[0], bounds[1])) {
                return false;
            }
        } catch (final SecurityException ex) {
            // Preserve the existing validation when the optional mismatch check is denied.
            return false;
        }
        final Type[] arguments = parameterized.getActualTypeArguments();
        if (arguments.length != 2 || !(arguments[0] instanceof Class<?> || arguments[0] instanceof TypeVariable<?>)
                || !(arguments[1] instanceof Class<?> || arguments[1] instanceof TypeVariable<?>)) {
            return false;
        }
        return !Objects.equals(replacement, arguments[0]) || !Objects.equals(replacement, arguments[1]);
    }

    /**
     * Tests whether a lower bound conflicts with the candidate argument under the wildcard containment rules.
     * For {@code ? super S} to contain {@code T} or {@code ? super T}, {@code S} must be a subtype of {@code T} (JLS 4.5.1).
     * For a direct {@code ? super S[]} bound, compare the mapped component with the candidate array's component
     * for conflicting fixed arguments or inherited wildcard bounds (JLS 4.10.2 and 4.10.3).
     * If {@code S} maps to a variable {@code U}, an unchanged candidate {@code S[]} still requires {@code U} to be a subtype of {@code S}.
     * Check the declared variable bounds without substituting the candidate's component (JLS 4.5 and 4.10.3).
     * For a direct {@code ? super G<? extends S>} bound, compare corresponding wildcard upper bounds (JLS 4.5.1).
     * Checking a raw type against a parameterization of the same declaration does not require resolving that parameterization's arguments.
     *
     * @param argument The fixed argument or a wildcard argument of the candidate.
     * @param bound The corresponding wildcard in the declared bound.
     * @param directAssignments The type variable assignments for a direct argument, or {@code null} otherwise.
     * @return Whether the checked lower bound conflicts with the candidate argument.
     * @see Class#getTypeParameters()
     * @see GenericArrayType#getGenericComponentType()
     * @see ParameterizedType#getRawType()
     * @see ParameterizedType#getActualTypeArguments()
     * @see TypeVariable#getBounds()
     * @see #isAssignable(Type, Type)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.8">JLS 4.8, Raw Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.3">JLS 4.10.3, Subtyping among Array Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.9">JLS 5.1.9, Unchecked Conversion</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.10">JLS 5.1.10, Capture Conversion</a>
     */
    private static boolean hasIncompatibleLowerBound(final Type argument, final WildcardType bound, final Map<TypeVariable<?>, Type> directAssignments) {
        final Type[] lowerBounds = bound.getLowerBounds();
        if (lowerBounds.length != 1) {
            return false;
        }
        final Type lower = lowerBounds[0];
        final boolean array = directAssignments != null && lower instanceof GenericArrayType;
        final boolean nested = directAssignments != null && lower instanceof ParameterizedType;
        if (!(lower instanceof Class<?>) && !array && !nested) {
            return false;
        }
        final Type target;
        if (argument instanceof WildcardType) {
            final Type[] argumentBounds = ((WildcardType) argument).getLowerBounds();
            if (argumentBounds.length != 1) {
                return false;
            }
            target = argumentBounds[0];
        } else {
            target = argument;
        }
        if (nested) {
            return target instanceof ParameterizedType
                    && hasIncompatibleNestedLowerBound((ParameterizedType) lower, (ParameterizedType) target, directAssignments);
        }
        if (array) {
            if (!(target instanceof GenericArrayType)) {
                return false;
            }
            try {
                final Type variable = getArrayComponentType(lower);
                final Type source = variable instanceof TypeVariable<?> ? getTypeVariableAssignment((TypeVariable<?>) variable, directAssignments) : null;
                if (source instanceof TypeVariable<?>) {
                    try {
                        // Compare the replacement against the candidate's unchanged variable (JLS 4.5 and 4.10.3).
                        return Objects.equals(variable, getArrayComponentType(target)) && !isAssignable(source, variable);
                    } catch (final IllegalArgumentException | UnsupportedOperationException | InternalError ex) {
                        // Preserve the initial result when the variable-bound metadata cannot be resolved.
                        return false;
                    }
                }
                if (!(source instanceof Class<?> || source instanceof ParameterizedType)) {
                    return false;
                }
                final Type component = getArrayComponentType(target);
                if (!(component instanceof ParameterizedType)) {
                    return false;
                }
                final ParameterizedType targetComponent = (ParameterizedType) component;
                if (source instanceof ParameterizedType) {
                    return hasConflictingTypeArguments((ParameterizedType) source, targetComponent, true);
                }
                return targetComponent.getRawType() == source && ((Class<?>) source).getTypeParameters().length > 0;
            } catch (final MalformedParameterizedTypeException | TypeNotPresentException | SecurityException | LinkageError ex) {
                // Preserve the assignability result if the array component cannot be resolved.
                return false;
            }
        }
        return target instanceof ParameterizedType && getRawType((ParameterizedType) target).getTypeParameters().length > 0
                && ((Class<?>) lower).getTypeParameters().length > 0;
    }

    /**
     * Tests whether a fixed argument requires unchecked conversion after substituting a wildcard bound.
     * Substitute the variable once (JLS 4.5). The argument must be a subtype of the upper bound or a supertype of the lower bound (JLS 4.5.1).
     *
     * @param argument The candidate type argument.
     * @param bound The corresponding declared wildcard.
     * @param typeVarAssigns The type variable assignments.
     * @return Whether a raw owner would need unchecked conversion.
     * @see #getTypeVariableAssignment(TypeVariable, Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     */
    private static boolean hasUncheckedMappedOwner(final Type argument, final WildcardType bound, final Map<TypeVariable<?>, Type> typeVarAssigns) {
        if (!(argument instanceof Class<?> || argument instanceof ParameterizedType)) {
            return false;
        }
        for (final Type upper : bound.getUpperBounds()) {
            if (upper instanceof TypeVariable<?>
                    && hasUncheckedOwnerConversion(argument, getTypeVariableAssignment((TypeVariable<?>) upper, typeVarAssigns))) {
                return true;
            }
        }
        if (argument instanceof ParameterizedType) {
            for (final Type lower : bound.getLowerBounds()) {
                if (lower instanceof TypeVariable<?>
                        && hasUncheckedOwnerConversion(getTypeVariableAssignment((TypeVariable<?>) lower, typeVarAssigns), argument)) {
                    return true;
                }
            }
        }
        return false;
    }

    /**
     * Tests whether a mapped upper bound in {@code G<? extends T>} conflicts with the corresponding candidate wildcard.
     * For {@code List<? extends T>} to be a subtype of {@code List<? extends List<String>>}, {@code T} must be a subtype of {@code List<String>}.
     * Both raw {@code List} and {@code List<Integer>} fail this requirement (JLS 4.5.1, 4.10.2 and 5.1.9).
     * If {@code T} maps to a variable {@code U}, an unchanged candidate {@code List<? extends T>} requires {@code U} to be a subtype of {@code T}.
     * Reusing the reflected lower-bound object does not substitute the candidate's original variable (JLS 4.5 and 4.5.1).
     *
     * @param lower The declared lower bound.
     * @param target The candidate argument or its lower bound.
     * @param assignments The type variable assignments.
     * @return Whether an unbounded type parameter has incompatible wildcard upper bounds.
     * @see #getTypeVariableAssignment(TypeVariable, Map)
     * @see #hasConflictingTypeArguments(ParameterizedType, ParameterizedType, boolean)
     * @see SortedMap#get(Object)
     * @see TypeVariable#getBounds()
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.9">JLS 5.1.9, Unchecked Conversion</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.10">JLS 5.1.10, Capture Conversion</a>
     */
    private static boolean hasIncompatibleNestedLowerBound(final ParameterizedType lower, final ParameterizedType target,
            final Map<TypeVariable<?>, Type> assignments) {
        try {
            final Type[] bounds = lower.getActualTypeArguments();
            Type[] arguments = null;
            TypeVariable<?>[] parameters = null;
            for (int i = 0; i < bounds.length; i++) {
                if (!(bounds[i] instanceof WildcardType)) {
                    continue;
                }
                final Type variable = getSingleUpperBound((WildcardType) bounds[i]);
                final Type source = variable instanceof TypeVariable<?> ? getTypeVariableAssignment((TypeVariable<?>) variable, assignments) : null;
                if (source instanceof TypeVariable<?>) {
                    if (hasIncompatibleNestedVariableUpperBound(source, variable, lower, target, i, bounds.length)) {
                        return true;
                    }
                    continue;
                }
                if (lower == target || !(source instanceof Class<?> || source instanceof ParameterizedType)) {
                    continue;
                }
                if (arguments == null) {
                    // Only the same declaration guarantees that the arguments correspond by position (JLS 4.10.2).
                    final Type declaration = lower.getRawType();
                    if (!(declaration instanceof Class<?>) || declaration != target.getRawType()) {
                        return false;
                    }
                    arguments = target.getActualTypeArguments();
                    parameters = ((Class<?>) declaration).getTypeParameters();
                    if (arguments.length != bounds.length || parameters.length != bounds.length) {
                        return false;
                    }
                }
                if (arguments[i] instanceof WildcardType && hasIncompatibleNestedUpperBound(source, (WildcardType) arguments[i], parameters[i])) {
                    return true;
                }
            }
        } catch (final ClassCastException | IllegalArgumentException | UnsupportedOperationException ex) {
            if (lower != target) {
                throw ex;
            }
            // Preserve the identical-type result if its newly inspected metadata or variable lookup cannot be resolved.
            return false;
        } catch (final MalformedParameterizedTypeException | TypeNotPresentException | SecurityException | LinkageError | InternalError ex) {
            // Preserve the initial assignability result if the nested type cannot be resolved.
            return false;
        }
        return false;
    }

    /**
     * Tests one pair of nested wildcard upper bounds.
     *
     * <p>
     * For {@code List<? extends T>} to be a subtype of {@code List<? extends S>}, the mapped type {@code T} must be a subtype
     * of {@code S}, including when {@code T} inherits a wildcard argument (JLS 4.5.1 and 4.10.2). A declared bound can further
     * constrain the capture of the source wildcard (JLS 5.1.10), so only an unbounded parameter lets us decide from the mapped upper bound alone.
     * </p>
     *
     * @param source The class or parameterized type mapped to the source wildcard's upper bound.
     * @param target The corresponding wildcard in the candidate.
     * @param parameter The type parameter of the nested declaration.
     * @return Whether the upper bounds require unchecked conversion or have conflicting class arguments or inherited wildcard bounds.
     * @see #hasConflictingTypeArguments(ParameterizedType, ParameterizedType, boolean)
     * @see TypeVariable#getBounds()
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.10">JLS 5.1.10, Capture Conversion</a>
     */
    private static boolean hasIncompatibleNestedUpperBound(final Type source, final WildcardType target, final TypeVariable<?> parameter) {
        try {
            final Type upper = getSingleUpperBound(target);
            if (!(upper instanceof ParameterizedType)) {
                return false;
            }
            final ParameterizedType required = (ParameterizedType) upper;
            final boolean incompatible = source instanceof ParameterizedType
                    ? hasConflictingTypeArguments((ParameterizedType) source, required, false)
                    : required.getRawType() == source && ((Class<?>) source).getTypeParameters().length > 0;
            if (!incompatible) {
                return false;
            }
            final Type[] bounds = parameter.getBounds();
            return bounds.length == 1 && bounds[0] == Object.class;
        } catch (final MalformedParameterizedTypeException | TypeNotPresentException | SecurityException | LinkageError | InternalError ex) {
            // An unresolved bound does not prevent checking the remaining arguments.
            return false;
        }
    }

    /**
     * Tests whether a mapped variable conflicts with the candidate's unchanged variable at a nested wildcard position.
     *
     * <p>
     * Substituting {@code T = U} in {@code G<? extends T>} does not replace {@code T} in the candidate (JLS 4.5).
     * For an unbounded parameter of {@code G}, the candidate's {@code ? extends T} contains {@code ? extends U}
     * only if {@code U} is a subtype of {@code T} (JLS 4.5.1 and 4.10.2). Bounded parameters can further constrain capture (JLS 5.1.10).
     * </p>
     *
     * @param source The mapped type variable.
     * @param variable The original variable in the declared wildcard upper bound.
     * @param lower The declared nested lower bound.
     * @param target The candidate's corresponding nested type.
     * @param position The argument position to check.
     * @param count The number of arguments in the declared nested type.
     * @return Whether the corresponding unchanged wildcard has incompatible declared variable bounds.
     * @see TypeVariable#getBounds()
     * @see #isAssignable(Type, Type)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.10">JLS 5.1.10, Capture Conversion</a>
     */
    private static boolean hasIncompatibleNestedVariableUpperBound(final Type source, final Type variable, final ParameterizedType lower,
            final ParameterizedType target, final int position, final int count) {
        try {
            final Type declaration = lower.getRawType();
            if (!(declaration instanceof Class<?>) || declaration != target.getRawType()) {
                return false;
            }
            final Type[] arguments = target.getActualTypeArguments();
            final TypeVariable<?>[] parameters = ((Class<?>) declaration).getTypeParameters();
            if (arguments.length != count || parameters.length != count || !(arguments[position] instanceof WildcardType)
                    || !Objects.equals(variable, getSingleUpperBound((WildcardType) arguments[position]))) {
                return false;
            }
            final Type[] bounds = parameters[position].getBounds();
            // Compare declared variable bounds without substituting the candidate (JLS 4.5 and 4.10.2).
            return bounds.length == 1 && bounds[0] == Object.class && !isAssignable(source, variable);
        } catch (final IllegalArgumentException | UnsupportedOperationException | MalformedParameterizedTypeException | TypeNotPresentException
                | SecurityException | LinkageError | InternalError ex) {
            // An unresolved variable comparison must not prevent checking the remaining arguments.
            return false;
        }
    }

    /**
     * Tests whether a raw member would need unchecked conversion to the same member of a parameterized owner.
     * A member class with no type parameters can still have a parameterized owner, as in {@code Outer<String>.Inner} (JLS 4.5 and 4.8).
     *
     * <p>
     * Preserve the assignability result if access to the declaring class or a lazily resolved owner is denied.
     * The same applies if incompatible binaries create a circular superclass chain when loading the owner (JLS 13.4.4 and JVMS 5.3.5).
     * Making the owner's superclass {@code final} can also prevent the owner from loading, with {@link VerifyError} (Java SE 8)
     * or {@link IncompatibleClassChangeError} (Java SE 21).
     * </p>
     *
     * @param source The proposed subtype in a wildcard containment check.
     * @param target The required supertype in the same check.
     * @return Whether a declaring class is raw in the source and parameterized in the target, or {@code false} if the owner cannot be resolved.
     * @see Class#getDeclaringClass()
     * @see ParameterizedType#getOwnerType()
     * @see ClassCircularityError
     * @see SecurityException
     * @see VerifyError
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.2">JLS 4.5.2, Members and Constructors of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.8">JLS 4.8, Raw Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.9">JLS 5.1.9, Unchecked Conversion</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-13.html#jls-13.4.2">JLS 13.4.2, final Classes (Java SE 8)</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se21/html/jls-13.html#jls-13.4.2.3">JLS 13.4.2.3, final Classes (Java SE 21)</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-13.html#jls-13.4.4">JLS 13.4.4, Superclasses and Superinterfaces</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jvms/se8/html/jvms-5.html#jvms-5.3.5">JVMS 5.3.5, Deriving a Class from a Class File</a>
     */
    private static boolean hasUncheckedOwnerConversion(Type source, Type target) {
        try {
            while (target instanceof ParameterizedType && source != target) {
                final ParameterizedType parameterized = (ParameterizedType) target;
                final Class<?> member = getRawType(parameterized);
                final Type sourceClass = source instanceof ParameterizedType ? ((ParameterizedType) source).getRawType() : source;
                if (sourceClass != member || Modifier.isStatic(member.getModifiers())) {
                    return false;
                }
                final Class<?> declaring = member.getDeclaringClass();
                if (declaring == null) {
                    return false;
                }
                target = getParameterizedDeclaringType(parameterized.getOwnerType(), declaring);
                if (target == null) {
                    return false;
                }
                source = source == member ? declaring : ((ParameterizedType) source).getOwnerType();
                if (source == declaring && declaring.getTypeParameters().length > 0) {
                    return true;
                }
            }
        } catch (final MalformedParameterizedTypeException | TypeNotPresentException | SecurityException | NoClassDefFoundError
                | IncompatibleClassChangeError | ClassFormatError | ClassCircularityError | VerifyError ex) {
            // Preserve the assignability result if the owner cannot be resolved.
            return false;
        }
        return false;
    }

    /**
     * Tests whether a type argument violates wildcard containment after the initial assignability check.
     *
     * @param type The candidate parameterized type already checked for assignability to the bound.
     * @param bound The declared bound or the corresponding nested upper bound.
     * @param outerWildcard Whether the candidate is the upper bound of an outer wildcard.
     * @param nested Whether the candidate is an argument within an enclosing wildcard's upper bound.
     * @param typeVarAssigns The type variable assignments.
     * @return Whether an argument conflicts with the bound.
     * @see WildcardType#getLowerBounds()
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.9">JLS 5.1.9, Unchecked Conversion</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.10">JLS 5.1.10, Capture Conversion</a>
     */
    private static boolean hasIncompatibleTypeArgument(final ParameterizedType type, final ParameterizedType bound, final boolean outerWildcard,
            final boolean nested, final Map<TypeVariable<?>, Type> typeVarAssigns) {
        final Type[] bounds = bound.getActualTypeArguments();
        Type[] arguments = null;
        Class<?> directClass = null;
        TypeVariable<?>[] directParameters = null;
        for (int i = 0; i < bounds.length; i++) {
            if (!(bounds[i] instanceof WildcardType)) {
                continue;
            }
            if (arguments == null) {
                // Resolve the arguments once, in the order of the bound's type parameters (JLS 4.10.2).
                final Class<?> boundClass = getRawType(bound);
                if (boundClass.equals(type.getRawType())) {
                    directClass = boundClass;
                    arguments = type.getActualTypeArguments();
                } else {
                    final Map<TypeVariable<?>, Type> inherited = getTypeArguments(type, boundClass);
                    arguments = Arrays.stream(boundClass.getTypeParameters()).map(inherited::get).toArray(Type[]::new);
                }
            }
            final Type argument = arguments[i];
            if (argument == bounds[i]) {
                // An identical nested lower bound can still contain the candidate's original variable after substitution (JLS 4.5).
                if (!nested && !outerWildcard && directClass != null) {
                    try {
                        final Type[] lower = ((WildcardType) argument).getLowerBounds();
                        if (lower.length == 1 && lower[0] instanceof ParameterizedType
                                && hasIncompatibleNestedLowerBound((ParameterizedType) lower[0], (ParameterizedType) lower[0], typeVarAssigns)) {
                            return true;
                        }
                    } catch (final ClassCastException | IllegalArgumentException | UnsupportedOperationException | MalformedParameterizedTypeException
                            | TypeNotPresentException | SecurityException | LinkageError | InternalError ex) {
                        // Preserve the initial result if the newly inspected lower bound cannot be resolved.
                    }
                }
                continue;
            }
            final WildcardType wildcard = (WildcardType) bounds[i];
            // Only compare direct arguments here. A raw supertype can erase the inherited element type (JLS 4.8).
            if (!nested && directClass != null && hasUncheckedMappedOwner(argument, wildcard, typeVarAssigns)) {
                return true;
            }
            // Capture is not recursive. Inherited arguments can have different declared bounds (JLS 4.10.2 and 5.1.10).
            final boolean innerWildcard = !outerWildcard && directClass != null && argument instanceof WildcardType;
            final boolean directArgument = !nested && !outerWildcard && directClass != null;
            if ((argument instanceof ParameterizedType || innerWildcard || directArgument && argument instanceof GenericArrayType)
                    && hasIncompatibleLowerBound(argument, wildcard, directArgument ? typeVarAssigns : null)) {
                return true;
            }
            // Follow the explicit upper bound only while the enclosing type can still be narrowed (JLS 4.5.1 and 5.1.10).
            if (outerWildcard && (argument instanceof WildcardType || argument instanceof ParameterizedType)) {
                final Type upper = getSingleUpperBound(wildcard);
                if (upper instanceof ParameterizedType && hasIncompatibleTypeArgument(argument, (ParameterizedType) upper, true, typeVarAssigns)) {
                    return true;
                }
                continue;
            }
            if (!(argument instanceof Class<?>) && !innerWildcard) {
                continue;
            }
            for (final Type upper : wildcard.getUpperBounds()) {
                // Inspect the argument only when the upper bound requires type arguments (JLS 5.1.9).
                if (!(upper instanceof ParameterizedType) || ((ParameterizedType) upper).getActualTypeArguments().length == 0) {
                    continue;
                }
                if (innerWildcard) {
                    if (directParameters == null) {
                        directParameters = directClass.getTypeParameters();
                    }
                    if (hasRawWildcardUpperBound((WildcardType) argument, directParameters[i])) {
                        return true;
                    }
                } else if (nested ? isRawNestedTypeArgument(argument) : isRawGenericClass(argument, outerWildcard)) {
                    return true;
                }
            }
        }
        return false;
    }

    /**
     * Tests for incompatible arguments in a parameterized type or in the upper bound of an outer wildcard.
     * For a wildcard or a nested argument, checks only arguments of the same generic declaration as the bound.
     * Capture combines the two bounds without changing fixed type arguments (JLS 5.1.10).
     *
     * @param type The candidate type already checked for assignability to the bound.
     * @param bound The declared bound or the corresponding nested upper bound.
     * @param nested Whether the candidate is an argument within an enclosing wildcard's upper bound.
     * @param typeVarAssigns The type variable assignments.
     * @return Whether a type argument conflicts with the bound.
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.10">JLS 5.1.10, Capture Conversion</a>
     */
    private static boolean hasIncompatibleTypeArgument(final Type type, final ParameterizedType bound, final boolean nested,
            final Map<TypeVariable<?>, Type> typeVarAssigns) {
        final boolean outerWildcard = type instanceof WildcardType;
        final Type upper = outerWildcard ? getSingleUpperBound((WildcardType) type) : type;
        if (!(upper instanceof ParameterizedType)) {
            return false;
        }
        final ParameterizedType candidate = (ParameterizedType) upper;
        // Only the same declaration guarantees that the arguments correspond by position (JLS 4.10.2).
        if ((outerWildcard || nested) && !getRawType(bound).equals(candidate.getRawType())) {
            return false;
        }
        return hasIncompatibleTypeArgument(candidate, bound, outerWildcard, nested, typeVarAssigns);
    }

    /**
     * Tests whether the source inherits a single argument such as {@code E[]} or {@code H<? extends E>}.
     *
     * <p>
     * Exactly one supertype must introduce the matching argument. Each other supertype must pass its parameter on unchanged
     * (JLS 4.10.2). This avoids substituting unrelated arguments, which could require constructing an array class.
     * </p>
     *
     * @param source The source declaration to start from.
     * @param target The supertype whose argument to check.
     * @param requireUnbounded Whether the parameter must be unbounded up to the point where the matching argument is introduced.
     * @param matches Tests the current type parameter and the argument supplied to its immediate supertype.
     * @return Whether the source inherits the matching argument for the target's type parameter.
     * @see #getClosestParentType(Class, Class)
     * @see TypeVariable#getBounds()
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.10">JLS 5.1.10, Capture Conversion</a>
     */
    private static boolean inheritsTypeArgument(Class<?> source, final Class<?> target, final boolean requireUnbounded,
            final BiPredicate<TypeVariable<?>, Type> matches) {
        boolean found = false;
        while (source != target) {
            final Type parent = getClosestParentType(source, target);
            if (!(parent instanceof ParameterizedType)) {
                return false;
            }
            final ParameterizedType parentType = (ParameterizedType) parent;
            final Class<?> parentClass = getRawType(parentType);
            if (parentClass == source || !parentClass.isAssignableFrom(source)) {
                return false;
            }
            final TypeVariable<?>[] parameters = source.getTypeParameters();
            final Type[] arguments = parentType.getActualTypeArguments();
            if (parameters.length != 1 || arguments.length != 1) {
                return false;
            }
            if (!found && requireUnbounded) {
                // A declared bound can narrow the capture beyond the wildcard's explicit upper bound (JLS 5.1.10).
                final Type[] bounds = parameters[0].getBounds();
                if (bounds.length != 1 || bounds[0] != Object.class) {
                    return false;
                }
            }
            if (!parameters[0].equals(arguments[0])) {
                if (found || !matches.test(parameters[0], arguments[0])) {
                    return false;
                }
                found = true;
            }
            source = parentClass;
        }
        return found;
    }

    /**
     * Tests whether the specified type denotes an array type.
     *
     * @param type The type to be checked.
     * @return {@code true} if {@code type} is an array class or a {@link GenericArrayType}.
     */
    public static boolean isArrayType(final Type type) {
        return type instanceof GenericArrayType || type instanceof Class<?> && ((Class<?>) type).isArray();
    }

    /**
     * Tests if the subject type may be implicitly cast to the target class following the Java generics rules.
     *
     * @param type    The subject type to be assigned to the target type.
     * @param toClass The target class.
     * @return {@code true} if {@code type} is assignable to {@code toClass}.
     */
    private static boolean isAssignable(final Type type, final Class<?> toClass) {
        if (type == null) {
            // consistency with ClassUtils.isAssignable() behavior
            return toClass == null || !toClass.isPrimitive();
        }
        // only a null type can be assigned to null type which
        // would have cause the previous to return true
        if (toClass == null) {
            return false;
        }
        // all types are assignable to themselves
        if (toClass.equals(type)) {
            return true;
        }
        if (type instanceof Class<?>) {
            // just comparing two classes
            return ClassUtils.isAssignable((Class<?>) type, toClass);
        }
        if (type instanceof ParameterizedType) {
            // only have to compare the raw type to the class
            return isAssignable(getRawType((ParameterizedType) type), toClass);
        }
        // *
        if (type instanceof TypeVariable<?>) {
            // if any of the bounds are assignable to the class, then the
            // type is assignable to the class.
            for (final Type bound : ((TypeVariable<?>) type).getBounds()) {
                if (isAssignable(bound, toClass)) {
                    return true;
                }
            }
            return false;
        }
        if (type instanceof GenericArrayType) {
            if (toClass.isArray()) {
                return isAssignableArrayComponent(((GenericArrayType) type).getGenericComponentType(), toClass.getComponentType(), null, true);
            }
            // These are the only non-array supertypes of an array (JLS 4.10.3 and 10.8).
            return toClass.equals(Object.class) || toClass.equals(Cloneable.class) || toClass.equals(Serializable.class);
        }
        // wildcard types are not assignable to a class (though one would think
        // "? super Object" would be assignable to Object)
        if (type instanceof WildcardType) {
            return false;
        }
        throw new IllegalStateException("found an unhandled type: " + type);
    }

    /**
     * Tests if the subject type may be implicitly cast to the target generic array type following the Java generics rules.
     *
     * @param type               The subject type to be assigned to the target type.
     * @param toGenericArrayType The target generic array type.
     * @param typeVarAssigns     A map with type variables.
     * @param allowUnchecked    Whether unchecked conversions are allowed.
     * @return {@code true} if {@code type} is assignable to {@code toGenericArrayType}.
     */
    private static boolean isAssignable(final Type type, final GenericArrayType toGenericArrayType, final Map<TypeVariable<?>, Type> typeVarAssigns,
            final boolean allowUnchecked) {
        if (type == null) {
            return true;
        }
        // only a null type can be assigned to null type which
        // would have cause the previous to return true
        if (toGenericArrayType == null) {
            return false;
        }
        // all types are assignable to themselves
        if (toGenericArrayType.equals(type)) {
            return true;
        }
        final Type toComponentType = toGenericArrayType.getGenericComponentType();
        if (type instanceof Class<?>) {
            final Class<?> cls = (Class<?>) type;
            return cls.isArray() && isAssignableArrayComponent(cls.getComponentType(), toComponentType, typeVarAssigns, allowUnchecked);
        }
        if (type instanceof GenericArrayType) {
            return isAssignableArrayComponent(((GenericArrayType) type).getGenericComponentType(), toComponentType, typeVarAssigns, allowUnchecked);
        }
        if (type instanceof WildcardType) {
            // so long as one of the upper bounds is assignable, it's good
            for (final Type bound : getImplicitUpperBounds((WildcardType) type)) {
                if (isAssignable(bound, toGenericArrayType, typeVarAssigns, allowUnchecked)) {
                    return true;
                }
            }
            return false;
        }
        if (type instanceof TypeVariable<?>) {
            // probably should remove the following logic and just return false.
            // type variables cannot specify arrays as bounds.
            for (final Type bound : getImplicitBounds((TypeVariable<?>) type)) {
                if (isAssignable(bound, toGenericArrayType, typeVarAssigns, allowUnchecked)) {
                    return true;
                }
            }
            return false;
        }
        if (type instanceof ParameterizedType) {
            // the raw type of a parameterized type is never an array or
            // generic array, otherwise the declaration would look like this:
            // Collection[]< ? extends String > collection;
            return false;
        }
        throw new IllegalStateException("found an unhandled type: " + type);
    }

    /**
     * Tests if the subject type may be implicitly cast to the target parameterized type following the Java generics rules.
     *
     * <p>
     * If {@code FirstList<X, Y>} extends {@code ArrayList<X>}, then {@code FirstList<String, Integer>} inherits
     * {@code List<String>} (JLS 4.10.2). Checking a {@code List} bound requires comparing the inherited element type
     * (JLS 4.5.1). A separate swap involving {@code X} can be skipped because {@code List} does not declare {@code X}.
     * </p>
     *
     * <p>
     * For a directly declared bound {@code P extends List<F>}, assigning {@code H} to {@code F} while swapping {@code H} and {@code G}
     * gives {@code P} the bound {@code List<H>} (JLS 4.5). When the same instance of {@code H} recurs after two assignments, compare
     * the candidate's original argument with {@code H} using type equality. A raw {@code ArrayList} leaves the element type
     * unspecified, so unchecked conversion applies (JLS 4.8 and 5.1.9). When the selected inheritance path from a non-generic class
     * reaches {@code List<Object>} through its direct superclass {@code ArrayList<Object>}, the check rejects the class because
     * {@code Object} and {@code H} are distinct type arguments (JLS 4.5.1 and 4.10.2).
     * </p>
     *
     * <p>
     * Only the initial comparison with a directly declared parameterized bound uses this rule. For {@code P extends T}, substituting
     * {@code List<F>} for {@code T} already supplies the entire bound (JLS 4.5). A lower-bounded wildcard also reverses the direction
     * of the comparison, so the target can be the candidate's argument (JLS 4.5.1).
     * </p>
     *
     * <p>
     * Strict wildcard comparisons with variable assignments propagate declaring-class lookup failures. Continuing through
     * the inherited arguments can otherwise repeatedly follow a cyclic assignment unrelated to the wildcard constraint.
     * A generic parent must erase to a proper supertype of the source class before the comparison can follow it.
     * </p>
     *
     * @param type                The subject type to be assigned to the target type.
     * @param toParameterizedType The target parameterized type.
     * @param typeVarAssigns      A map with type variables.
     * @param mode                The assignment rules for this comparison.
     * @return {@code true} if {@code type} is assignable to {@code toParameterizedType}.
     * @see Class#getDeclaringClass()
     * @see Class#getGenericSuperclass()
     * @see Class#getSuperclass()
     * @see ParameterizedType#getOwnerType()
     * @see #getTypeArguments(ParameterizedType, Class, Map)
     * @see #getSourceArgumentForSwap(ParameterizedType, Class, Map, TypeVariable)
     * @see #hasFixedSourceArgument(Type, Class, ParameterizedType, Map, TypeVariable)
     * @see #isRawGenericClass(Type, boolean, boolean)
     * @see #isRawSourceArgument(Type, Class, ParameterizedType, Map, TypeVariable)
     * @see #isReciprocalAssignment(TypeVariable, TypeVariable)
     * @see #typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     */
    private static boolean isAssignable(final Type type, final ParameterizedType toParameterizedType, final Map<TypeVariable<?>, Type> typeVarAssigns,
            final AssignmentMode mode) {
        if (type == null) {
            return true;
        }
        // only a null type can be assigned to null type which
        // would have cause the previous to return true
        if (toParameterizedType == null) {
            return false;
        }
        // cannot cast an array type to a parameterized type.
        if (type instanceof GenericArrayType) {
            return false;
        }
        // all types are assignable to themselves
        if (toParameterizedType.equals(type)) {
            return true;
        }
        // get the target type's raw type
        final Class<?> toClass = getRawType(toParameterizedType);
        if (mode == AssignmentMode.DIRECT_BOUND && toClass == Map.class
                && hasIncompatibleDirectMapArguments(type, toParameterizedType, typeVarAssigns)) {
            return false;
        }
        if (mode == AssignmentMode.STRICT) {
            // Type argument bounds require subtyping, so a raw supertype cannot supply missing type arguments.
            if (type instanceof TypeVariable<?>) {
                for (final Type bound : getImplicitBounds((TypeVariable<?>) type)) {
                    if (isAssignable(bound, toParameterizedType, typeVarAssigns, AssignmentMode.STRICT)) {
                        return true;
                    }
                }
                return false;
            }
            if (type instanceof Class<?>) {
                final Class<?> fromClass = (Class<?>) type;
                final boolean allowUnresolvedOwner = typeVarAssigns == null;
                if (isRawGenericClass(fromClass, allowUnresolvedOwner, allowUnresolvedOwner) || !isAssignable(fromClass, toClass)) {
                    return false;
                }
                if (toClass.equals(fromClass)) {
                    return true;
                }
                final Type parent = getClosestParentType(fromClass, toClass);
                if (parent == null) {
                    // An interface can widen to Object without having a reflective superclass.
                    return true;
                }
                final Class<?> parentClass = getRawType(parent, null);
                // A cyclic or inconsistent generic signature cannot establish a proper supertype.
                return parentClass != fromClass && isAssignable(fromClass, parentClass)
                        && isAssignable(parent, toParameterizedType, typeVarAssigns, AssignmentMode.STRICT);
            }
            if (type instanceof ParameterizedType) {
                final ParameterizedType fromType = (ParameterizedType) type;
                final Class<?> fromClass = getRawType(fromType);
                if (!toClass.equals(fromClass)) {
                    if (!isAssignable(fromClass, toClass)) {
                        return false;
                    }
                    final Map<TypeVariable<?>, Type> fromAssignments = getTypeArguments(fromType);
                    // Preserve unmapped variables, including those nested in wildcard bounds, when substituting the parent type.
                    final Type parent = unrollVariables(fromAssignments, getClosestParentType(fromClass, toClass), new HashSet<>(), newIdentitySet(), true);
                    return isAssignable(parent, toParameterizedType, typeVarAssigns, AssignmentMode.STRICT);
                }
            }
        }
        // get the subject type's type arguments including owner type arguments
        // and supertype arguments up to and including the target class.
        final Map<TypeVariable<?>, Type> fromTypeVarAssigns = getTypeArguments(type, toClass, null);
        // null means the two types are not compatible
        if (fromTypeVarAssigns == null) {
            return false;
        }
        // compatible types, but there's no type arguments. this is equivalent
        // to comparing Map< ?, ? > to Map. Raw types are assignable to
        // parameterized types only when unchecked conversion is allowed.
        if (fromTypeVarAssigns.isEmpty()) {
            return mode.allowsUnchecked();
        }
        // get the target type's type arguments including owner type arguments
        final Map<TypeVariable<?>, Type> toTypeVarAssigns = getTypeArguments(toParameterizedType, toClass, typeVarAssigns);
        // Class<T> is not assignable to Class<S> if T is not S (even if T extends S)
        if (toClass.equals(Class.class)) {
            final TypeVariable<?>[] typeParams = toClass.getTypeParameters();
            if (typeParams.length > 0) {
                final Type toTypeArg = unrollVariableAssignments(typeParams[0], toTypeVarAssigns);
                final Type fromTypeArg = ObjectUtils.defaultIfNull(unrollVariableAssignments(typeParams[0], fromTypeVarAssigns),
                        fromTypeVarAssigns.get(typeParams[0]));
                if (toTypeArg != null && !toTypeArg.equals(fromTypeArg) && !(toTypeArg instanceof WildcardType
                        && isAssignableToClassWildcard(fromTypeArg, (WildcardType) toTypeArg, typeVarAssigns))) {
                    return false;
                }
            }
        }
        // Check each type argument.
        typeArguments: for (final Map.Entry<TypeVariable<?>, Type> assignment : toTypeVarAssigns.entrySet()) {
            final TypeVariable<?> var = assignment.getKey();
            final Type value = assignment.getValue();
            Type toTypeArg;
            if (mode.allowsUnchecked() && typeVarAssigns != null && value instanceof TypeVariable<?>) {
                // Skip unrelated assignments from typesSatisfyVariables() before following a potentially cyclic chain.
                if (!fromTypeVarAssigns.containsKey(var)) {
                    continue;
                }
                // Resolve the chain once. Repeating an equality check can require a second read of a restricted declaration.
                TypeVariable<?> current = var;
                toTypeArg = value;
                while (toTypeArg instanceof TypeVariable<?> && !toTypeArg.equals(current)) {
                    final TypeVariable<?> previous = current;
                    current = (TypeVariable<?>) toTypeArg;
                    toTypeArg = toTypeVarAssigns.get(current);
                    // Recognize X -> Y -> X by identity. For X -> Y -> Z -> Y, compare X with Z only after the stored Y recurs.
                    // Keep the repeated-value check inline to limit the recursive stack frame size on HotSpot C1.
                    // Skip only the source parameter. Its inherited argument is checked separately (JLS 4.5.1 and 4.10.2).
                    if ((current == value && toTypeArg == var || previous == value && toTypeArg == value && isReciprocalAssignment(var, current))
                            && toParameterizedType.getOwnerType() == null && !ArrayUtils.contains(toClass.getTypeParameters(), var)) {
                        continue typeArguments;
                    }
                    if (mode == AssignmentMode.DIRECT_BOUND && previous == value && toTypeArg == value
                            && isRawSourceArgument(type, toClass, toParameterizedType, fromTypeVarAssigns, var)) {
                        // The raw source leaves this argument unspecified, allowing unchecked conversion (JLS 4.8 and 5.1.9).
                        continue typeArguments;
                    }
                    if (mode == AssignmentMode.DIRECT_BOUND && previous == value && toTypeArg == value
                            && hasFixedSourceArgument(type, toClass, toParameterizedType, fromTypeVarAssigns, var)) {
                        // The inherited class cannot equal the substituted type variable (JLS 4.5.1 and 4.10.2).
                        return false;
                    }
                    if (mode == AssignmentMode.DIRECT_BOUND && previous == value && toTypeArg == value && type instanceof ParameterizedType
                            && ((ParameterizedType) type).getOwnerType() == null && toParameterizedType.getOwnerType() == null
                            && getSingleTypeArgument(toParameterizedType) instanceof TypeVariable<?>) {
                        // getTypeArguments() already substituted the bound once (JLS 4.5). Compare the source argument without following the swap again.
                        final Type candidate = getSourceArgumentForSwap((ParameterizedType) type, toClass, fromTypeVarAssigns, var);
                        if (candidate != null) {
                            if (!Objects.equals(value, candidate)) {
                                return false;
                            }
                            continue typeArguments;
                        }
                    }
                }
            } else {
                toTypeArg = mode.allowsUnchecked() ? unrollVariableAssignments(var, toTypeVarAssigns)
                        : ObjectUtils.defaultIfNull(unrollVariableAssignments(var, toTypeVarAssigns), value);
            }
            final Type fromTypeArg = mode.allowsUnchecked() ? unrollVariableAssignments(var, fromTypeVarAssigns)
                    : ObjectUtils.defaultIfNull(unrollVariableAssignments(var, fromTypeVarAssigns), fromTypeVarAssigns.get(var));
            if (mode == AssignmentMode.STRICT && fromTypeArg == null && toTypeArg != null) {
                return false;
            }
            if (fromTypeArg == null || toTypeArg == null || toTypeArg.equals(fromTypeArg)) {
                continue;
            }
            if (!(toTypeArg instanceof WildcardType)) {
                return false;
            }
            // Wildcard containment uses subtyping (JLS 4.5.1 and 4.10.2). A raw source or supertype can still undergo unchecked conversion
            // as a whole (JLS 4.8 and 5.2). Preserve the existing handling of mapped bounds in typesSatisfyVariables().
            final boolean allowUncheckedArguments = mode.allowsUnchecked() && (typeVarAssigns != null || hasRawSupertype(type, toClass));
            if (!isAssignable(fromTypeArg, (WildcardType) toTypeArg, typeVarAssigns, allowUncheckedArguments)) {
                return false;
            }
        }
        return true;
    }

    /**
     * Tests if the subject type may be implicitly cast to the target type following the Java generics rules. If both types are {@link Class} objects, the
     * method returns the result of {@link ClassUtils#isAssignable(Class, Class)}.
     *
     * <p>
     * Unchecked conversion can apply to a raw type after widening (JLS 5.1.9 and 5.2). For example, a raw {@code ArrayList} is assignable to
     * {@code List<String>}. Wildcard containment requires subtyping (JLS 4.5.1 and 4.10.2), so {@code List<List>} is not assignable to
     * {@code List<? extends List<String>>}.
     * </p>
     *
     * <p>
     * Every array type, including a {@link GenericArrayType}, is assignable to {@link Object}, {@link Cloneable}, and {@link Serializable}.
     * Assignment conversions apply to the array reference as a whole (JLS 5.2). When comparing two array types, if either component type is
     * primitive, both must be the same primitive type (JLS 4.10.3). For example, {@code int[]} is not assignable to {@code Integer[]} or {@code long[]}.
     * </p>
     *
     * @param type   The subject type to be assigned to the target type.
     * @param toType The target type.
     * @return {@code true} if {@code type} is assignable to {@code toType}.
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.3">JLS 4.10.3, Subtyping among Array Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.9">JLS 5.1.9, Unchecked Conversion</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.2">JLS 5.2, Assignment Contexts</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-10.html#jls-10.8">JLS 10.8, Class Objects for Arrays</a>
     */
    public static boolean isAssignable(final Type type, final Type toType) {
        return isAssignable(type, toType, null);
    }

    /**
     * Tests if the subject type may be implicitly cast to the target type following the Java generics rules.
     *
     * @param type           The subject type to be assigned to the target type.
     * @param toType         The target type.
     * @param typeVarAssigns optional map of type variable assignments.
     * @return {@code true} if {@code type} is assignable to {@code toType}.
     */
    private static boolean isAssignable(final Type type, final Type toType, final Map<TypeVariable<?>, Type> typeVarAssigns) {
        return isAssignable(type, toType, typeVarAssigns, true);
    }

    /**
     * Tests assignability, optionally allowing unchecked conversions from raw types to parameterized types.
     *
     * @param type           The subject type.
     * @param toType         The target type.
     * @param typeVarAssigns Optional type variable assignments.
     * @param allowUnchecked Whether unchecked conversions are allowed.
     * @return whether the subject type is assignable to the target type.
     */
    private static boolean isAssignable(final Type type, final Type toType, final Map<TypeVariable<?>, Type> typeVarAssigns,
            final boolean allowUnchecked) {
        if (toType == null || toType instanceof Class<?>) {
            return isAssignable(type, (Class<?>) toType);
        }
        if (toType instanceof ParameterizedType) {
            return isAssignable(type, (ParameterizedType) toType, typeVarAssigns, allowUnchecked ? AssignmentMode.UNCHECKED : AssignmentMode.STRICT);
        }
        if (toType instanceof GenericArrayType) {
            return isAssignable(type, (GenericArrayType) toType, typeVarAssigns, allowUnchecked);
        }
        if (toType instanceof WildcardType) {
            return isAssignable(type, (WildcardType) toType, typeVarAssigns, allowUnchecked);
        }
        if (toType instanceof TypeVariable<?>) {
            return isAssignable(type, (TypeVariable<?>) toType, typeVarAssigns);
        }
        throw new IllegalStateException("found an unhandled type: " + toType);
    }

    /**
     * Tests if the subject type may be implicitly cast to the target type variable following the Java generics rules.
     *
     * @param type           The subject type to be assigned to the target type.
     * @param toTypeVariable The target type variable.
     * @param typeVarAssigns A map with type variables.
     * @return {@code true} if {@code type} is assignable to {@code toTypeVariable}.
     */
    private static boolean isAssignable(final Type type, final TypeVariable<?> toTypeVariable, final Map<TypeVariable<?>, Type> typeVarAssigns) {
        if (type == null) {
            return true;
        }
        // only a null type can be assigned to null type which
        // would have cause the previous to return true
        if (toTypeVariable == null) {
            return false;
        }
        // all types are assignable to themselves
        if (toTypeVariable.equals(type)) {
            return true;
        }
        if (type instanceof TypeVariable<?>) {
            // a type variable is assignable to another type variable, if
            // and only if the former is the latter, extends the latter, or
            // is otherwise a descendant of the latter.
            final Type[] bounds = getImplicitBounds((TypeVariable<?>) type);
            for (final Type bound : bounds) {
                if (isAssignable(bound, toTypeVariable, typeVarAssigns)) {
                    return true;
                }
            }
            return false;
        }
        if (type instanceof Class<?> || type instanceof ParameterizedType || type instanceof GenericArrayType || type instanceof WildcardType) {
            return false;
        }
        throw new IllegalStateException("found an unhandled type: " + type);
    }

    /**
     * Tests if the subject type may be implicitly cast to the target wildcard type following the Java generics rules.
     *
     * @param type           The subject type to be assigned to the target type.
     * @param toWildcardType The target wildcard type.
     * @param typeVarAssigns A map with type variables.
     * @param allowUnchecked Whether unchecked conversions are allowed.
     * @return {@code true} if {@code type} is assignable to {@code toWildcardType}.
     */
    private static boolean isAssignable(final Type type, final WildcardType toWildcardType, final Map<TypeVariable<?>, Type> typeVarAssigns,
            final boolean allowUnchecked) {
        if (type == null) {
            return true;
        }
        // only a null type can be assigned to null type which
        // would have cause the previous to return true
        if (toWildcardType == null) {
            return false;
        }
        // all types are assignable to themselves
        if (toWildcardType.equals(type)) {
            return true;
        }
        final Type[] toUpperBounds = getImplicitUpperBounds(toWildcardType);
        final Type[] toLowerBounds = getImplicitLowerBounds(toWildcardType);
        if (type instanceof WildcardType) {
            final WildcardType wildcardType = (WildcardType) type;
            final Type[] upperBounds = getImplicitUpperBounds(wildcardType);
            final Type[] lowerBounds = getImplicitLowerBounds(wildcardType);
            for (Type toBound : toUpperBounds) {
                // if there are assignments for unresolved type variables,
                // now's the time to substitute them.
                toBound = substituteTypeVariables(toBound, typeVarAssigns);
                // at least one upper bound of the subject type has to be assignable to
                // each upper bound of the target type
                boolean satisfied = false;
                for (final Type bound : upperBounds) {
                    if (isAssignable(bound, toBound, typeVarAssigns, allowUnchecked)) {
                        satisfied = true;
                        break;
                    }
                }
                if (!satisfied) {
                    return false;
                }
            }
            for (Type toBound : toLowerBounds) {
                // if there are assignments for unresolved type variables,
                // now's the time to substitute them.
                toBound = substituteTypeVariables(toBound, typeVarAssigns);
                // each lower bound of the target type has to be assignable to
                // each lower bound of the subject type
                for (final Type bound : lowerBounds) {
                    if (!isAssignable(toBound, bound, typeVarAssigns, allowUnchecked)) {
                        return false;
                    }
                }
            }
            return true;
        }
        for (final Type toBound : toUpperBounds) {
            // if there are assignments for unresolved type variables,
            // now's the time to substitute them.
            if (!isAssignable(type, substituteTypeVariables(toBound, typeVarAssigns), typeVarAssigns, allowUnchecked)) {
                return false;
            }
        }
        for (final Type toBound : toLowerBounds) {
            // if there are assignments for unresolved type variables,
            // now's the time to substitute them.
            if (!isAssignable(substituteTypeVariables(toBound, typeVarAssigns), type, typeVarAssigns, allowUnchecked)) {
                return false;
            }
        }
        return true;
    }

    /**
     * Tests array assignability by comparing component types without boxing, unboxing, or primitive widening.
     *
     * @param componentType The source array's component type.
     * @param toComponentType The target array's component type.
     * @param typeVarAssigns Optional type variable assignments.
     * @param allowUnchecked Whether unchecked conversions are allowed.
     * @return Whether the source array is assignable to the target array.
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.3">JLS 4.10.3, Subtyping among Array Types</a>
     */
    private static boolean isAssignableArrayComponent(final Type componentType, final Type toComponentType, final Map<TypeVariable<?>, Type> typeVarAssigns,
            final boolean allowUnchecked) {
        // Array covariance applies only to reference component types (JLS 4.10.3).
        if (isPrimitive(componentType) || isPrimitive(toComponentType)) {
            return Objects.equals(componentType, toComponentType);
        }
        return isAssignable(componentType, toComponentType, typeVarAssigns, allowUnchecked);
    }

    /**
     * Tests whether the type argument {@code fromTypeArg} of a {@code Class} parameterized type satisfies the wildcard type
     * argument of a target {@code Class} parameterized type. Unchecked conversion does not apply inside a type argument,
     * including when checking the upper or lower bounds of a wildcard.
     *
     * @param fromTypeArg    the subject type argument.
     * @param wildcardType   the target wildcard type argument.
     * @param typeVarAssigns a map with type variables.
     * @return {@code true} if {@code fromTypeArg} is contained by {@code wildcardType}.
     */
    private static boolean isAssignableToClassWildcard(final Type fromTypeArg, final WildcardType wildcardType,
            final Map<TypeVariable<?>, Type> typeVarAssigns) {
        return fromTypeArg != null && isAssignable(fromTypeArg, wildcardType, typeVarAssigns, false);
    }

    /**
     * Tests whether the class contains a cyclical reference in the qualified name of a class. If any of the type parameters of A class is extending X class
     * which is in scope of A class, then it forms cycle.
     *
     * @param cls The class to test.
     * @return whether the class contains a cyclical reference.
     */
    private static boolean isCyclical(final Class<?> cls) {
        for (final TypeVariable<?> typeParameter : cls.getTypeParameters()) {
            for (final Type bound : typeParameter.getBounds()) {
                if (bound.getTypeName().contains(cls.getName())) {
                    return true;
                }
            }
        }
        return false;
    }

    /**
     * Tests if the given value can be assigned to the target type following the Java generics rules.
     *
     * @param value The value to be checked.
     * @param type  The target type.
     * @return {@code true} if {@code value} is an instance of {@code type}.
     */
    public static boolean isInstance(final Object value, final Type type) {
        if (type == null) {
            return false;
        }
        return value == null ? !(type instanceof Class<?>) || !((Class<?>) type).isPrimitive() : isAssignable(value.getClass(), type, null);
    }

    /**
     * Tests whether the given type represents a primitive type.
     *
     * @param type The type to test.
     * @return Whether the type is a primitive class.
     */
    private static boolean isPrimitive(final Type type) {
        return type instanceof Class<?> && ((Class<?>) type).isPrimitive();
    }

    /**
     * Tests whether {@code type} is a raw generic class or a non-static member of a raw generic class.
     *
     * @param type the type to test.
     * @return {@code true} if {@code type} is a raw generic class.
     */
    private static boolean isRawGenericClass(final Type type) {
        return isRawGenericClass(type, false);
    }

    /**
     * Tests whether the class or one of its enclosing classes makes the type raw (JLS 4.8).
     *
     * @param type The type to test.
     * @param allowUnresolvedOwner Whether to stop at a missing or incompatible declaring class.
     * @return Whether the class or a non-static member's declaring class is raw.
     * @see #isRawGenericClass(Type, boolean, boolean)
     */
    private static boolean isRawGenericClass(final Type type, final boolean allowUnresolvedOwner) {
        return isRawGenericClass(type, allowUnresolvedOwner, false);
    }

    /**
     * Tests whether a class or its enclosing class is raw, subject to the caller's rules for declaring class lookup.
     * Wildcard assignability can use inherited type arguments even when the declaring class has an unsupported class file version.
     *
     * @param type The type to test.
     * @param allowUnresolvedOwner Whether to stop at a missing or incompatible declaring class.
     * @param allowUnsupportedVersion Whether to also stop at an unsupported declaring class version.
     * @return Whether the class or a non-static member's declaring class is raw.
     * @see Class#getDeclaringClass()
     * @see NoClassDefFoundError
     * @see IncompatibleClassChangeError
     * @see UnsupportedClassVersionError
     * @see RawSupertypeMode#FIXED_ARGUMENT
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.8">JLS 4.8, Raw Types</a>
     */
    private static boolean isRawGenericClass(final Type type, final boolean allowUnresolvedOwner, final boolean allowUnsupportedVersion) {
        if (!(type instanceof Class<?>)) {
            return false;
        }
        final Class<?> cls = (Class<?>) type;
        if (cls.getTypeParameters().length > 0) {
            return true;
        }
        if (Modifier.isStatic(cls.getModifiers())) {
            return false;
        }
        final Class<?> owner;
        try {
            owner = cls.getDeclaringClass();
        } catch (final NoClassDefFoundError | IncompatibleClassChangeError | UnsupportedClassVersionError ex) {
            if (allowUnresolvedOwner && (allowUnsupportedVersion || !(ex instanceof UnsupportedClassVersionError))) {
                return false;
            }
            throw ex;
        }
        return isRawGenericClass(owner, allowUnresolvedOwner, allowUnsupportedVersion);
    }

    /**
     * Tests whether a nested type argument is raw. An unavailable declaring class leaves only this argument
     * unresolved, so the caller can still check the remaining arguments.
     *
     * @param argument The nested class to inspect.
     * @return Whether the class or one of its enclosing classes makes the argument raw.
     * @see Class#getDeclaringClass()
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.8">JLS 4.8, Raw Types</a>
     */
    private static boolean isRawNestedTypeArgument(final Type argument) {
        try {
            return isRawGenericClass(argument);
        } catch (final NoClassDefFoundError | IncompatibleClassChangeError | UnsupportedClassVersionError ex) {
            return false;
        }
    }

    /**
     * Tests whether the qualifier of an inherited member is raw. A synthetic {@link ParameterizedType} can represent
     * a non-static member of a raw enclosing class. A raw subclass inherits members from the erasure of its
     * superclass (JLS 4.8 and 8.5). Erasure leaves a non-generic top-level or static declaring class unchanged
     * (JLS 4.6). A declaring class with no type parameters can still be raw through an enclosing type (JLS 4.8).
     *
     * <p>
     * Resolving a type variable's bound can throw {@link InternalError} if the bound refers to a type parameter
     * of a missing enclosing method or constructor. For {@code W extends Outer<T>, X extends W}, resolving
     * either qualifier requires the executable that declared {@code T}.
     * </p>
     *
     * @param qualifier The type qualifying the inherited member.
     * @param cls The class of the qualifier.
     * @return Whether the qualifier is raw or its superclass or type variable bound could not be resolved.
     * @see Class#getDeclaringClass()
     * @see Class#getEnclosingConstructor()
     * @see Class#getEnclosingMethod()
     * @see ParameterizedType#getOwnerType()
     * @see TypeVariable#getBounds()
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.4">JLS 4.4, Type Variables</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.6">JLS 4.6, Type Erasure</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.8">JLS 4.8, Raw Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-8.html#jls-8.5">JLS 8.5, Member Type Declarations</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jvms/se8/html/jvms-4.html#jvms-4.7.7">JVMS 4.7.7, The EnclosingMethod Attribute</a>
     */
    private static boolean isRawQualifier(Type qualifier, Class<?> cls) {
        Set<Type> seen = null;
        while (qualifier instanceof ParameterizedType) {
            final ParameterizedType parameterized = (ParameterizedType) qualifier;
            final Class<?> raw = getRawType(parameterized);
            final boolean inherited = raw != cls;
            if (inherited && hasRawSupertype(qualifier, cls, RawSupertypeMode.OWNER)) {
                return true;
            }
            if (Modifier.isStatic(raw.getModifiers())) {
                return false;
            }
            if (inherited) {
                // A class can recur in distinct qualifiers, as in Outer.Child.Child. Guard against cyclic owner objects.
                if (seen == null) {
                    seen = newIdentitySet();
                }
                if (!seen.add(qualifier)) {
                    return false;
                }
            }
            cls = raw.getDeclaringClass();
            // Check the declaring class before following an owner that may name a raw subclass (JLS 4.6 and 4.8).
            if (cls == null || !isRawGenericClass(cls)) {
                return false;
            }
            qualifier = parameterized.getOwnerType();
        }
        if (qualifier instanceof TypeVariable<?>) {
            try {
                return hasRawSupertype(qualifier, cls, RawSupertypeMode.OWNER);
            } catch (final InternalError ex) {
                // Stop the owner check if a direct or chained bound cannot be resolved.
                return true;
            }
        }
        return hasRawSupertype(qualifier, cls, RawSupertypeMode.OWNER);
    }

    /**
     * Tests whether the target parameter maps to an unassigned type parameter of the raw source class.
     *
     * <p>
     * For raw {@code ArrayList} and a bound {@code List<F>}, the source map contains only {@code List.E -> ArrayList.E}.
     * The raw source leaves its own {@code E} unspecified (JLS 4.8 and 4.10.2). Unchecked conversion therefore permits assignment
     * to the substituted list type without following the swap again (JLS 5.1.9 and 5.2).
     * </p>
     *
     * @param source The candidate type.
     * @param target The raw type of the bound.
     * @param bound The directly declared parameterized bound.
     * @param assignments The source assignments up to and including the target.
     * @param parameter The parameter being checked.
     * @return Whether the bound has no owner and its single variable argument corresponds to an unassigned parameter of the raw source.
     * @see Class#getTypeParameters()
     * @see #getTypeArguments(Type, Class)
     * @see #typesSatisfyVariables(Map)
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.8">JLS 4.8, Raw Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.9">JLS 5.1.9, Unchecked Conversion</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.2">JLS 5.2, Assignment Contexts</a>
     */
    private static boolean isRawSourceArgument(final Type source, final Class<?> target, final ParameterizedType bound,
            final Map<TypeVariable<?>, Type> assignments, final TypeVariable<?> parameter) {
        return source instanceof Class<?> && assignments.size() == 1 && bound.getOwnerType() == null
                && getSingleTypeArgument(bound) instanceof TypeVariable<?> && ArrayUtils.contains(target.getTypeParameters(), parameter)
                && ArrayUtils.contains(((Class<?>) source).getTypeParameters(), assignments.get(parameter));
    }

    /**
     * Tests whether a repeated assignment represents a swap of the original variable.
     *
     * <p>
     * In {@code X -> Y -> Z -> Y}, {@code Z} may be a distinct instance of {@code X}. Comparing them can require
     * access to the declaration of {@code Z}. If access is denied, the comparison cannot establish a swap involving {@code X}.
     * </p>
     *
     * @param variable The original variable.
     * @param next The variable that maps to the same replacement as the original variable.
     * @return Whether the reciprocal assignment could be confirmed.
     * @see #isAssignable(Type, ParameterizedType, Map, AssignmentMode)
     * @see TypeVariable#getGenericDeclaration()
     * @see SecurityException
     */
    private static boolean isReciprocalAssignment(final TypeVariable<?> variable, final TypeVariable<?> next) {
        try {
            return variable == next || variable.equals(next);
        } catch (final SecurityException ex) {
            return false;
        }
    }

    /**
     * Tests whether two type arrays hold the very same types, compared by identity so that no {@code equals()} or {@code hashCode()} of a custom {@link Type}
     * is called.
     *
     * @param types      The first array.
     * @param otherTypes The second array.
     * @return Whether both arrays have the same length and the same types at each index.
     */
    private static boolean isSameTypes(final Type[] types, final Type[] otherTypes) {
        if (types.length != otherTypes.length) {
            return false;
        }
        for (int i = 0; i < types.length; i++) {
            if (types[i] != otherTypes[i]) {
                return false;
            }
        }
        return true;
    }

    /**
     * Maps type variables.
     *
     * @param <T>               the generic type of the class in question.
     * @param cls               The class in question.
     * @param parameterizedType The parameterized type.
     * @param typeVarAssigns    The map to be filled.
     */
    private static <T> void mapTypeVariablesToArguments(final Class<T> cls, final ParameterizedType parameterizedType,
            final Map<TypeVariable<?>, Type> typeVarAssigns) {
        // capture the type variables from the owner type that have assignments
        final Type ownerType = parameterizedType.getOwnerType();
        if (ownerType instanceof ParameterizedType) {
            // recursion to make sure the owner's owner type gets processed
            mapTypeVariablesToArguments(cls, (ParameterizedType) ownerType, typeVarAssigns);
        }
        // parameterizedType is a generic interface/class (or it's in the owner
        // hierarchy of said interface/class) implemented/extended by the class
        // cls. Find out which type variables of cls are type arguments of
        // parameterizedType:
        final Type[] typeArgs = parameterizedType.getActualTypeArguments();
        // of the cls's type variables that are arguments of parameterizedType,
        // find out which ones can be determined from the super type's arguments
        final TypeVariable<?>[] typeVars = getRawType(parameterizedType).getTypeParameters();
        // use List view of type parameters of cls so the contains() method can be used:
        final List<TypeVariable<Class<T>>> typeVarList = Arrays.asList(cls.getTypeParameters());
        for (int i = 0; i < typeArgs.length; i++) {
            final TypeVariable<?> typeVar = typeVars[i];
            final Type typeArg = typeArgs[i];
            // argument of parameterizedType is a type variable of cls
            if (typeVarList.contains(typeArg)
                    // type variable of parameterizedType has an assignment in
                    // the super type.
                    && typeVarAssigns.containsKey(typeVar)) {
                // map the assignment to the cls's type variable
                typeVarAssigns.put((TypeVariable<?>) typeArg, typeVarAssigns.get(typeVar));
            }
        }
    }

    /**
     * Creates a set that compares by identity, so that cycle detection never calls {@code hashCode()} or {@code equals()} of a custom {@link Type}.
     *
     * @return A new identity-based set.
     */
    private static Set<Type> newIdentitySet() {
        return Collections.newSetFromMap(new IdentityHashMap<>());
    }

    /**
     * Strips out the redundant upper bound types in type variable types and wildcard types (or it would with wildcard types if multiple upper bounds were
     * allowed).
     *
     * <p>
     * Example, with the variable type declaration:
     * </p>
     *
     * <pre>{@code
     * <K extends java.util.Collection<String> & java.util.List<String>>
     * }</pre>
     *
     * <p>
     * since {@link List} is a subinterface of {@link Collection}, this method will return the bounds as if the declaration had been:
     * </p>
     *
     * <pre>{@code
     * <K extends java.util.List<String>>
     * }</pre>
     *
     * @param bounds An array of types representing the upper bounds of either {@link WildcardType} or {@link TypeVariable}, not {@code null}.
     * @return An array containing the values from {@code bounds} minus the redundant types.
     * @throws NullPointerException Thrown if {@code bounds} is {@code null}.
     */
    public static Type[] normalizeUpperBounds(final Type[] bounds) {
        Objects.requireNonNull(bounds, "bounds");
        // don't bother if there's only one (or none) type
        if (bounds.length < 2) {
            return bounds;
        }
        final Set<Type> types = new HashSet<>(bounds.length);
        for (final Type type1 : bounds) {
            boolean subtypeFound = false;
            for (final Type type2 : bounds) {
                if (!equals(type1, type2) && isAssignable(type2, type1, null)) {
                    subtypeFound = true;
                    break;
                }
            }
            if (!subtypeFound) {
                types.add(type1);
            }
        }
        return types.toArray(ArrayUtils.EMPTY_TYPE_ARRAY);
    }

    /**
     * Delegates to {@link #normalizeUpperBounds(Type[])} unless {@code bounds} is empty in which case return an array with the element {@code Object.class}.
     *
     * @param bounds bounds an array of types representing the upper bounds of either {@link WildcardType} or {@link TypeVariable}, not {@code null}.
     * @return result from {@link #normalizeUpperBounds(Type[])} unless {@code bounds} is empty in which case return an array with the element
     *         {@code Object.class}.
     */
    private static Type[] normalizeUpperToObject(final Type[] bounds) {
        return bounds.length == 0 ? new Type[] { Object.class } : normalizeUpperBounds(bounds);
    }

    /**
     * Creates a parameterized type instance.
     *
     * @param rawClass        The raw class to create a parameterized type instance for.
     * @param typeVariableMap The map used for parameterization.
     * @return {@link ParameterizedType}.
     * @throws NullPointerException Thrown if either {@code rawClass} or {@code typeVariableMap} is {@code null}.
     * @since 3.2
     */
    public static final ParameterizedType parameterize(final Class<?> rawClass, final Map<TypeVariable<?>, Type> typeVariableMap) {
        Objects.requireNonNull(rawClass, "rawClass");
        Objects.requireNonNull(typeVariableMap, "typeVariableMap");
        return parameterizeWithOwner(null, rawClass, extractTypeArgumentsFrom(typeVariableMap, rawClass.getTypeParameters()));
    }

    /**
     * Creates a parameterized type instance.
     *
     * @param rawClass      The raw class to create a parameterized type instance for.
     * @param typeArguments The types used for parameterization.
     * @return {@link ParameterizedType}.
     * @throws NullPointerException Thrown if {@code rawClass} is {@code null}.
     * @since 3.2
     */
    public static final ParameterizedType parameterize(final Class<?> rawClass, final Type... typeArguments) {
        return parameterizeWithOwner(null, rawClass, typeArguments);
    }

    /**
     * Formats a {@link ParameterizedType} as a {@link String}.
     *
     * @param parameterizedType {@link ParameterizedType} to format.
     * @return String.
     */
    private static String parameterizedTypeToString(final ParameterizedType parameterizedType) {
        final StringBuilder builder = new StringBuilder();
        final Type useOwner = parameterizedType.getOwnerType();
        final Class<?> raw = (Class<?>) parameterizedType.getRawType();
        if (useOwner == null) {
            builder.append(raw.getName());
        } else {
            if (useOwner instanceof Class<?>) {
                builder.append(((Class<?>) useOwner).getName());
            } else {
                builder.append(toString(useOwner));
            }
            builder.append('.').append(raw.getSimpleName());
        }
        final Type[] typeArguments = parameterizedType.getActualTypeArguments();
        if (typeArguments.length > 0) {
            TYPE_ARG_JOINER.join(builder, typeArguments);
        }
        return builder.toString();
    }

    /**
     * Creates a parameterized type instance.
     *
     * @param owner           The owning type.
     * @param rawClass        The raw class to create a parameterized type instance for.
     * @param typeVariableMap The map used for parameterization.
     * @return {@link ParameterizedType}.
     * @throws NullPointerException Thrown if either {@code rawClass} or {@code typeVariableMap} is {@code null}.
     * @since 3.2
     */
    public static final ParameterizedType parameterizeWithOwner(final Type owner, final Class<?> rawClass, final Map<TypeVariable<?>, Type> typeVariableMap) {
        Objects.requireNonNull(rawClass, "rawClass");
        Objects.requireNonNull(typeVariableMap, "typeVariableMap");
        return parameterizeWithOwner(owner, rawClass, extractTypeArgumentsFrom(typeVariableMap, rawClass.getTypeParameters()));
    }

    /**
     * Creates a parameterized type instance.
     *
     * @param owner         The owning type.
     * @param rawClass      The raw class to create a parameterized type instance for.
     * @param typeArguments The types used for parameterization.
     * @return {@link ParameterizedType}.
     * @throws NullPointerException Thrown if {@code rawClass} is {@code null}.
     * @since 3.2
     */
    public static final ParameterizedType parameterizeWithOwner(final Type owner, final Class<?> rawClass, final Type... typeArguments) {
        Objects.requireNonNull(rawClass, "rawClass");
        final Type useOwner;
        if (rawClass.getEnclosingClass() == null) {
            Validate.isTrue(owner == null, "no owner allowed for top-level %s", rawClass);
            useOwner = null;
        } else if (owner == null) {
            useOwner = rawClass.getEnclosingClass();
        } else {
            Validate.isTrue(isAssignable(owner, rawClass.getEnclosingClass()), "%s is invalid owner type for parameterized %s", owner, rawClass);
            useOwner = owner;
        }
        Validate.noNullElements(typeArguments, "null type argument at index %s");
        Validate.isTrue(rawClass.getTypeParameters().length == typeArguments.length, "invalid number of type parameters specified: expected %d, got %d",
                rawClass.getTypeParameters().length, typeArguments.length);
        return new ParameterizedTypeImpl(rawClass, useOwner, typeArguments);
    }

    /**
     * Finds the mapping for {@code type} in {@code typeVarAssigns}.
     *
     * @param type           The type to be replaced.
     * @param typeVarAssigns The map with type variables.
     * @return The replaced type.
     * @throws IllegalArgumentException Thrown if the type cannot be substituted.
     * @see #getTypeVariableAssignment(TypeVariable, Map)
     */
    private static Type substituteTypeVariables(final Type type, final Map<TypeVariable<?>, Type> typeVarAssigns) {
        if (type instanceof TypeVariable<?> && typeVarAssigns != null) {
            final Type replacementType = getTypeVariableAssignment((TypeVariable<?>) type, typeVarAssigns);
            if (replacementType == null) {
                throw new IllegalArgumentException("missing assignment type for type variable " + type);
            }
            return replacementType;
        }
        return type;
    }

    private static String toCyclicString(final Type type) {
        if (type instanceof Class<?>) {
            return ((Class<?>) type).getSimpleName() + "(cycle)";
        }
        if (type instanceof TypeVariable<?>) {
            return ((TypeVariable<?>) type).getName() + "(cycle)";
        }
        if (type instanceof WildcardType) {
            return "? (cycle)";
        }
        if (type instanceof ParameterizedType) {
            final ParameterizedType pt = (ParameterizedType) type;
            final Type raw = pt.getRawType();
            final String rawName = raw instanceof Class<?> ? ((Class<?>) raw).getSimpleName() : raw.getTypeName();
            return rawName + "(cycle)";
        }
        if (type instanceof GenericArrayType) {
            return "(cycle)";
        }
        return ObjectUtils.identityToString(type) + "(cycle)";
    }

    /**
     * Formats a {@link TypeVariable} including its {@link GenericDeclaration}.
     *
     * @param typeVariable The type variable to create a String representation for, not {@code null}.
     * @return String.
     * @throws NullPointerException Thrown if {@code typeVariable} is {@code null}.
     * @since 3.2
     */
    public static String toLongString(final TypeVariable<?> typeVariable) {
        Objects.requireNonNull(typeVariable, "typeVariable");
        final StringBuilder buf = new StringBuilder();
        final GenericDeclaration d = typeVariable.getGenericDeclaration();
        if (d instanceof Class<?>) {
            Class<?> c = (Class<?>) d;
            while (true) {
                if (c.getEnclosingClass() == null) {
                    buf.insert(0, c.getName());
                    break;
                }
                buf.insert(0, c.getSimpleName()).insert(0, '.');
                c = c.getEnclosingClass();
            }
        } else if (d instanceof Type) { // not possible as of now
            buf.append(toString((Type) d));
        } else {
            buf.append(d);
        }
        return buf.append(':').append(toString(typeVariable)).toString();
    }

    /**
     * Formats a {@link Type} as a type reference string (type variables are formatted by name only without bounds).
     *
     * @param type The type to format.
     * @return String.
     */
    private static String toReferenceString(final Type type) {
        if (type instanceof TypeVariable<?>) {
            return ((TypeVariable<?>) type).getName();
        }
        return toString(type);
    }

    /**
     * Formats a given type as a Java-esque String.
     *
     * @param type The type to create a String representation for, not {@code null}.
     * @return String.
     * @throws NullPointerException Thrown if {@code type} is {@code null}.
     * @since 3.2
     */
    public static String toString(final Type type) {
        Objects.requireNonNull(type, "type");
        final Set<Type> visiting = VISITING.get();
        if (!visiting.add(type)) {
            return toCyclicString(type);
        }
        try {
            if (type instanceof Class<?>) {
                return classToString((Class<?>) type);
            }
            if (type instanceof ParameterizedType) {
                return parameterizedTypeToString((ParameterizedType) type);
            }
            if (type instanceof WildcardType) {
                return wildcardTypeToString((WildcardType) type);
            }
            if (type instanceof TypeVariable<?>) {
                return typeVariableToString((TypeVariable<?>) type);
            }
            if (type instanceof GenericArrayType) {
                return genericArrayTypeToString((GenericArrayType) type);
            }
            throw new IllegalArgumentException(ObjectUtils.identityToString(type));
        } finally {
            visiting.remove(type);
            if (visiting.isEmpty()) {
                VISITING.remove();
            }
        }
    }

    /**
     * Tests whether the specified types satisfy the bounds of their mapped type variables.
     *
     * <p>
     * If a bound depends on another type variable, as in {@code <T, S extends T>} or {@code <T, S extends Comparable<T>>},
     * include that variable in {@code typeVariableMap}.
     * </p>
     *
     * <p>
     * For example, {@code List<List<Integer>>} satisfies {@code List<? extends List<? extends Number>>}.
     * {@code List<List>} fails because raw {@code List} would require unchecked conversion to {@code List<? extends Number>}.
     * Wildcard containment requires subtyping (JLS 4.5.1 and 4.10.2).
     * </p>
     *
     * <p>
     * {@code List<? extends ArrayList>} fails the same bound because the captured element type has raw {@code ArrayList}
     * as its upper bound (JLS 5.1.10). {@code List<? extends ArrayList<Integer>>} satisfies the bound.
     * </p>
     *
     * <p>
     * For the same bound, {@code ? extends List<List>} also fails because the element type is fixed to raw {@code List}.
     * In {@code ? extends List<? extends List>}, the inner wildcard permits {@code List<Integer>} as the element type
     * (JLS 4.5.1 and 5.1.10).
     * </p>
     *
     * <p>
     * A fixed type argument can also occur deeper in a wildcard's upper bound. For example,
     * {@code ? extends List<? extends List<List>>} fails the bound {@code List<? extends List<? extends List<? extends Number>>>}
     * because the innermost raw {@code List} would require unchecked conversion (JLS 4.10.2 and 5.1.9).
     * </p>
     *
     * <p>
     * For {@code List<? super List>}, the element type must be a supertype of raw {@code List}. Both {@code List<List>} and
     * {@code List<Collection>} satisfy this bound. {@code List<List<Integer>>} fails because converting raw {@code List} to
     * {@code List<Integer>} requires unchecked conversion (JLS 4.8 and 5.1.9).
     * </p>
     *
     * <p>
     * For {@code List<? super T[]>}, mapping {@code T} to raw {@code List} gives the lower bound {@code List[]}.
     * Neither {@code List<List<String>[]>} nor {@code List<? super List<String>[]>} satisfies this bound because
     * {@code List[]} is not a subtype of {@code List<String>[]} (JLS 4.5.1, 4.10.3 and 5.1.9).
     * Both candidates also fail for {@code T = List<Integer>} because {@code List<Integer>} is not a subtype of
     * {@code List<String>} (JLS 4.10.2).
     * </p>
     *
     * <p>
     * For {@code List<? super List<? extends T>>}, mapping {@code T} to raw {@code List} gives the lower bound
     * {@code List<? extends List>}. Neither {@code List<List<? extends List<String>>>} nor {@code List<? super List<? extends List<String>>>}
     * satisfies this bound because {@code ? extends List<String>} does not contain {@code ? extends List} (JLS 4.5.1 and 4.10.2).
     * Both candidates also fail for {@code T = List<Integer>} because {@code ? extends List<String>} does not contain
     * {@code ? extends List<Integer>} (JLS 4.5.1 and 4.10.2).
     * </p>
     *
     * <p>
     * A wildcard bound can also depend on the type arguments of an enclosing class. For example, if {@code T} maps to
     * {@code Outer<String>.Inner}, then {@code List<Outer.Inner>} fails {@code List<? extends T>} because the raw member
     * lacks the owner's type argument (JLS 4.5 and 4.8). The same applies to {@code Child.Inner} when
     * {@code Child extends Outer<String>} inherits {@code Inner} (JLS 4.5.2 and 8.5).
     * </p>
     *
     * @param typeVariableMap specifies the potential types to be assigned to the type variables, not {@code null}.
     * @return whether or not the types can be assigned to their respective type variables.
     * @throws NullPointerException Thrown if {@code typeVariableMap} is {@code null}.
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5">JLS 4.5, Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.1">JLS 4.5.1, Type Arguments of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.5.2">JLS 4.5.2, Members and Constructors of Parameterized Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.8">JLS 4.8, Raw Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.2">JLS 4.10.2, Subtyping among Class and Interface Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-4.html#jls-4.10.3">JLS 4.10.3, Subtyping among Array Types</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.9">JLS 5.1.9, Unchecked Conversion</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-5.html#jls-5.1.10">JLS 5.1.10, Capture Conversion</a>
     * @see <a href="https://docs.oracle.com/javase/specs/jls/se8/html/jls-8.html#jls-8.5">JLS 8.5, Member Type Declarations</a>
     */
    public static boolean typesSatisfyVariables(final Map<TypeVariable<?>, Type> typeVariableMap) {
        Objects.requireNonNull(typeVariableMap, "typeVariableMap");
        // all types must be assignable to all the bounds of their mapped
        // type variable.
        for (final Map.Entry<TypeVariable<?>, Type> entry : typeVariableMap.entrySet()) {
            final TypeVariable<?> typeVar = entry.getKey();
            final Type type = entry.getValue();
            for (final Type bound : getImplicitBounds(typeVar)) {
                if (bound instanceof ParameterizedType) {
                    final ParameterizedType parameterizedBound = (ParameterizedType) bound;
                    if (!isAssignable(type, parameterizedBound, typeVariableMap, AssignmentMode.DIRECT_BOUND)
                            || hasIncompatibleTypeArgument(type, parameterizedBound, false, typeVariableMap)) {
                        return false;
                    }
                } else if (!isAssignable(type, substituteTypeVariables(bound, typeVariableMap), typeVariableMap)) {
                    return false;
                }
            }
        }
        return true;
    }

    /**
     * Formats a {@link TypeVariable} as a {@link String}.
     *
     * @param typeVariable {@link TypeVariable} to format.
     * @return String.
     */
    private static String typeVariableToString(final TypeVariable<?> typeVariable) {
        final StringBuilder builder = new StringBuilder(typeVariable.getName());
        final Type[] bounds = typeVariable.getBounds();
        if (bounds.length > 0 && !(bounds.length == 1 && Object.class.equals(bounds[0]))) {
            builder.append(" extends ");
            AMP_JOINER.join(builder, bounds);
        }
        return builder.toString();
    }

    /**
     * Unrolls variables in a type bounds array, preserving cycle state.
     *
     * @param typeArguments    assignments {@link Map}.
     * @param bounds           in which to expand variables.
     * @param visited          set of visited type variables for cycle detection.
     * @param unrolling        identity-based types currently being unrolled to prevent recursion cycles.
     * @param preserveUnmapped whether to preserve variables without assignments.
     * @return {@code bounds} with any variables reassigned.
     */
    private static Type[] unrollBounds(final Map<TypeVariable<?>, Type> typeArguments, final Type[] bounds, final Set<TypeVariable<?>> visited, final Set<Type> unrolling,
            final boolean preserveUnmapped) {
        Type[] result = bounds;
        int i = 0;
        for (; i < result.length; i++) {
            final Type unrolled = unrollVariables(typeArguments, result[i], visited, unrolling, preserveUnmapped);
            if (unrolled == null) {
                result = ArrayUtils.remove(result, i--);
            } else {
                result[i] = unrolled;
            }
        }
        return result;
    }

    /**
     * Looks up {@code typeVariable} in {@code typeVarAssigns} <em>transitively</em> until the value found is <em>not</em> a type variable.
     *
     * @param typeVariable   The type variable to look up.
     * @param typeVarAssigns The map used for the look-up.
     * @return Type or {@code null} if some variable was not in the map.
     */
    private static Type unrollVariableAssignments(TypeVariable<?> typeVariable, final Map<TypeVariable<?>, Type> typeVarAssigns) {
        Type result;
        do {
            result = typeVarAssigns.get(typeVariable);
            if (!(result instanceof TypeVariable<?>) || result.equals(typeVariable)) {
                break;
            }
            typeVariable = (TypeVariable<?>) result;
        } while (true);
        return result;
    }

    /**
     * Gets a type representing {@code type} with variable assignments "unrolled."
     * <p>
     * Substitutes variables in parameterized types, wildcard bounds, and generic array components. If substituting a generic array component produces a class,
     * the result is the corresponding array class.
     * </p>
     *
     * @param typeArguments as from {@link TypeUtils#getTypeArguments(Type, Class)}.
     * @param type          The type to unroll variable assignments for.
     * @return The type with variable assignments substituted, or {@code null} if the supplied type is {@code null} or a type variable with no resolvable
     *         assignment.
     * @since 3.2
     */
    public static Type unrollVariables(Map<TypeVariable<?>, Type> typeArguments, final Type type) {
        if (typeArguments == null) {
            typeArguments = Collections.emptyMap();
        }
        return unrollVariables(typeArguments, type, new HashSet<>(), newIdentitySet(), false);
    }

    private static Type unrollVariables(final Map<TypeVariable<?>, Type> typeArguments, final Type type, final Set<TypeVariable<?>> visited, final Set<Type> unrolling,
            final boolean preserveUnmapped) {
        if (type instanceof TypeVariable<?>) {
            final TypeVariable<?> var = (TypeVariable<?>) type;
            if (!visited.add(var)) {
                return var;
            }
            try {
                final Type assignment = typeArguments.get(type);
                return assignment == null && preserveUnmapped ? var : unrollVariables(typeArguments, assignment, visited, unrolling, preserveUnmapped);
            } finally {
                // Only guard against cycles: the same variable may legitimately occur more than once in a type.
                visited.remove(var);
            }
        }
        if (type instanceof GenericArrayType) {
            if (!unrolling.add(type)) {
                return type;
            }
            try {
                final Type component = ((GenericArrayType) type).getGenericComponentType();
                final Type unrolled = unrollVariables(typeArguments, component, visited, unrolling, preserveUnmapped);
                if (unrolled == null || unrolled == component) {
                    return type;
                }
                return unrolled instanceof Class<?> ? Array.newInstance((Class<?>) unrolled, 0).getClass() : genericArrayType(unrolled);
            } finally {
                unrolling.remove(type);
            }
        }
        if (type instanceof ParameterizedType) {
            final ParameterizedType p = (ParameterizedType) type;
            if (hasCyclicOwnerChain(p) || !unrolling.add(p)) {
                return p;
            }
            try {
                final Type[] args = p.getActualTypeArguments();
                final Type[] unrolledArgs = args.clone();
                boolean changed = false;
                for (int i = 0; i < args.length; i++) {
                    final Type unrolled = unrollVariables(typeArguments, args[i], visited, unrolling, preserveUnmapped);
                    if (unrolled != null && unrolled != args[i]) {
                        unrolledArgs[i] = unrolled;
                        changed = true;
                    }
                }
                final Type owner = p.getOwnerType();
                final Type unrolledOwner = owner != null && !(owner instanceof Class<?>)
                        ? unrollVariables(typeArguments, owner, visited, unrolling, preserveUnmapped) : owner;
                if (!changed && unrolledOwner == owner) {
                    return p;
                }
                return parameterizeWithOwner(unrolledOwner, (Class<?>) p.getRawType(), unrolledArgs);
            } finally {
                unrolling.remove(p);
            }
        }
        if (type instanceof WildcardType) {
            final WildcardType wild = (WildcardType) type;
            if (!unrolling.add(wild)) {
                return wild;
            }
            try {
                final Type[] upperBounds = wild.getUpperBounds();
                final Type[] lowerBounds = wild.getLowerBounds();
                final Type[] unrolledUpperBounds = unrollBounds(typeArguments, upperBounds.clone(), visited, unrolling, preserveUnmapped);
                final Type[] unrolledLowerBounds = unrollBounds(typeArguments, lowerBounds.clone(), visited, unrolling, preserveUnmapped);
                if (isSameTypes(upperBounds, unrolledUpperBounds) && isSameTypes(lowerBounds, unrolledLowerBounds)) {
                    return wild;
                }
                return wildcardType().withUpperBounds(unrolledUpperBounds).withLowerBounds(unrolledLowerBounds).build();
            } finally {
                unrolling.remove(wild);
            }
        }
        return type;
    }

    /**
     * Creates a new {@link WildcardTypeBuilder}.
     *
     * @return A new {@link WildcardTypeBuilder}.
     * @since 3.2
     */
    public static WildcardTypeBuilder wildcardType() {
        return new WildcardTypeBuilder();
    }

    /**
     * Formats a {@link WildcardType} as a {@link String}.
     *
     * @param wildcardType {@link WildcardType} to format.
     * @return String.
     */
    private static String wildcardTypeToString(final WildcardType wildcardType) {
        final StringBuilder builder = new StringBuilder().append('?');
        final Type[] lowerBounds = wildcardType.getLowerBounds();
        final Type[] upperBounds = wildcardType.getUpperBounds();
        if (lowerBounds.length > 1 || lowerBounds.length == 1 && lowerBounds[0] != null) {
            AMP_JOINER.join(builder.append(" super "), lowerBounds);
        } else if (upperBounds.length > 1 || upperBounds.length == 1 && !Object.class.equals(upperBounds[0])) {
            AMP_JOINER.join(builder.append(" extends "), upperBounds);
        }
        return builder.toString();
    }

    /**
     * Wraps the specified {@link Class} in a {@link Typed} wrapper.
     *
     * @param <T>  generic type.
     * @param type to wrap.
     * @return {@code Typed<T>}.
     * @since 3.2
     */
    public static <T> Typed<T> wrap(final Class<T> type) {
        return wrap((Type) type);
    }

    /**
     * Wraps the specified {@link Type} in a {@link Typed} wrapper.
     *
     * @param <T>  inferred generic type.
     * @param type to wrap.
     * @return {@code Typed<T>}.
     * @since 3.2
     */
    public static <T> Typed<T> wrap(final Type type) {
        return () -> type;
    }

    /**
     * {@link TypeUtils} instances should NOT be constructed in standard programming. Instead, the class should be used as
     * {@code TypeUtils.isAssignable(cls, toClass)}.
     * <p>
     * This constructor is public to permit tools that require a JavaBean instance to operate.
     * </p>
     *
     * @deprecated TODO Make private in 4.0.
     */
    @Deprecated
    public TypeUtils() {
        // empty
    }

}
