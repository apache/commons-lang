/*
 * Licensed to the Apache Software Foundation (ASF) under one or more
 * contributor license agreements.  See the NOTICE file distributed with
 * this work for additional information regarding copyright ownership.
 * The ASF licenses this file to You under the Apache License, Version 2.0
 * (the "License"); you may not use this file except in compliance with
 * the License.  You may obtain a copy of the License at
 *
 *      http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package org.apache.commons.lang3.builder;

import java.lang.reflect.AccessibleObject;
import java.lang.reflect.Field;
import java.lang.reflect.Modifier;
import java.util.Arrays;
import java.util.Collection;
import java.util.Comparator;
import java.util.Objects;
import java.util.function.Predicate;
import java.util.function.Supplier;

import org.apache.commons.lang3.ArraySorter;
import org.apache.commons.lang3.ArrayUtils;
import org.apache.commons.lang3.ClassUtils;
import org.apache.commons.lang3.SystemProperties;
import org.apache.commons.lang3.stream.Streams;

/**
 * Abstracts reflection access for reflection-based classes in this package.
 *
 * <p>
 * See {@link AbstractBuilder#setForceAccessible(boolean)} to learn how the {@code "AbstractReflection.forceAccessible"} system property controls calls to
 * {@code setAccessible(true)} and how to override it for individual builders.
 * </p>
 *
 * @since 3.21.0
 * @see AbstractBuilder#setForceAccessible(boolean)
 * @see AccessibleObject#setAccessible(boolean)
 */
public abstract class AbstractReflection {

    /**
     * Builds an instance of a subclass of {@link AbstractReflection}.
     *
     * <p>
     * The system property {@code "AbstractReflection.forceAccessible"} controls whether instances call {@code setAccessible(true)} on inaccessible fields.
     * The default is {@code true}. When disabled, builders read only public fields accessible under normal Java access checks.
     * See {@link #setForceAccessible(boolean)} for details and per-builder overrides.
     * </p>
     *
     * @param <B> An AbstractBuilder subclass.
     */
    public abstract static class AbstractBuilder<B extends AbstractBuilder<B>> implements Supplier<AbstractReflection> {

        /**
         * Whether the {@link AbstractReflection} subclass will call {@link AccessibleObject#setAccessible(boolean) AccessibleObject#setAccessible(true)} on
         * inaccessible fields, or {@code null} to let each constructed instance resolve its default on first access.
         */
        private Boolean forceAccessible;

        /**
         * Constructs a new instance for a subclass.
         */
        AbstractBuilder() {
            // Empty.
        }

        /**
         * Returns {@code this} instance typed as its subclass.
         *
         * @return {@code this} instance typed as its subclass.
         */
        @SuppressWarnings("unchecked")
        protected B asThis() {
            return (B) this;
        }

        /**
         * Sets whether inaccessible fields are made accessible by calling {@link AccessibleObject#setAccessible(boolean) AccessibleObject#setAccessible(true)}.
         *
         * <p>
         * Since 3.23.0, setting this to {@code false} allows reflection builders to read public fields without suppressing Java access checks.
         * The declaring class and its module can still prevent access. Non-public fields are ignored even if the builder is in the same package.
         * {@link ReflectionToStringBuilder} represents unreadable fields as null unless null values are excluded.
         * </p>
         *
         * <p>
         * If not explicitly set, each constructed instance obtains its default from {@link AbstractReflection#getForceAccessible()} the first time its
         * {@link AbstractReflection#isForceAccessible()} method is queried. The instance retains this value for its lifetime, including across resets.
         * </p>
         *
         * <p>
         * Instances created from the same builder resolve their defaults independently. An explicit value is copied when an instance is constructed;
         * subsequent changes to this builder do not affect that instance. Nonreflective usage does not need to resolve the default.
         * </p>
         *
         * <p>
         * Since 3.23.0, the default is resolved lazily instead of being read when this builder is created. It is read from the system property
         * {@code "AbstractReflection.forceAccessible"}, which defaults to true for compatibility. The parsing rules are defined by
         * {@link Boolean#parseBoolean(String)}.
         * </p>
         *
         * <p>
         * See subclasses for specific behavior.
         * </p>
         *
         * @param forceAccessible Whether to force accessibility by calling {@link AccessibleObject#setAccessible(boolean)
         *                        AccessibleObject#setAccessible(true)}.
         * @return {@code this} instance.
         * @see AccessibleObject#setAccessible(boolean)
         */
        public B setForceAccessible(final boolean forceAccessible) {
            this.forceAccessible = forceAccessible;
            return asThis();
        }
    }

    /**
     * Tests whether a field passes the modifier and name checks shared by comparison, equality, hashing, and diffing.
     *
     * @param field the field to test.
     * @param useTransients whether to include transient fields.
     * @return whether the field is eligible before checking exclusion lists and annotations.
     */
    static boolean acceptField(final Field field, final boolean useTransients) {
        return acceptField(field, Boolean.valueOf(useTransients), Boolean::booleanValue, ignored -> false);
    }

    /**
     * Tests whether a field passes the common filters for comparison, equality, and hashing.
     *
     * @param field the field to test.
     * @param useTransients whether to include transient fields.
     * @param excludeFields field names to exclude, or {@code null} for none.
     * @return whether the field is eligible before applying builder-specific annotations.
     */
    static boolean acceptField(final Field field, final boolean useTransients, final String[] excludeFields) {
        return acceptField(field, useTransients) && !ArrayUtils.contains(excludeFields, field.getName());
    }

    /**
     * Rejects field names containing {@code $}, then checks the transient and static modifiers in that order.
     * Passing the settings separately lets callers reuse predicates without capturing the builder or flag for each field.
     *
     * @param <T> the type of the settings.
     * @param field the field to test.
     * @param settings the source of the inclusion settings.
     * @param useTransients tests whether to include transient fields.
     * @param useStatics tests whether to include static fields.
     * @return whether the field is eligible before checking field lists and annotations.
     */
    static <T> boolean acceptField(final Field field, final T settings, final Predicate<T> useTransients, final Predicate<T> useStatics) {
        final int modifiers = field.getModifiers();
        return field.getName().indexOf(ClassUtils.INNER_CLASS_SEPARATOR_CHAR) < 0
                && (!Modifier.isTransient(modifiers) || useTransients.test(settings))
                && (!Modifier.isStatic(modifiers) || useStatics.test(settings));
    }

    /**
     * Tests whether a field's name occurs in a sorted array of names.
     *
     * @param sortedFieldNames names prepared by {@link #toSortedFieldNames(String[])}, or {@code null}.
     * @param field the field to look up.
     * @return whether the array contains the field name.
     */
    static boolean containsFieldName(final String[] sortedFieldNames, final Field field) {
        return sortedFieldNames != null && Arrays.binarySearch(sortedFieldNames, field.getName()) >= 0;
    }

    /**
     * Gets whether the system property {@code "AbstractReflection.forceAccessible"} is set to true.
     * <p>
     * The parsing rules are defined by {@link Boolean#parseBoolean(String)}.
     * </p>
     * <p>
     * If the property is not set, return true.
     * </p>
     *
     * <p>
     * Reads the current property value on every call, independently of the values retained by existing instances.
     * </p>
     *
     * @return whether the system property {@code "AbstractReflection.forceAccessible"} is set to true with true as the default.
     * @see Boolean#parseBoolean(String)
     * @since 3.21.0
     */
    public static boolean getForceAccessible() {
        return SystemProperties.getBoolean(AbstractReflection.class, "forceAccessible", () -> true);
    }

    /**
     * Gets the fields declared by a single class in ascending order by name.
     *
     * @param clazz the class to inspect.
     * @return the sorted declared fields, excluding inherited fields.
     * @throws SecurityException if access to the declared fields is denied.
     */
    static Field[] getSortedDeclaredFields(final Class<?> clazz) {
        return ArraySorter.sort(clazz.getDeclaredFields(), Comparator.comparing(Field::getName));
    }

    /**
     * Gets the next superclass to inspect after processing the current class.
     *
     * @param current the class just inspected.
     * @param reflectUpToClass the last class to include, or {@code null} for the entire hierarchy.
     * @return the superclass, or {@code null} if the limit or the top of the hierarchy has been reached.
     */
    static Class<?> nextSuperclass(final Class<?> current, final Class<?> reflectUpToClass) {
        return current == reflectUpToClass ? null : current.getSuperclass();
    }

    /**
     * Sets the accessible flag if {@code forceAccessible} is true and the flag is unset.
     *
     * <p>
     * The flag indicates whether access checks are suppressed. A public member may be accessible under normal Java access checks even when this method
     * returns {@code false}.
     * </p>
     *
     * @param forceAccessible  Whether to call {@link AccessibleObject#setAccessible(boolean)} if the object is not already accessible.
     * @param accessibleObject The accessible object to set; may be {@code null}.
     * @return {@code true} if {@code accessibleObject} is non-null and its accessible flag is set after this call.
     * @throws SecurityException Thrown if {@code forceAccessible} is true and the request is denied.
     * @see AccessibleObject#setAccessible(boolean)
     * @see SecurityManager#checkPermission
     */
    public static boolean setAccessible(final boolean forceAccessible, final AccessibleObject accessibleObject) {
        if (accessibleObject == null) {
            return false;
        }
        // Avoid a permission check when the flag is already set.
        final boolean accessible = accessibleObject.isAccessible();
        if (forceAccessible && !accessible) {
            accessibleObject.setAccessible(true);
            return accessibleObject.isAccessible();
        }
        return accessible;
    }

    /**
     * Copies the non-null field names in iteration order.
     *
     * @param collection the field names, possibly {@code null}.
     * @return the field names, or an empty array for a null collection.
     */
    static String[] toNoNullStringArray(final Collection<String> collection) {
        return collection == null ? ArrayUtils.EMPTY_STRING_ARRAY : toNoNullStringArray(collection.toArray());
    }

    /**
     * Converts elements to strings in array order and omits null results.
     *
     * @param array the elements to convert.
     * @return a new array of strings.
     */
    static String[] toNoNullStringArray(final Object[] array) {
        return Streams.of(array).map(element -> Objects.toString(element, null)).filter(Objects::nonNull).toArray(String[]::new);
    }

    /**
     * Copies and sorts the non-null field names for binary search.
     *
     * @param fieldNames the field names, possibly {@code null}.
     * @return a sorted copy, or an empty array for a null collection.
     */
    static String[] toSortedFieldNames(final Collection<String> fieldNames) {
        return ArraySorter.sort(toNoNullStringArray(fieldNames));
    }

    /**
     * Copies and sorts the non-null field names for binary search.
     *
     * @param fieldNames the field names, possibly {@code null}.
     * @return a sorted copy, or {@code null} for a null array.
     */
    static String[] toSortedFieldNames(final String[] fieldNames) {
        return fieldNames == null ? null : ArraySorter.sort(toNoNullStringArray(fieldNames));
    }

    /**
     * Whether to call {@link AccessibleObject#setAccessible(boolean) AccessibleObject#setAccessible(true)} on inaccessible fields, or {@code null} if the
     * default has not yet been resolved.
     */
    private Boolean forceAccessible;

    /**
     * Constructs a new instance.
     *
     * @param <T>     The type to build.
     * @param builder The builder.
     */
    <T extends AbstractBuilder<T>> AbstractReflection(final AbstractBuilder<T> builder) {
        this.forceAccessible = builder.forceAccessible;
    }

    /**
     * Tests whether fields should be made accessible with {@link AccessibleObject#setAccessible(boolean)}.
     *
     * <p>
     * Uses the explicit value supplied by the builder, or resolves {@link #getForceAccessible()} on first access and retains the result for this instance.
     * Subsequent changes to the system property do not affect the resolved value.
     * </p>
     *
     * @return whether fields should be made accessible with {@link AccessibleObject#setAccessible(boolean)}.
     */
    protected boolean isForceAccessible() {
        if (forceAccessible == null) {
            forceAccessible = getForceAccessible();
        }
        return forceAccessible.booleanValue();
    }

    /**
     * Prepares a field for reading. Without forced access, only public fields are candidates and the JVM checks access when the field is read.
     *
     * @param field the field to read.
     * @return whether to attempt the read.
     */
    final boolean prepareField(final Field field) {
        return isForceAccessible() ? trySetAccessible(field) : Modifier.isPublic(field.getModifiers());
    }

    /**
     * Tries to suppress access checks when forced access is enabled.
     *
     * @param field the field to access.
     * @return whether the field was made accessible.
     * @throws SecurityException if access is denied.
     */
    boolean trySetAccessible(final Field field) {
        return setAccessible(true, field);
    }
}
