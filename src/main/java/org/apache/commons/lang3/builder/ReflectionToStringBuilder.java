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

import java.lang.reflect.Field;
import java.util.Collection;
import java.util.function.BiConsumer;

import org.apache.commons.lang3.ArrayUtils;
import org.apache.commons.lang3.ObjectUtils;

/**
 * Assists in implementing {@link Object#toString()} methods using reflection.
 *
 * <p>
 * By default, this class calls {@code setAccessible(true)} to read private fields. When forced access is disabled, it reads only public fields
 * accessible under normal Java access checks. Other accepted fields are rendered as null or omitted if {@link #isExcludeNullValues()} is true.
 * See {@link AbstractReflection.AbstractBuilder#setForceAccessible(boolean)} for details on the {@code "AbstractReflection.forceAccessible"} system property.
 * </p>
 * <p>
 * Using reflection to access (private) fields circumvents any synchronization protection guarding access to these
 * fields. If a toString method cannot safely read a field, you should exclude it from the toString method, or use
 * synchronization consistent with the class' lock management around the invocation of the method. Take special care to
 * exclude non-thread-safe collection classes, because these classes may throw ConcurrentModificationException if
 * modified while the toString method is executing.
 * </p>
 * <p>
 * A typical invocation for this method would look like:
 * </p>
 * <pre>
 * public String toString() {
 *     return ReflectionToStringBuilder.toString(this);
 * }
 * </pre>
 * <p>
 * You can also use the builder to debug 3rd party objects:
 * </p>
 * <pre>
 * System.out.println(&quot;An object: &quot; + ReflectionToStringBuilder.toString(anObject));
 * </pre>
 * <p>
 * A subclass can control field output by overriding the methods:
 * </p>
 * <ul>
 * <li>{@link #accept(java.lang.reflect.Field)}</li>
 * <li>{@link #getValue(java.lang.reflect.Field)}</li>
 * </ul>
 * <p>
 * For example, this method does <em>not</em> include the {@code password} field in the returned {@link String}:
 * </p>
 * <pre>
 * public String toString() {
 *     return (new ReflectionToStringBuilder(this) {
 *         protected boolean accept(Field f) {
 *             return super.accept(f) &amp;&amp; !f.getName().equals(&quot;password&quot;);
 *         }
 *     }).toString();
 * }
 * </pre>
 * <p>
 * Alternatively the {@link ToStringExclude} annotation can be used to exclude fields from being incorporated in the
 * result.
 * </p>
 * <p>
 * It is also possible to use the {@link ToStringSummary} annotation to output the summary information instead of the
 * detailed information of a field.
 * </p>
 * <p>
 * The exact format of the {@code toString} is determined by the {@link ToStringStyle} passed into the constructor.
 * </p>
 *
 * <p>
 * <strong>Note:</strong> the default {@link ToStringStyle} will only do a "shallow" formatting, that is, composed objects are not
 * further traversed. To get "deep" formatting, use an instance of {@link RecursiveToStringStyle}.
 * </p>
 *
 * @since 2.0
 */
public class ReflectionToStringBuilder extends ToStringBuilder {

    /**
     * Builds a {@code toString} value using the default {@link ToStringStyle} through reflection.
     *
     * <p>
     * By default, accessing private fields requires permission to suppress access checks. When {@code "AbstractReflection.forceAccessible"} is
     * {@code false}, only public fields readable under normal Java access checks supply values. Unreadable fields are treated as null.
     * </p>
     *
     * <p>
     * Transient members will be not be included, as they are likely derived. Static fields will not be included.
     * Superclass fields will be appended.
     * </p>
     *
     * @param object
     *            the Object to be output
     * @return The String result
     * @throws IllegalArgumentException Thrown if the Object is {@code null}.
     * @see ToStringExclude
     * @see ToStringSummary
     */
    public static String toString(final Object object) {
        return toString(object, null);
    }

    /**
     * Builds a {@code toString} value through reflection.
     *
     * <p>
     * By default, accessing private fields requires permission to suppress access checks. When {@code "AbstractReflection.forceAccessible"} is
     * {@code false}, only public fields readable under normal Java access checks supply values. Unreadable fields are treated as null.
     * </p>
     *
     * <p>
     * Transient members will be not be included, as they are likely derived. Static fields will not be included.
     * Superclass fields will be appended.
     * </p>
     *
     * <p>
     * If the style is {@code null}, the default {@link ToStringStyle} is used.
     * </p>
     *
     * @param object
     *            the Object to be output
     * @param style
     *            the style of the {@code toString} to create, may be {@code null}
     * @return The String result
     * @throws IllegalArgumentException Thrown if the Object or {@link ToStringStyle} is {@code null}.
     * @see ToStringExclude
     * @see ToStringSummary
     */
    public static String toString(final Object object, final ToStringStyle style) {
        // Recursive styles use this overload for every nested object. With no setters to invoke, no traversal snapshot is needed.
        return new ReflectionToStringBuilder(object, style).toString();
    }

    /**
     * Builds a {@code toString} value through reflection.
     *
     * <p>
     * By default, accessing private fields requires permission to suppress access checks. When {@code "AbstractReflection.forceAccessible"} is
     * {@code false}, only public fields readable under normal Java access checks supply values. Unreadable fields are treated as null.
     * </p>
     *
     * <p>
     * If the {@code outputTransients} is {@code true}, transient members will be output, otherwise they
     * are ignored, as they are likely derived fields, and not part of the value of the Object.
     * </p>
     *
     * <p>
     * Static fields will not be included. Superclass fields will be appended.
     * </p>
     *
     * <p>
     * If the style is {@code null}, the default {@link ToStringStyle} is used.
     * </p>
     *
     * @param object
     *            the Object to be output
     * @param style
     *            the style of the {@code toString} to create, may be {@code null}
     * @param outputTransients
     *            whether to include transient fields
     * @return The String result
     * @throws IllegalArgumentException Thrown if the Object is {@code null}.
     * @see ToStringExclude
     * @see ToStringSummary
     */
    public static String toString(final Object object, final ToStringStyle style, final boolean outputTransients) {
        return toString(object, style, outputTransients, false, null);
    }

    /**
     * Builds a {@code toString} value through reflection.
     *
     * <p>
     * By default, accessing private fields requires permission to suppress access checks. When {@code "AbstractReflection.forceAccessible"} is
     * {@code false}, only public fields readable under normal Java access checks supply values. Unreadable fields are treated as null.
     * </p>
     *
     * <p>
     * If the {@code outputTransients} is {@code true}, transient fields will be output, otherwise they
     * are ignored, as they are likely derived fields, and not part of the value of the Object.
     * </p>
     *
     * <p>
     * If the {@code outputStatics} is {@code true}, static fields will be output, otherwise they are
     * ignored.
     * </p>
     *
     * <p>
     * Static fields will not be included. Superclass fields will be appended.
     * </p>
     *
     * <p>
     * If the style is {@code null}, the default {@link ToStringStyle} is used.
     * </p>
     *
     * @param object
     *            the Object to be output
     * @param style
     *            the style of the {@code toString} to create, may be {@code null}
     * @param outputTransients
     *            whether to include transient fields
     * @param outputStatics
     *            whether to include static fields
     * @return The String result
     * @throws IllegalArgumentException Thrown if the Object is {@code null}.
     * @see ToStringExclude
     * @see ToStringSummary
     * @since 2.1
     */
    public static String toString(final Object object, final ToStringStyle style, final boolean outputTransients, final boolean outputStatics) {
        return toString(object, style, outputTransients, outputStatics, null);
    }

    /**
     * Builds a {@code toString} value through reflection.
     *
     * <p>
     * By default, accessing private fields requires permission to suppress access checks. When {@code "AbstractReflection.forceAccessible"} is
     * {@code false}, only public fields readable under normal Java access checks supply values. Unreadable fields are treated as null.
     * </p>
     *
     * <p>
     * If the {@code outputTransients} is {@code true}, transient fields will be output, otherwise they
     * are ignored, as they are likely derived fields, and not part of the value of the Object.
     * </p>
     *
     * <p>
     * If the {@code outputStatics} is {@code true}, static fields will be output, otherwise they are
     * ignored.
     * </p>
     *
     * <p>
     * Superclass fields will be appended up to and including the specified superclass. A null superclass is treated as
     * {@link Object}.
     * </p>
     *
     * <p>
     * If the style is {@code null}, the default {@link ToStringStyle} is used.
     * </p>
     *
     * @param <T>
     *            the type of the object
     * @param object
     *            the Object to be output
     * @param style
     *            the style of the {@code toString} to create, may be {@code null}
     * @param outputTransients
     *            whether to include transient fields
     * @param outputStatics
     *            whether to include static fields
     * @param excludeNullValues
     *            whether to exclude fields whose values are null
     * @param reflectUpToClass
     *            the superclass to reflect up to (inclusive), may be {@code null}
     * @return The String result
     * @throws IllegalArgumentException Thrown if the Object is {@code null}.
     * @see ToStringExclude
     * @see ToStringSummary
     * @since 3.6
     */
    public static <T> String toString(
            final T object, final ToStringStyle style, final boolean outputTransients,
            final boolean outputStatics, final boolean excludeNullValues, final Class<? super T> reflectUpToClass) {
        return new ReflectionToStringBuilder(object, style, null, reflectUpToClass, outputTransients, outputStatics, excludeNullValues)
                .toString();
    }

    /**
     * Builds a {@code toString} value through reflection.
     *
     * <p>
     * By default, accessing private fields requires permission to suppress access checks. When {@code "AbstractReflection.forceAccessible"} is
     * {@code false}, only public fields readable under normal Java access checks supply values. Unreadable fields are treated as null.
     * </p>
     *
     * <p>
     * If the {@code outputTransients} is {@code true}, transient fields will be output, otherwise they
     * are ignored, as they are likely derived fields, and not part of the value of the Object.
     * </p>
     *
     * <p>
     * If the {@code outputStatics} is {@code true}, static fields will be output, otherwise they are
     * ignored.
     * </p>
     *
     * <p>
     * Superclass fields will be appended up to and including the specified superclass. A null superclass is treated as
     * {@link Object}.
     * </p>
     *
     * <p>
     * If the style is {@code null}, the default {@link ToStringStyle} is used.
     * </p>
     *
     * @param <T>
     *            the type of the object
     * @param object
     *            the Object to be output
     * @param style
     *            the style of the {@code toString} to create, may be {@code null}
     * @param outputTransients
     *            whether to include transient fields
     * @param outputStatics
     *            whether to include static fields
     * @param reflectUpToClass
     *            the superclass to reflect up to (inclusive), may be {@code null}
     * @return The String result
     * @throws IllegalArgumentException Thrown if the Object is {@code null}.
     * @see ToStringExclude
     * @see ToStringSummary
     * @since 2.1
     */
    public static <T> String toString(
            final T object, final ToStringStyle style, final boolean outputTransients,
            final boolean outputStatics, final Class<? super T> reflectUpToClass) {
        return toString(object, style, outputTransients, outputStatics, false, reflectUpToClass);
    }

    /**
     * Builds a String for a toString method excluding the given field names.
     *
     * @param object
     *            The object to "toString".
     * @param excludeFieldNames
     *            The field names to exclude. Null excludes nothing.
     * @return The toString value.
     */
    public static String toStringExclude(final Object object, final Collection<String> excludeFieldNames) {
        return toStringFieldNames(object, toSortedFieldNames(excludeFieldNames), (builder, names) -> builder.excludeFieldNames = names);
    }

    /**
     * Builds a String for a toString method excluding the given field names.
     *
     * @param object
     *            The object to "toString".
     * @param excludeFieldNames
     *            The field names to exclude
     * @return The toString value.
     */
    public static String toStringExclude(final Object object, final String... excludeFieldNames) {
        return toStringFieldNames(object, excludeFieldNames, ReflectionToStringBuilder::setExcludeFieldNames);
    }

    /**
     * Formats the object using the supplied field names.
     *
     * <p>
     * Collection overloads copy and sort the names before the style's {@code appendStart} callback. Varargs overloads use the setters to do so afterward.
     * </p>
     *
     * @param object the object to format.
     * @param fieldNames the names to include or exclude, or {@code null}.
     * @param setter sets the field names on the builder.
     * @return the formatted object.
     */
    private static String toStringFieldNames(final Object object, final String[] fieldNames, final BiConsumer<ReflectionToStringBuilder, String[]> setter) {
        final ReflectionToStringBuilder builder = new ReflectionToStringBuilder(object);
        setter.accept(builder, fieldNames);
        return builder.toString();
    }

    /**
     * Builds a String for a toString method including the given field names.
     *
     * @param object
     *            The object to "toString".
     * @param includeFieldNames
     *            {@code null} or empty means all fields are included. All fields are included by default. This method will override the default behavior.
     * @return The toString value.
     * @since 3.13.0
     */
    public static String toStringInclude(final Object object, final Collection<String> includeFieldNames) {
        return toStringFieldNames(object, toSortedFieldNames(includeFieldNames), (builder, names) -> builder.includeFieldNames = names);
    }

    /**
     * Builds a String for a toString method including the given field names.
     *
     * @param object
     *            The object to "toString".
     * @param includeFieldNames
     *            The field names to include. {@code null} or empty means all fields are included. All fields are included by default. This method will override the default
     *             behavior.
     * @return The toString value.
     * @since 3.13.0
     */
    public static String toStringInclude(final Object object, final String... includeFieldNames) {
        return toStringFieldNames(object, includeFieldNames, ReflectionToStringBuilder::setIncludeFieldNames);
    }

    /**
     * Whether or not to append static fields.
     */
    private boolean appendStatics;

    /**
     * Whether or not to append transient fields.
     */
    private boolean appendTransients;

    /**
     * Buffer position after the style starts an array root, or {@code -1} for other roots.
     */
    @ToStringExclude
    private final transient int arrayContentStart = ObjectUtils.isArray(super.getObject()) ? super.getStringBuffer().length() : -1;

    /**
     * Whether or not to append fields that are null.
     */
    private boolean excludeNullValues;

    /**
     * Which field names to exclude from output. Intended for fields like {@code "password"}.
     *
     * @since 3.0 this is protected instead of private
     */
    protected String[] excludeFieldNames;

    /**
     * Field names that will be included in the output. All fields are included by default.
     *
     * @since 3.13.0
     */
    protected String[] includeFieldNames;

    /**
     * Whether the style wrote the complete root value, including its delimiters.
     */
    @ToStringExclude
    private transient boolean rootValueWritten;

    /**
     * The last super class to stop appending fields for.
     */
    private Class<?> upToClass;

    /**
     * Constructs a new instance.
     *
     * <p>
     * This constructor outputs using the default style set with {@code setDefaultStyle}.
     * </p>
     *
     * @param object
     *            the Object to build a {@code toString} for, must not be {@code null}
     */
    public ReflectionToStringBuilder(final Object object) {
        super(object);
    }

    /**
     * Constructs a new instance.
     *
     * <p>
     * If the style is {@code null}, the default style is used.
     * </p>
     *
     * @param object
     *            the Object to build a {@code toString} for, must not be {@code null}
     * @param style
     *            the style of the {@code toString} to create, may be {@code null}
     */
    public ReflectionToStringBuilder(final Object object, final ToStringStyle style) {
        super(object, style);
    }

    /**
     * Constructs a new instance.
     *
     * <p>
     * If the style is {@code null}, the default style is used.
     * </p>
     *
     * <p>
     * If the buffer is {@code null}, a new one is created.
     * </p>
     *
     * @param object
     *            the Object to build a {@code toString} for
     * @param style
     *            the style of the {@code toString} to create, may be {@code null}
     * @param buffer
     *            the {@link StringBuffer} to populate, may be {@code null}
     */
    public ReflectionToStringBuilder(final Object object, final ToStringStyle style, final StringBuffer buffer) {
        super(object, style, buffer);
    }

    /**
     * Constructs a new instance.
     *
     * @param <T>
     *            the type of the object
     * @param object
     *            the Object to build a {@code toString} for
     * @param style
     *            the style of the {@code toString} to create, may be {@code null}
     * @param buffer
     *            the {@link StringBuffer} to populate, may be {@code null}
     * @param reflectUpToClass
     *            the superclass to reflect up to (inclusive), may be {@code null}
     * @param outputTransients
     *            whether to include transient fields
     * @param outputStatics
     *            whether to include static fields
     * @since 2.1
     */
    public <T> ReflectionToStringBuilder(
            final T object, final ToStringStyle style, final StringBuffer buffer,
            final Class<? super T> reflectUpToClass, final boolean outputTransients, final boolean outputStatics) {
        this(object, style, buffer, reflectUpToClass, outputTransients, outputStatics, null, ToStringStyle.saveTraversal(buffer));
    }

    /**
     * Constructs a new instance.
     *
     * @param <T>
     *            the type of the object
     * @param object
     *            the Object to build a {@code toString} for
     * @param style
     *            the style of the {@code toString} to create, may be {@code null}
     * @param buffer
     *            the {@link StringBuffer} to populate, may be {@code null}
     * @param reflectUpToClass
     *            the superclass to reflect up to (inclusive), may be {@code null}
     * @param outputTransients
     *            whether to include transient fields
     * @param outputStatics
     *            whether to include static fields
     * @param excludeNullValues
     *            whether to exclude fields who value is null
     * @since 3.6
     */
    public <T> ReflectionToStringBuilder(
            final T object, final ToStringStyle style, final StringBuffer buffer,
            final Class<? super T> reflectUpToClass, final boolean outputTransients, final boolean outputStatics,
            final boolean excludeNullValues) {
        this(object, style, buffer, reflectUpToClass, outputTransients, outputStatics, excludeNullValues, ToStringStyle.saveTraversal(buffer));
    }

    /**
     * Applies the constructor settings in order and releases the output if a setter fails.
     *
     * @param object the object being formatted.
     * @param style the style to use, or {@code null} for the default.
     * @param buffer the output buffer, or {@code null} to create one.
     * @param reflectUpToClass the last superclass to include.
     * @param outputTransients whether to include transient fields.
     * @param outputStatics whether to include static fields.
     * @param excludeNullValues whether to exclude null values, or {@code null} to skip the setter.
     * @param restoreTraversal restores earlier visits on failure, or {@code null} for a new traversal.
     */
    private ReflectionToStringBuilder(final Object object, final ToStringStyle style, final StringBuffer buffer, final Class<?> reflectUpToClass,
            final boolean outputTransients, final boolean outputStatics, final Boolean excludeNullValues, final Runnable restoreTraversal) {
        super(object, style, buffer);
        configure(restoreTraversal, () -> {
            setUpToClass(reflectUpToClass);
            setAppendTransients(outputTransients);
            setAppendStatics(outputStatics);
            if (excludeNullValues != null) {
                setExcludeNullValues(excludeNullValues);
            }
        });
    }

    /**
     * Returns whether or not to append the given {@link Field}.
     * <ul>
     * <li>Transient fields are appended only if {@link #isAppendTransients()} returns {@code true}.</li>
     * <li>Static fields are appended only if {@link #isAppendStatics()} returns {@code true}.</li>
     * <li>Inner class fields are not appended.</li>
     * </ul>
     *
     * @param field
     *            The Field to test.
     * @return Whether or not to append the given {@link Field}.
     */
    protected boolean accept(final Field field) {
        if (!acceptField(field, this, ReflectionToStringBuilder::isAppendTransients, ReflectionToStringBuilder::isAppendStatics)
                || containsFieldName(excludeFieldNames, field)) {
            return false;
        }
        if (ArrayUtils.isNotEmpty(includeFieldNames)) {
            return containsFieldName(includeFieldNames, field);
        }
        return !field.isAnnotationPresent(ToStringExclude.class);
    }

    /**
     * Appends the fields and values defined by the given object of the given Class.
     *
     * <p>
     * If a cycle is detected as an object is &quot;toString()'ed&quot;, such an object is rendered as if
     * {@code Object.toString()} had been called and not implemented by the object.
     * </p>
     *
     * @param clazz
     *            The class of object parameter
     */
    protected void appendFieldsIn(final Class<?> clazz) {
        if (clazz.isArray()) {
            if (!rootValueWritten) {
                reflectionAppendArray(getObject());
            }
            return;
        }
        for (final Field field : getSortedDeclaredFields(clazz)) {
            final String fieldName = field.getName();
            if (accept(field)) {
                Object fieldValue = null;
                if (prepareField(field)) {
                    try {
                        fieldValue = getValue(field);
                    } catch (final IllegalAccessException e) {
                        if (isForceAccessible()) {
                            throw new IllegalStateException(e);
                        }
                    }
                }
                if (!excludeNullValues || fieldValue != null) {
                    this.append(fieldName, fieldValue, !field.isAnnotationPresent(ToStringSummary.class));
                }
            }
        }
    }

    /**
     * Gets the field names to exclude.
     *
     * @return A copy of the field names to exclude, or {@code null} if the filter is unset.
     */
    public String[] getExcludeFieldNames() {
        return ArrayUtils.clone(excludeFieldNames);
    }

    /**
     * Gets the field names to include.
     *
     * @return A copy of the field names to include, or {@code null} if the filter is unset.
     * @since 3.13.0
     */
    public String[] getIncludeFieldNames() {
        return ArrayUtils.clone(includeFieldNames);
    }

    /**
     * Gets the last super class to stop appending fields for.
     *
     * @return The last super class to stop appending fields for.
     */
    public Class<?> getUpToClass() {
        return this.upToClass;
    }

    /**
     * Gets the field value using {@code java.lang.reflect.Field.get(Object)}.
     *
     * @param field
     *            The Field to query.
     * @return The Object from the given Field.
     * @throws IllegalArgumentException Thrown as described in {@link java.lang.reflect.Field#get(Object)}.
     * @throws IllegalAccessException Thrown as described in {@link java.lang.reflect.Field#get(Object)}.
     * @see java.lang.reflect.Field#get(Object)
     */
    protected Object getValue(final Field field) throws IllegalAccessException {
        return field.get(getObject());
    }

    /**
     * Tests whether or not to append static fields.
     *
     * @return Whether or not to append static fields.
     * @since 2.1
     */
    public boolean isAppendStatics() {
        return this.appendStatics;
    }

    /**
     * Tests whether or not to append transient fields.
     *
     * @return Whether or not to append transient fields.
     */
    public boolean isAppendTransients() {
        return this.appendTransients;
    }

    /**
     * Tests whether or not to append fields whose values are null.
     *
     * @return Whether or not to append fields whose values are null.
     * @since 3.6
     */
    public boolean isExcludeNullValues() {
        return this.excludeNullValues;
    }

    /**
     * Appends a primitive or object array to the {@code toString}.
     *
     * <p>
     * If the style writes the array as a complete root value, {@link #toString()} does not append it again.
     * </p>
     *
     * @param array
     *            the array to add to the {@code toString}
     * @return {@code this} instance.
     */
    public ReflectionToStringBuilder reflectionAppendArray(final Object array) {
        appenTraversal(() -> {
            final ToStringStyle style = getStyle();
            final StringBuffer buffer = getStringBuffer();
            if (isRootOutput(style, buffer, array) && buffer.length() == arrayContentStart) {
                rootValueWritten = style.appendRootArray(buffer, array);
            } else {
                style.appendReflectedArray(buffer, array);
            }
        });
        return this;
    }

    /**
     * Sets whether or not to append static fields.
     *
     * @param appendStatics
     *            Whether or not to append static fields.
     * @since 2.1
     */
    public void setAppendStatics(final boolean appendStatics) {
        this.appendStatics = appendStatics;
    }

    /**
     * Sets whether or not to append transient fields.
     *
     * @param appendTransients
     *            Whether or not to append transient fields.
     */
    public void setAppendTransients(final boolean appendTransients) {
        this.appendTransients = appendTransients;
    }

    /**
     * Sets the field names to exclude.
     *
     * @param excludeFieldNamesParam
     *            The excludeFieldNames to excluding from toString or {@code null}.
     * @return {@code this}
     */
    public ReflectionToStringBuilder setExcludeFieldNames(final String... excludeFieldNamesParam) {
        this.excludeFieldNames = toSortedFieldNames(excludeFieldNamesParam);
        return this;
    }

    /**
     * Sets whether or not to append fields whose values are null.
     *
     * @param excludeNullValues
     *            Whether or not to append fields whose values are null.
     * @since 3.6
     */
    public void setExcludeNullValues(final boolean excludeNullValues) {
        this.excludeNullValues = excludeNullValues;
    }

    /**
     * Sets the field names to include. {@code null} or empty means all fields are included. All fields are included by default. This method will override the default behavior.
     *
     * @param includeFieldNamesParam
     *            The includeFieldNames that must be on toString or {@code null}.
     * @return {@code this}
     * @since 3.13.0
     */
    public ReflectionToStringBuilder setIncludeFieldNames(final String... includeFieldNamesParam) {
        this.includeFieldNames = toSortedFieldNames(includeFieldNamesParam);
        return this;
    }

    /**
     * Sets the last super class to stop appending fields for.
     *
     * @param clazz
     *            The last super class to stop appending fields for.
     */
    public void setUpToClass(final Class<?> clazz) {
        if (clazz != null) {
            final Object object = getObject();
            if (object != null && !clazz.isInstance(object)) {
                throw new IllegalArgumentException("Specified class is not a superclass of the object");
            }
        }
        this.upToClass = clazz;
    }

    /**
     * Gets the String built by this builder.
     *
     * <p>
     * If the object is {@code null}, this method returns the style's null text without modifying the buffer.
     * </p>
     *
     * @return The built string.
     */
    @Override
    public String toString() {
        return completeTraversal(() -> {
            if (getObject() == null) {
                return getStyle().getNullText();
            }
            validate();
            Class<?> clazz = getObject().getClass();
            do {
                appendFieldsIn(clazz);
                // Consult the overridable limit only when there is a superclass to visit.
                clazz = clazz == Object.class ? null : nextSuperclass(clazz, getUpToClass());
            } while (clazz != null);
            return rootValueWritten ? toStringRootValue() : toStringInTraversal();
        });
    }

    /**
     * Validates that include and exclude names do not intersect.
     */
    private void validate() {
        if (ArrayUtils.containsAny(this.excludeFieldNames, (Object[]) this.includeFieldNames)) {
            throw new IllegalStateException("includeFieldNames and excludeFieldNames must not intersect");
        }
    }

}
