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

import org.apache.commons.lang3.StringUtils;

/**
 * Works with {@link ToStringBuilder} to create a "deep" {@code toString}.
 * But instead a single line like the {@link RecursiveToStringStyle} this creates a multiline String
 * similar to the {@link ToStringStyle#MULTI_LINE_STYLE}.
 *
 * <p>
 * To use this class write code as follows:
 * </p>
 *
 * <pre>
 * public class Job {
 *   String title;
 *   ...
 * }
 *
 * public class Person {
 *   String name;
 *   int age;
 *   boolean smoker;
 *   Job job;
 *
 *   ...
 *
 *   public String toString() {
 *     return new ReflectionToStringBuilder(this, new MultilineRecursiveToStringStyle()).toString();
 *   }
 * }
 * </pre>
 *
 * <p>
 * This will produce a toString of the format:<br>
 * {@code Person@7f54[ <br>
 * &nbsp; name=Stephen, <br>
 * &nbsp; age=29, <br>
 * &nbsp; smokealse, <br>
 * &nbsp; job=Job@43cd2[ <br>
 * &nbsp; &nbsp; title=Manager <br>
 * &nbsp;  ] <br>
 * ]
 * }
 * </p>
 *
 * @since 3.4
 */
public class MultilineRecursiveToStringStyle extends RecursiveToStringStyle {

    /**
     * Required for serialization support.
     *
     * @see java.io.Serializable
     */
    private static final long serialVersionUID = 1L;

    /** Indenting of inner lines. */
    private static final int INDENT = 2;

    /** Current indenting. */
    private int spaces = INDENT;

    /**
     * Constructs a new instance.
     */
    public MultilineRecursiveToStringStyle() {
        resetIndent();
    }

    @Override
    protected void appendDetail(final StringBuffer buffer, final String fieldName, final boolean[] array) {
        withIndent(() -> super.appendDetail(buffer, fieldName, array));
    }

    @Override
    protected void appendDetail(final StringBuffer buffer, final String fieldName, final byte[] array) {
        withIndent(() -> super.appendDetail(buffer, fieldName, array));
    }

    @Override
    protected void appendDetail(final StringBuffer buffer, final String fieldName, final char[] array) {
        withIndent(() -> super.appendDetail(buffer, fieldName, array));
    }

    @Override
    protected void appendDetail(final StringBuffer buffer, final String fieldName, final double[] array) {
        withIndent(() -> super.appendDetail(buffer, fieldName, array));
    }

    @Override
    protected void appendDetail(final StringBuffer buffer, final String fieldName, final float[] array) {
        withIndent(() -> super.appendDetail(buffer, fieldName, array));
    }

    @Override
    protected void appendDetail(final StringBuffer buffer, final String fieldName, final int[] array) {
        withIndent(() -> super.appendDetail(buffer, fieldName, array));
    }

    @Override
    protected void appendDetail(final StringBuffer buffer, final String fieldName, final long[] array) {
        withIndent(() -> super.appendDetail(buffer, fieldName, array));
    }

    /**
     * {@inheritDoc}
     *
     * <p>
     * If {@code value} is {@code null}, appends the literal {@code "null"}.
     * </p>
     *
     * @param value The value to add to the {@code toString}, may be {@code null}.
     */
    @Override
    public void appendDetail(final StringBuffer buffer, final String fieldName, final Object value) {
        if (value != null && accept(value.getClass())) {
            withIndent(() -> buffer.append(ReflectionToStringBuilder.toString(value, this)));
        } else {
            super.appendDetail(buffer, fieldName, value);
        }
    }

    @Override
    protected void appendDetail(final StringBuffer buffer, final String fieldName, final Object[] array) {
        withIndent(() -> super.appendDetail(buffer, fieldName, array));
    }

    @Override
    protected void appendDetail(final StringBuffer buffer, final String fieldName, final short[] array) {
        withIndent(() -> super.appendDetail(buffer, fieldName, array));
    }

    @Override
    protected void reflectionAppendArrayDetail(final StringBuffer buffer, final String fieldName, final Object array) {
        withIndent(() -> super.reflectionAppendArrayDetail(buffer, fieldName, array));
    }

    /**
     * Resets the fields responsible for the line breaks and indenting.
     * Must be invoked after changing the {@link #spaces} value.
     */
    private void resetIndent() {
        final String indent = System.lineSeparator() + StringUtils.repeat(' ', spaces);
        final String parentIndent = System.lineSeparator() + StringUtils.repeat(' ', spaces - INDENT);
        final String separator = "," + indent;
        setArrayStart("{" + indent);
        setArraySeparator(separator);
        setArrayEnd(parentIndent + "}");

        setContentStart("[" + indent);
        setFieldSeparator(separator);
        setContentEnd(parentIndent + "]");
    }

    /**
     * Runs the action one indentation level deeper and restores the previous indentation even if the action fails.
     *
     * @param action the action that appends the nested content.
     */
    private void withIndent(final Runnable action) {
        spaces += INDENT;
        try {
            resetIndent();
            action.run();
        } finally {
            spaces -= INDENT;
            resetIndent();
        }
    }

}
