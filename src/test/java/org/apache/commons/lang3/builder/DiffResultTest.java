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

import static org.apache.commons.lang3.LangAssertions.assertNullPointerException;
import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertIterableEquals;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertThrows;

import java.util.List;

import org.apache.commons.lang3.AbstractLangTest;
import org.junit.jupiter.api.Test;

/**
 * Tests {@link DiffResult}.
 */
class DiffResultTest extends AbstractLangTest {

    private static final class EmptyClass {
        // empty
    }

    private static final class SimpleClass implements Diffable<SimpleClass> {
        static String getFieldName() {
            return "booleanField";
        }

        private final boolean booleanField;

        SimpleClass(final boolean booleanField) {
            this.booleanField = booleanField;
        }

        @Override
        public DiffResult<SimpleClass> diff(final SimpleClass obj) {
            return DiffBuilder.<SimpleClass>builder().setLeft(this).setRight(obj).setStyle(SHORT_STYLE).build()
                    .append(getFieldName(), booleanField, obj.booleanField).build();
        }
    }

    private static final ToStringStyle SHORT_STYLE = ToStringStyle.SHORT_PREFIX_STYLE;

    private static final SimpleClass SIMPLE_FALSE = new SimpleClass(false);

    private static final SimpleClass SIMPLE_TRUE = new SimpleClass(true);

    private final DiffResult<SimpleClass> simpleResult = SIMPLE_TRUE.diff(SIMPLE_FALSE);

    @Test
    void testDefaultStyle() {
        final DiffResult<SimpleClass> diffResult = new DiffResult<>(SIMPLE_TRUE, SIMPLE_FALSE, simpleResult.getDiffs(), ToStringStyle.DEFAULT_STYLE,
                DiffBuilder.TO_STRING_FORMAT);
        assertEquals(ToStringStyle.DEFAULT_STYLE, diffResult.getToStringStyle());
    }

    @Test
    void testIterator() {
        final List<Diff<?>> diffs = simpleResult.getDiffs();
        assertEquals(1, diffs.size());
        assertIterableEquals(diffs, simpleResult);
    }

    @Test
    void testLeftAndRightGetters() {
        assertSame(SIMPLE_TRUE, simpleResult.getLeft());
        assertSame(SIMPLE_FALSE, simpleResult.getRight());
    }

    @Test
    void testListIsNonModifiable() {
        final List<Diff<?>> diffs = simpleResult.getDiffs();
        assertEquals(1, simpleResult.getNumberOfDiffs());
        assertThrows(UnsupportedOperationException.class, () -> diffs.remove(0));
    }

    @Test
    void testNoDifferencesString() {
        assertEquals(DiffResult.OBJECTS_SAME_STRING, SIMPLE_TRUE.diff(SIMPLE_TRUE).toString());
    }

    @Test
    void testNullLhs() {
        assertNullPointerException(() -> new DiffResult<>(null, SIMPLE_FALSE, simpleResult.getDiffs(), SHORT_STYLE, DiffBuilder.TO_STRING_FORMAT));
    }

    @Test
    void testNullList() {
        assertNullPointerException(() -> new DiffResult<>(SIMPLE_TRUE, SIMPLE_FALSE, null, SHORT_STYLE, DiffBuilder.TO_STRING_FORMAT));
    }

    @Test
    void testNullRhs() {
        assertNullPointerException(() -> new DiffResult<>(SIMPLE_TRUE, null, simpleResult.getDiffs(), SHORT_STYLE, DiffBuilder.TO_STRING_FORMAT));
    }

    @Test
    void testToStringFormat() {
        // @formatter:off
        final DiffResult<EmptyClass> result = DiffBuilder.<EmptyClass>builder()
                .setLeft(new EmptyClass())
                .setRight(new EmptyClass())
                .setStyle(ToStringStyle.SHORT_PREFIX_STYLE)
                .setToStringFormat("%s <> %s")
                .build()
                .append("test", false, true)
                .build();
        // @formatter:on
        assertEquals("DiffResultTest.EmptyClass[test=false] <> DiffResultTest.EmptyClass[test=true]", result.toString());
    }

    @Test
    void testToStringOutput() {
        // @formatter:off
        final DiffResult<EmptyClass> result = DiffBuilder.<EmptyClass>builder()
                .setLeft(new EmptyClass())
                .setRight(new EmptyClass())
                .setStyle(ToStringStyle.SHORT_PREFIX_STYLE)
                .build()
                .append("test", false, true)
                .build();
        // @formatter:on
        assertEquals("DiffResultTest.EmptyClass[test=false] differs from DiffResultTest.EmptyClass[test=true]", result.toString());
    }

    @Test
    void testToStringSpecifyStyleOutput() {
        final DiffResult<SimpleClass> result = SIMPLE_FALSE.diff(SIMPLE_TRUE);
        assertEquals(result.getToStringStyle(), SHORT_STYLE);

        // @formatter:off
        final String lhsString = new ToStringBuilder(SIMPLE_FALSE, ToStringStyle.MULTI_LINE_STYLE)
                .append(SimpleClass.getFieldName(), SIMPLE_FALSE.booleanField)
                .build();

        final String rhsString = new ToStringBuilder(SIMPLE_TRUE, ToStringStyle.MULTI_LINE_STYLE)
                .append(SimpleClass.getFieldName(), SIMPLE_TRUE.booleanField)
                .build();
        // @formatter:on

        assertEquals(String.format("%s differs from %s", lhsString, rhsString), result.toString(ToStringStyle.MULTI_LINE_STYLE));
    }
}
