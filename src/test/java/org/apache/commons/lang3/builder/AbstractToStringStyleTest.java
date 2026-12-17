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

import static org.junit.jupiter.api.Assertions.assertEquals;

import java.util.Arrays;
import java.util.Collections;

import org.apache.commons.lang3.AbstractLangTest;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

/**
 * Tests styles that differ only in the prefix before the field list.
 */
abstract class AbstractToStringStyleTest extends AbstractLangTest {

    /**
     * The object formatted by the shared tests.
     */
    static final Integer BASE = Integer.valueOf(5);

    private final String prefix;
    private final ToStringStyle style;

    /**
     * Constructs the tests for a style and its expected prefix.
     *
     * @param style the style to test.
     * @param prefix the expected prefix for {@link #BASE}.
     */
    AbstractToStringStyleTest(final ToStringStyle style, final String prefix) {
        this.style = style;
        this.prefix = prefix;
    }

    @BeforeEach
    public void setUp() {
        ToStringBuilder.setDefaultStyle(style);
    }

    @AfterEach
    public void tearDown() {
        ToStringBuilder.setDefaultStyle(ToStringStyle.DEFAULT_STYLE);
    }

    @Test
    void testAppendSuper() {
        assertEquals(prefix + "[]", new ToStringBuilder(BASE).appendSuper("Integer@8888[]").toString());
        assertEquals(prefix + "[<null>]", new ToStringBuilder(BASE).appendSuper("Integer@8888[<null>]").toString());

        assertEquals(prefix + "[a=hello]", new ToStringBuilder(BASE).appendSuper("Integer@8888[]").append("a", "hello").toString());
        assertEquals(prefix + "[<null>,a=hello]", new ToStringBuilder(BASE).appendSuper("Integer@8888[<null>]").append("a", "hello").toString());
        assertEquals(prefix + "[a=hello]", new ToStringBuilder(BASE).appendSuper(null).append("a", "hello").toString());
    }

    @Test
    void testArray() {
        final Integer i3 = Integer.valueOf(3);
        final Integer i4 = Integer.valueOf(4);
        assertEquals(prefix + "[a=<size=0>]", new ToStringBuilder(BASE).append("a", (Object) new Integer[0], false).toString());
        assertEquals(prefix + "[a={}]", new ToStringBuilder(BASE).append("a", (Object) new Integer[0], true).toString());
        assertEquals(prefix + "[a=<size=1>]", new ToStringBuilder(BASE).append("a", (Object) new Integer[] {i3}, false).toString());
        assertEquals(prefix + "[a={3}]", new ToStringBuilder(BASE).append("a", (Object) new Integer[] {i3}, true).toString());
        assertEquals(prefix + "[a=<size=2>]", new ToStringBuilder(BASE).append("a", (Object) new Integer[] {i3, i4}, false).toString());
        assertEquals(prefix + "[a={3,4}]", new ToStringBuilder(BASE).append("a", (Object) new Integer[] {i3, i4}, true).toString());
    }

    @Test
    void testBlank() {
        assertEquals(prefix + "[]", new ToStringBuilder(BASE).toString());
    }

    @Test
    void testCollection() {
        final Integer i3 = Integer.valueOf(3);
        final Integer i4 = Integer.valueOf(4);
        assertEquals(prefix + "[a=<size=0>]", new ToStringBuilder(BASE).append("a", Collections.emptyList(), false).toString());
        assertEquals(prefix + "[a=[]]", new ToStringBuilder(BASE).append("a", Collections.emptyList(), true).toString());
        assertEquals(prefix + "[a=<size=1>]", new ToStringBuilder(BASE).append("a", Collections.singletonList(i3), false).toString());
        assertEquals(prefix + "[a=[3]]", new ToStringBuilder(BASE).append("a", Collections.singletonList(i3), true).toString());
        assertEquals(prefix + "[a=<size=2>]", new ToStringBuilder(BASE).append("a", Arrays.asList(i3, i4), false).toString());
        assertEquals(prefix + "[a=[3, 4]]", new ToStringBuilder(BASE).append("a", Arrays.asList(i3, i4), true).toString());
    }

    @Test
    void testLong() {
        assertEquals(prefix + "[3]", new ToStringBuilder(BASE).append(3L).toString());
        assertEquals(prefix + "[a=3]", new ToStringBuilder(BASE).append("a", 3L).toString());
        assertEquals(prefix + "[a=3,b=4]", new ToStringBuilder(BASE).append("a", 3L).append("b", 4L).toString());
    }

    @Test
    void testLongArray() {
        long[] array = {1, 2, -3, 4};
        assertEquals(prefix + "[{1,2,-3,4}]", new ToStringBuilder(BASE).append(array).toString());
        assertEquals(prefix + "[{1,2,-3,4}]", new ToStringBuilder(BASE).append((Object) array).toString());
        array = null;
        assertEquals(prefix + "[<null>]", new ToStringBuilder(BASE).append(array).toString());
        assertEquals(prefix + "[<null>]", new ToStringBuilder(BASE).append((Object) array).toString());
    }

    @Test
    void testLongArrayArray() {
        long[][] array = {{1, 2}, null, {5}};
        assertEquals(prefix + "[{{1,2},<null>,{5}}]", new ToStringBuilder(BASE).append(array).toString());
        assertEquals(prefix + "[{{1,2},<null>,{5}}]", new ToStringBuilder(BASE).append((Object) array).toString());
        array = null;
        assertEquals(prefix + "[<null>]", new ToStringBuilder(BASE).append(array).toString());
        assertEquals(prefix + "[<null>]", new ToStringBuilder(BASE).append((Object) array).toString());
    }

    @Test
    void testMap() {
        assertEquals(prefix + "[a=<size=0>]", new ToStringBuilder(BASE).append("a", Collections.emptyMap(), false).toString());
        assertEquals(prefix + "[a={}]", new ToStringBuilder(BASE).append("a", Collections.emptyMap(), true).toString());
        assertEquals(prefix + "[a=<size=1>]", new ToStringBuilder(BASE).append("a", Collections.singletonMap("k", "v"), false).toString());
        assertEquals(prefix + "[a={k=v}]", new ToStringBuilder(BASE).append("a", Collections.singletonMap("k", "v"), true).toString());
    }

    @Test
    void testObject() {
        final Integer i3 = Integer.valueOf(3);
        final Integer i4 = Integer.valueOf(4);
        assertEquals(prefix + "[<null>]", new ToStringBuilder(BASE).append((Object) null).toString());
        assertEquals(prefix + "[3]", new ToStringBuilder(BASE).append(i3).toString());
        assertEquals(prefix + "[a=<null>]", new ToStringBuilder(BASE).append("a", (Object) null).toString());
        assertEquals(prefix + "[a=3]", new ToStringBuilder(BASE).append("a", i3).toString());
        assertEquals(prefix + "[a=3,b=4]", new ToStringBuilder(BASE).append("a", i3).append("b", i4).toString());
        assertEquals(prefix + "[a=<Integer>]", new ToStringBuilder(BASE).append("a", i3, false).toString());
    }

    @Test
    void testObjectArray() {
        Object[] array = {null, BASE, new int[] {3, 6}};
        assertEquals(prefix + "[{<null>,5,{3,6}}]", new ToStringBuilder(BASE).append(array).toString());
        assertEquals(prefix + "[{<null>,5,{3,6}}]", new ToStringBuilder(BASE).append((Object) array).toString());
        array = null;
        assertEquals(prefix + "[<null>]", new ToStringBuilder(BASE).append(array).toString());
        assertEquals(prefix + "[<null>]", new ToStringBuilder(BASE).append((Object) array).toString());
    }
}
