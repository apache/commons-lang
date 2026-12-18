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

import org.apache.commons.lang3.builder.ToStringStyleTest.Person;
import org.junit.jupiter.api.Test;

/**
 * Tests {@link ToStringStyle#NO_FIELD_NAMES_STYLE}.
 */
class NoFieldNamesToStringStyleTest extends AbstractToStringStyleTest {

    NoFieldNamesToStringStyleTest() {
        super(ToStringStyle.NO_FIELD_NAMES_STYLE, expectedIdentity(BASE));
    }

    @Override
    String expectedFieldLabel(final String name) {
        return "";
    }

    @Test
    void testPerson() {
        final Person p = new Person();
        p.name = "Ron Paul";
        p.age = 72;
        p.smoker = false;
        assertEquals(expectedIdentity(p) + "[Ron Paul,72,false]",
                new ToStringBuilder(p).append("name", p.name).append("age", p.age).append("smoker", p.smoker).toString());
    }
}
