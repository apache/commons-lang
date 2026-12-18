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

import static org.junit.jupiter.api.Assertions.assertTrue;

import java.util.List;

import org.junit.jupiter.api.Disabled;

/**
 * Tests {@link ReflectionToStringBuilder} while another worker removes elements from the collection.
 */
@Disabled("Rendering a collection during concurrent modification can fail (LANG-762).")
class ReflectionToStringBuilderConcurrencyTest extends AbstractToStringConcurrencyTest {

    @Override
    void testConcurrency(final CollectionHolder holder) throws InterruptedException {
        final List<Integer> list = holder.collection;
        final Runnable render = renderTask(() -> ReflectionToStringBuilder.toString(holder));
        runConcurrently(render, () -> {
            for (int i = list.size(); i > 0; i--) {
                list.remove(list.get(0));
            }
        });
        assertTrue(list.isEmpty());
    }
}
