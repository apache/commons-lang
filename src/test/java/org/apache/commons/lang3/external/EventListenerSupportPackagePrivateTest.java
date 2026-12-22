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
package org.apache.commons.lang3.external;

import static org.junit.jupiter.api.Assertions.assertEquals;

import java.util.ArrayList;
import java.util.EventListener;
import java.util.List;

import org.apache.commons.lang3.event.EventListenerSupport;
import org.junit.jupiter.api.Test;

/**
 * A package-private listener interface declared outside the {@code org.apache.commons.lang3.event} package.
 */
interface PackagePrivateListener extends EventListener {

    void event(String message);
}

/**
 * Tests {@link EventListenerSupport} with a package-private listener interface.
 */
class EventListenerSupportPackagePrivateTest {

    @Test
    void testFirePackagePrivateListenerInterface() {
        final EventListenerSupport<PackagePrivateListener> support = EventListenerSupport.create(PackagePrivateListener.class);
        final List<String> calls = new ArrayList<>();
        support.addListener(calls::add);
        support.addListener(message -> calls.add(message + " again"));
        support.fire().event("hello");
        assertEquals(List.of("hello", "hello again"), calls);
    }
}
