/*
 * Licensed to the Apache Software Foundation (ASF) under one or more
 * contributor license agreements.  See the NOTICE file distributed with
 * this work for additional information regarding copyright ownership.
 * The ASF licenses this file to You under the Apache License, Version 2.0
 * (the "License"); you may not use this file except in compliance with
 * the License.  You may obtain a copy of the License at
 *
 * http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package org.apache.commons.lang3.arch;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertSame;
import static org.junit.jupiter.api.Assertions.assertTrue;

import org.apache.commons.lang3.AbstractLangTest;
import org.apache.commons.lang3.arch.Processor.Arch;
import org.apache.commons.lang3.arch.Processor.Type;
import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.EnumSource;

class ProcessorTest extends AbstractLangTest {

    @Test
    void testConstructorNullArch() {
        final Processor processor = new Processor(null, Type.X86);
        assertSame(Arch.UNKNOWN, processor.getArch());
        assertSame(Type.X86, processor.getType());
        assertEquals("x86 Unknown", processor.toString());
    }

    @Test
    void testConstructorNullArchAndType() {
        final Processor processor = new Processor(null, null);
        assertSame(Arch.UNKNOWN, processor.getArch());
        assertSame(Type.UNKNOWN, processor.getType());
        assertEquals("Unknown Unknown", processor.toString());
    }

    @Test
    void testConstructorNullType() {
        final Processor processor = new Processor(Arch.BIT_64, null);
        assertSame(Arch.BIT_64, processor.getArch());
        assertSame(Type.UNKNOWN, processor.getType());
        assertEquals("Unknown 64-bit", processor.toString());
    }

    @Test
    void testIs32Bit() {
        Processor processor = new Processor(Arch.BIT_32, Type.X86);
        assertTrue(processor.is32Bit());
        processor = new Processor(Arch.BIT_64, Type.X86);
        assertFalse(processor.is32Bit());
    }

    @Test
    void testIs64Bit() {
        Processor processor = new Processor(Arch.BIT_64, Type.X86);
        assertTrue(processor.is64Bit());
        processor = new Processor(Arch.BIT_32, Type.X86);
        assertFalse(processor.is64Bit());
    }

    @Test
    void testIsAarch64() {
        Processor processor = new Processor(Arch.BIT_64, Type.AARCH_64);
        assertTrue(processor.isAarch64());
        processor = new Processor(Arch.BIT_64, Type.X86);
        assertFalse(processor.isAarch64());
    }

    @Test
    void testIsIA64() {
        Processor processor = new Processor(Arch.BIT_64, Type.IA_64);
        assertTrue(processor.isIA64());
        processor = new Processor(Arch.BIT_64, Type.X86);
        assertFalse(processor.isIA64());
    }

    @Test
    void testIsPPC() {
        Processor processor = new Processor(Arch.BIT_64, Type.PPC);
        assertTrue(processor.isPPC());
        processor = new Processor(Arch.BIT_64, Type.X86);
        assertFalse(processor.isPPC());
    }

    @Test
    void testIsRISCV() {
        Processor processor = new Processor(Arch.BIT_64, Type.RISC_V);
        assertTrue(processor.isRISCV());
        processor = new Processor(Arch.BIT_64, Type.X86);
        assertFalse(processor.isRISCV());
    }

    @Test
    void testIsX86() {
        Processor processor = new Processor(Arch.BIT_32, Type.X86);
        assertTrue(processor.isX86());
        processor = new Processor(Arch.BIT_64, Type.AARCH_64);
        assertFalse(processor.isX86());
    }

    @ParameterizedTest
    @EnumSource(Type.class)
    void testProcessorTypePredicates(final Type type) {
        final Processor processor = new Processor(Arch.UNKNOWN, type);
        assertEquals(type == Type.ARM, processor.isArm());
        assertEquals(type == Type.LOONGARCH, processor.isLoongArch());
        assertEquals(type == Type.MIPS, processor.isMips());
        assertEquals(type == Type.S390, processor.isS390());
        assertEquals(type == Type.SPARC, processor.isSparc());
    }

    @Test
    void testToString() {
        assertEquals("x86 64-bit", new Processor(Arch.BIT_64, Type.X86).toString());
    }

    @Test
    void testUnknownArchAndType() {
        final Processor processor = new Processor(Arch.UNKNOWN, Type.UNKNOWN);
        assertFalse(processor.is32Bit());
        assertFalse(processor.is64Bit());
        assertFalse(processor.isAarch64());
        assertFalse(processor.isIA64());
        assertFalse(processor.isPPC());
        assertFalse(processor.isRISCV());
        assertFalse(processor.isX86());
    }
}
