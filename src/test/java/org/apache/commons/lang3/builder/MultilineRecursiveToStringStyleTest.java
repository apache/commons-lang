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
import static org.junit.jupiter.api.Assertions.assertThrows;

import java.util.ArrayList;
import java.util.LinkedHashMap;
import java.util.List;
import java.util.Map;
import java.util.function.Consumer;
import java.util.stream.Stream;

import org.junit.jupiter.api.Test;
import org.junit.jupiter.params.ParameterizedTest;
import org.junit.jupiter.params.provider.Arguments;
import org.junit.jupiter.params.provider.MethodSource;

/**
 * Tests {@link MultilineRecursiveToStringStyle}.
 */
class MultilineRecursiveToStringStyleTest extends AbstractBuilderTest {

    static class Account {
        Customer owner;
        List<Transaction> transactions = new ArrayList<>();

        public double getBalance() {
            double balance = 0;
            for (final Transaction tx : transactions) {
                balance += tx.amount;
            }
            return balance;
        }
    }
    static class Bank {
        String name;

        Bank(final String name) {
            this.name = name;
        }
    }

    static class Customer {
        String name;
        Bank bank;
        List<Account> accounts;

        Customer(final String name) {
            this.name = name;
        }
    }

    private enum ThrowingValue {
        INSTANCE;

        @Override
        public String toString() {
            throw new IllegalStateException("Cannot format array element");
        }
    }

    static class Transaction {
        double amount;
        String date;

        Transaction(final String datum, final double betrag) {
            this.date = datum;
            this.amount = betrag;
        }
    }

    static class WithArrays {
        boolean[] boolArray;
        byte[] byteArray;
        char[] charArray;
        double[] doubleArray;
        float[] floatArray;
        int[] intArray;
        long[] longArray;
        short[] shortArray;
        String[] stringArray;
    }

    static class WithMap {
        Map<String, String> map;
    }

    private static final String LS = System.lineSeparator();

    private static final String NULL_ARRAYS_SUFFIX = "[" + LS
            + "  boolArray=<null>," + LS
            + "  byteArray=<null>," + LS
            + "  charArray=<null>," + LS
            + "  doubleArray=<null>," + LS
            + "  floatArray=<null>," + LS
            + "  intArray=<null>," + LS
            + "  longArray=<null>," + LS
            + "  shortArray=<null>," + LS
            + "  stringArray=<null>" + LS
            + "]";

    /**
     * Pairs an array field initializer with its expected element text.
     *
     * @param fieldName the name of the array field.
     * @param initializer the operation that populates the field.
     * @param elements the expected string representation of each element.
     * @return the arguments for one array field.
     */
    private static Arguments arrayField(final String fieldName, final Consumer<WithArrays> initializer, final String... elements) {
        return Arguments.of(fieldName, initializer, elements);
    }

    /**
     * Supplies each primitive array type and a string array.
     *
     * @return the array fields, their initializers, and the expected elements.
     */
    static Stream<Arguments> arrayFields() {
        return Stream.of(
                arrayField("boolArray", wa -> wa.boolArray = new boolean[] { true, false, true }, "true", "false", "true"),
                arrayField("byteArray", wa -> wa.byteArray = new byte[] { 1, 2 }, "1", "2"),
                arrayField("charArray", wa -> wa.charArray = new char[] { 'a', 'A' }, "a", "A"),
                arrayField("doubleArray", wa -> wa.doubleArray = new double[] { 1, 2 }, "1.0", "2.0"),
                arrayField("floatArray", wa -> wa.floatArray = new float[] { 1f, 2f }, "1.0", "2.0"),
                arrayField("intArray", wa -> wa.intArray = new int[] { 1, 2 }, "1", "2"),
                arrayField("longArray", wa -> wa.longArray = new long[] { 1L, 2L }, "1", "2"),
                arrayField("shortArray", wa -> wa.shortArray = new short[] { 1, 2 }, "1", "2"),
                arrayField("stringArray", wa -> wa.stringArray = new String[] { "a", "A" }, "a", "A"));
    }

    @Test
    public void nestedAndArray() {
        final Account acc = new Account();
        final Transaction tx1 = new Transaction("2014.10.14", 100);
        final Transaction tx2 = new Transaction("2014.10.15", 50);
        acc.transactions.add(tx1);
        acc.transactions.add(tx2);
        final String expected = expectedIdentity(acc) + "[" + LS
                        + "  owner=<null>," + LS
                        + "  transactions=" + expectedIdentity(acc.transactions) + "{" + LS
                        + "    " + expectedIdentity(tx1) + "[" + LS
                        + "      amount=100.0," + LS
                        + "      date=2014.10.14" + LS
                        + "    ]," + LS
                        + "    " + expectedIdentity(tx2) + "[" + LS
                        + "      amount=50.0," + LS
                        + "      date=2014.10.15" + LS
                        + "    ]" + LS
                        + "  }" + LS
                        + "]";
        assertEqualsIfAccessible(expected, toString(acc));
    }

    @Test
    public void nestedElements() {
        final Customer customer = new Customer("Douglas Adams");
        final Bank bank = new Bank("ASF Bank");
        customer.bank = bank;
        final String exp = expectedIdentity(customer) + "[" + LS
                   + "  accounts=<null>," + LS
                   + "  bank=" + expectedIdentity(bank) + "[" + LS
                   + "    name=ASF Bank" + LS
                   + "  ]," + LS
                   + "  name=Douglas Adams" + LS
                + "]";
        assertEqualsIfAccessible(exp, toString(customer));
    }

    @Test
    public void noArray() {
        final WithArrays wa = new WithArrays();
        assertEquals(expectedIdentity(wa) + NULL_ARRAYS_SUFFIX, toString(wa));
    }

    @Test
    public void simpleObject() {
        final Transaction tx = new Transaction("2014.10.15", 100);
        final String expected = expectedIdentity(tx) + "[" + LS
                        + "  amount=100.0," + LS
                        + "  date=2014.10.15" + LS
                        + "]";
        assertEqualsIfAccessible(expected, toString(tx));
    }

    @Test
    void testAppendDetailCallsAcceptOnceForRejectedValue() {
        final class CountingStyle extends MultilineRecursiveToStringStyle {
            private static final long serialVersionUID = 1L;
            private int calls;

            @Override
            protected boolean accept(final Class<?> clazz) {
                return ++calls > 1;
            }
        }
        final CountingStyle style = new CountingStyle();
        final StringBuffer buffer = new StringBuffer();
        final Object value = new Object();
        style.appendDetail(buffer, "field", value);
        assertEquals(value.toString(), buffer.toString());
        assertEquals(1, style.calls);
    }

    @ParameterizedTest(name = "{0}")
    @MethodSource("arrayFields")
    void testArrayField(final String fieldName, final Consumer<WithArrays> initializer, final String[] elements) {
        final WithArrays wa = new WithArrays();
        initializer.accept(wa);
        final String indent = LS + "    ";
        final String expectedArray = "{" + indent + String.join("," + indent, elements) + LS + "  }";
        final String suffix = NULL_ARRAYS_SUFFIX.replace(fieldName + "=<null>", fieldName + "=" + accessibleString(expectedArray));
        assertEquals(expectedIdentity(wa) + suffix, toString(wa));
    }

    @Test
    void testIndentationRestoredAfterNestedArrayFailure() {
        final MultilineRecursiveToStringStyle style = new MultilineRecursiveToStringStyle();
        final Object[][] failing = { { ThrowingValue.INSTANCE } };
        assertThrows(IllegalStateException.class, () -> ReflectionToStringBuilder.toString(failing, style));

        final String[] values = { "a", "b" };
        assertEquals(toString(values), ReflectionToStringBuilder.toString(values, style));
    }

    @Test
    void testLANG1319() {
        final String[] stringArray = {"1", "2"};

        final String exp = expectedIdentity(stringArray) + "[" + LS
                + "  {" + LS
                + "    1," + LS
                + "    2" + LS
                + "  }" + LS
                + "]";
        assertEquals(exp, toString(stringArray));
    }

    @Test
    void testLANG1840MapWithNullKey() {
        final WithMap wm = new WithMap();
        wm.map = new LinkedHashMap<>();
        wm.map.put(null, "b");
        final String exp = expectedIdentity(wm) + "[" + LS
                + "  map=" + accessibleString("{null=b}") + LS
                + "]";
        assertEquals(exp, toString(wm));
    }

    @Test
    void testLANG1840MapWithNullValue() {
        final WithMap wm = new WithMap();
        wm.map = new LinkedHashMap<>();
        wm.map.put("a", null);
        wm.map.put("c", "d");
        final String exp = expectedIdentity(wm) + "[" + LS
                + "  map=" + accessibleString("{a=null," + LS + "   c=d}") + LS
                + "]";
        assertEquals(exp, toString(wm));
    }

    @Test
    void testLANG1840NullDetail() {
        final StringBuffer buffer = new StringBuffer();
        new MultilineRecursiveToStringStyle().appendDetail(buffer, "field", (Object) null);
        assertEquals("null", buffer.toString());
    }

    private String toString(final Object object) {
        return new ReflectionToStringBuilder(object, new MultilineRecursiveToStringStyle()).toString();
    }

}
