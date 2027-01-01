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
package org.apache.commons.lang3.time;

import java.text.ParseException;
import java.text.ParsePosition;
import java.util.Calendar;
import java.util.Date;
import java.util.Locale;
import java.util.TimeZone;

/**
 * DateParser is the "missing" interface for the parsing methods of
 * {@link java.text.DateFormat}. You can obtain an object implementing this
 * interface by using one of the FastDateFormat factory methods.
 * <p>
 * Warning: Since binary compatible methods may be added to this interface in any
 * release, developers are not expected to implement this interface.
 * </p>
 *
 * @since 3.2
 */
public interface DateParser {

    /**
     * Gets the locale used by this parser.
     *
     * @return The locale
     */
    Locale getLocale();

    /**
     * Gets the pattern used by this parser.
     *
     * @return The pattern, {@link java.text.SimpleDateFormat} compatible.
     */
    String getPattern();

    /**
     * Gets the time zone used by this parser.
     *
     * <p>
     * The default {@link TimeZone} used to create a {@link Date} when the {@link TimeZone} is not specified by
     * the format pattern.
     * </p>
     *
     * @return The time zone
     */
    TimeZone getTimeZone();

    /**
     * Equivalent to DateFormat.parse(String).
     *
     * See {@link java.text.DateFormat#parse(String)} for more information.
     *
     * @param source A {@link String} whose beginning should be parsed.
     * @return A {@link Date} parsed from the string.
     * @throws ParseException Thrown if the beginning of the specified string cannot be parsed.
     */
    Date parse(String source) throws ParseException;

    /**
     * Parses a date starting at the index specified by {@code pos}.
     *
     * <p>
     * On success, this method returns the parsed date and sets the index to the position immediately after the parsed text.
     * To require the entire remaining input to match, check that the result is non-{@code null} and {@code pos.getIndex() == source.length()}.
     * </p>
     *
     * <p>
     * On failure, this method returns {@code null} and sets the {@linkplain ParsePosition#getErrorIndex() error index} to indicate where parsing failed.
     * The {@linkplain ParsePosition#getIndex() parse index} can advance even on failure.
     * </p>
     *
     * @param source The text to parse.
     * @param pos The starting position, updated during parsing.
     * @return The parsed date, or {@code null} if parsing fails.
     * @throws NullPointerException if {@code source} or {@code pos} is {@code null}.
     * @see java.text.DateFormat#parse(String, ParsePosition)
     */
    Date parse(String source, ParsePosition pos);

    /**
     * Parses a formatted date string according to the format.  Updates the Calendar with parsed fields.
     * Upon success, the ParsePosition index is updated to indicate how much of the source text was consumed.
     * Not all source text needs to be consumed.  Upon parse failure, ParsePosition error index is updated to
     * the offset of the source text which does not match the supplied format.
     *
     * <p>
     * A successful parse can leave a non-lenient calendar with invalid field values. The calendar may reject those values only when it computes its time,
     * for example in a subsequent call to {@link Calendar#getTime()}. Applying a week date can cause the calendar to validate its fields and throw an
     * {@link IllegalArgumentException} during parsing, even when the week date fields themselves are valid.
     * </p>
     *
     * @param source The text to parse.
     * @param pos On input, the position in the source to start parsing, on output, updated position.
     * @param calendar The calendar into which to set parsed fields.
     * @return true, if source has been parsed (pos parsePosition is updated); otherwise false (and pos errorIndex is updated)
     * @throws IllegalArgumentException if the calendar detects invalid field values while applying a week date during parsing.
     *
     * @since 3.5
     */
    boolean parse(String source, ParsePosition pos, Calendar calendar);

    /**
     * Parses text from a string to produce a Date.
     *
     * @param source A {@link String} whose beginning should be parsed.
     * @return A {@link java.util.Date} object.
     * @throws ParseException Thrown if the beginning of the specified string cannot be parsed.
     * @see java.text.DateFormat#parseObject(String)
     */
    Object parseObject(String source) throws ParseException;

    /**
     * Parses a date/time string according to the given parse position.
     *
     * @param source A {@link String} whose beginning should be parsed.
     * @param pos The parse position.
     * @return A {@link java.util.Date} object.
     * @see java.text.DateFormat#parseObject(String, ParsePosition)
     */
    Object parseObject(String source, ParsePosition pos);
}
