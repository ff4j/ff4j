package org.ff4j.test.utils;

/*-
 * #%L
 * ff4j-core
 * %%
 * Copyright (C) 2013 - 2024 FF4J
 * %%
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *      http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 * #L%
 */

import static org.junit.jupiter.api.Assertions.assertEquals;

import java.time.Instant;
import java.time.format.DateTimeFormatter;
import java.util.Date;
import java.util.TimeZone;

import org.ff4j.utils.TimeUtils;
import org.junit.jupiter.api.Test;

/**
 * {@link TimeUtils#dateToString(Date, DateTimeFormatter)} and
 * {@link TimeUtils#stringToDate(String, DateTimeFormatter)} must use the same
 * time zone so that a date survives a {@code Date -> String -> Date} round trip
 * in any JVM default time zone (not only UTC).
 */
class TimeUtilsRoundTripTest {

    private static final DateTimeFormatter FMT =
            DateTimeFormatter.ofPattern("yyyy-MM-dd-HH:mm");

    @Test
    void dateSurvivesRoundTripInNonUtcZone() {
        TimeZone previous = TimeZone.getDefault();
        try {
            TimeZone.setDefault(TimeZone.getTimeZone("America/New_York"));

            // instant with zero seconds/millis, so the minute-precision pattern is lossless
            Date original = Date.from(Instant.parse("2020-06-15T13:30:00Z"));

            String asString = TimeUtils.dateToString(original, FMT);
            Date roundTrip = TimeUtils.stringToDate(asString, FMT);

            assertEquals(original, roundTrip);
        } finally {
            TimeZone.setDefault(previous);
        }
    }
}
