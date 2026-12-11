/*
 * Copyright (c) 2013-2025 Robert von Burg <eitch@eitchnet.ch>
 *
 * Licensed under the Apache License, Version 2.0 (the "License");
 * you may not use this file except in compliance with the License.
 * You may obtain a copy of the License at
 *
 *     http://www.apache.org/licenses/LICENSE-2.0
 *
 * Unless required by applicable law or agreed to in writing, software
 * distributed under the License is distributed on an "AS IS" BASIS,
 * WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
 * See the License for the specific language governing permissions and
 * limitations under the License.
 */

package li.strolch.report;

import com.google.gson.JsonArray;
import com.google.gson.JsonObject;
import li.strolch.model.Tags;
import li.strolch.persistence.api.StrolchTransaction;
import li.strolch.privilege.model.Certificate;
import li.strolch.testbase.runtime.RuntimeMock;
import li.strolch.utils.collections.DateRange;
import li.strolch.utils.collections.MapOfSets;
import li.strolch.utils.helper.StringHelper;
import li.strolch.utils.iso8601.ISO8601;
import org.hamcrest.MatcherAssert;
import org.junit.jupiter.api.AfterAll;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;

import java.io.ByteArrayOutputStream;
import java.io.IOException;
import java.nio.charset.StandardCharsets;
import java.time.LocalDate;
import java.time.ZonedDateTime;
import java.util.ArrayList;
import java.util.Date;
import java.util.List;
import java.util.concurrent.atomic.AtomicInteger;

import static java.util.stream.Collectors.toSet;
import static org.hamcrest.Matchers.containsInAnyOrder;
import static org.junit.jupiter.api.Assertions.*;

public class GenericReportTest {

	private static final String RUNTIME_PATH = "target/GenericReportTest/";
	private static final String CONFIG_SRC = "src/test/resources/reporttest";

	private static RuntimeMock runtimeMock;
	private static Certificate certificate;

	@BeforeAll
	public static void beforeClass() {
		runtimeMock = new RuntimeMock().mockRuntime(RUNTIME_PATH, CONFIG_SRC);
		runtimeMock.startContainer();
		certificate = runtimeMock.loginTest();
	}

	@AfterAll
	public static void afterClass() {
		if (runtimeMock != null) {
			runtimeMock.logout(certificate);
			runtimeMock.destroyRuntime();
		}
	}

	@Test
	public void shouldGenerateJsonReport() {

		try (StrolchTransaction tx = runtimeMock.openUserTx(certificate, true);
			 Report report = new Report(tx, "stockReport")) {

			report.doReportAsJson() //
					.forEach(e -> {

						switch (e.get("slot").getAsString()) {
							case "Slot 1" -> {
								assertEquals("Product 01", e.get("product").getAsString());
								assertEquals("20.0", e.get("quantity").getAsString());
								assertEquals("40.0", e.get("maxQuantity").getAsString());
								assertEquals("4.0", e.get("minQuantity").getAsString());
								assertEquals("Section 001", e.get("section").getAsString());
								assertEquals("Storage 01", e.get("storage").getAsString());
								assertEquals("Location 01", e.get("location").getAsString());
							}
							case "Slot 2" -> {
								assertEquals("Product 02", e.get("product").getAsString());
								assertEquals("18.0", e.get("quantity").getAsString());
								assertEquals("20.0", e.get("maxQuantity").getAsString());
								assertEquals("4.0", e.get("minQuantity").getAsString());
								assertEquals("Section 001", e.get("section").getAsString());
								assertEquals("Storage 01", e.get("storage").getAsString());
								assertEquals("Location 01", e.get("location").getAsString());
							}
							case "Slot 3" -> {
								assertEquals("Product 01", e.get("product").getAsString());
								assertEquals("11.0", e.get("quantity").getAsString());
								assertEquals("40.0", e.get("maxQuantity").getAsString());
								assertEquals("6.0", e.get("minQuantity").getAsString());
								assertEquals("Section 002", e.get("section").getAsString());
								assertEquals("Storage 02", e.get("storage").getAsString());
								assertEquals("Location 02", e.get("location").getAsString());
							}
							case "Slot 4" -> {
								assertEquals("Product 02", e.get("product").getAsString());
								assertEquals("16.0", e.get("quantity").getAsString());
								assertEquals("20.0", e.get("maxQuantity").getAsString());
								assertEquals("6.0", e.get("minQuantity").getAsString());
								assertEquals("Section 002", e.get("section").getAsString());
								assertEquals("Storage 02", e.get("storage").getAsString());
								assertEquals("Location 02", e.get("location").getAsString());
							}
							default -> fail("Unhandled result element: \n" + e);
						}
					});
		}
	}

	@Test
	public void shouldFilterReport1() {

		try (StrolchTransaction tx = runtimeMock.openUserTx(certificate, true);
			 Report report = new Report(tx, "stockReport")) {

			report.filter("Product", "product01") //
					.doReportAsJson() //
					.forEach(e -> {

						String slotName = e.get("slot").getAsString();
						switch (slotName) {
							case "Slot 1":
							case "Slot 3":
								break;
							default:
								fail("Unexpected slot name " + slotName + ", should have been filtered!");
								break;
						}
					});
		}
	}

	@Test
	public void shouldFilterReport2() {

		try (StrolchTransaction tx = runtimeMock.openUserTx(certificate, true);
			 Report report = new Report(tx, "stockReport")) {

			report.filter("Product", "product01") //
					.filter("Location", "location02") //
					.doReportAsJson() //
					.forEach(e -> {

						String slotName = e.get("slot").getAsString();
						if (!slotName.equals("Slot 3")) {
							fail("Unexpected slot name " + slotName + ", should have been filtered!");
						}
					});
		}
	}

	@Test
	public void shouldFilterReportByDateRange1() {

		Date from = new Date(LocalDate.of(2016, 1, 1).toEpochDay() * 86400000);

		try (StrolchTransaction tx = runtimeMock.openUserTx(certificate, true);
			 Report report = new Report(tx, "stockReport")) {

			Date to = new Date(LocalDate.of(2017, 1, 1).toEpochDay() * 86400000);
			DateRange dateRange = new DateRange().from(from, true).to(to, false);

			// expect no slots as all not in date range
			List<JsonObject> result = report.filter("Product", "product01") //
					.dateRange(dateRange) //
					.doReportAsJson() //
					.toList();
			assertTrue(result.isEmpty());
		}

		try (StrolchTransaction tx = runtimeMock.openUserTx(certificate, true);
			 Report report = new Report(tx, "stockReport")) {

			Date to = new Date(LocalDate.of(2017, 3, 1).toEpochDay() * 86400000);
			DateRange dateRange = new DateRange().from(from, true).to(to, false);

			// expect 2 slots, as in date range
			List<JsonObject> result = report.filter("Product", "product01") //
					.dateRange(dateRange) //
					.doReportAsJson() //
					.toList();
			assertEquals(2, result.size());
		}
	}

	@Test
	public void shouldFilterReportByDateRange2() {

		try (StrolchTransaction tx = runtimeMock.openUserTx(certificate, true)) {

			Date from = new Date(LocalDate.of(2016, 1, 1).toEpochDay() * 86400000);

			// expect no orders as all not in date range
			try (Report report = new Report(tx, "fromStockReport")) {

				Date to = new Date(LocalDate.of(2017, 1, 1).toEpochDay() * 86400000);
				DateRange dateRange = new DateRange().from(from, true).to(to, false);

				List<JsonObject> result = report
						.filter("Product", "product01")
						.dateRange(dateRange)
						.doReportAsJson()
						.toList();
				assertTrue(result.isEmpty());
			}

			// expect 2 orders, as in date range
			try (Report report = new Report(tx, "fromStockReport")) {

				Date to = new Date(LocalDate.of(2017, 3, 1).toEpochDay() * 86400000);
				DateRange dateRange = new DateRange().from(from, true).to(to, false);

				List<JsonObject> result = report
						.filter("Product", "product01")
						.dateRange(dateRange)
						.doReportAsJson()
						.toList();
				assertEquals(2, result.size());
			}

			// expect 4 orders, as all in date range
			try (Report report = new Report(tx, "fromStockReport")) {

				Date to = new Date(LocalDate.of(2017, 3, 2).toEpochDay() * 86400000);
				DateRange dateRange = new DateRange().from(from, true).to(to, false);

				List<JsonObject> result = report
						.filter("Product", "product01", "product02")
						.dateRange(dateRange)
						.doReportAsJson()
						.toList();
				assertEquals(4, result.size());
			}
		}
	}

	@Test
	public void shouldCreateFilterCriteria() {

		try (StrolchTransaction tx = runtimeMock.openUserTx(certificate, true);
			 Report report = new Report(tx, "stockReport")) {

			MapOfSets<String, JsonObject> filterCriteria = report.generateFilterCriteria(1000);

			assertFalse(filterCriteria.containsSet("Location"));
			assertFalse(filterCriteria.containsSet("Slot"));
			MatcherAssert.assertThat(filterCriteria
					.getSet("Product")
					.stream()
					.map(e -> e.get(Tags.Json.ID).getAsString())
					.collect(toSet()), containsInAnyOrder("product01", "product02"));
			MatcherAssert.assertThat(filterCriteria
					.getSet("Storage")
					.stream()
					.map(e -> e.get(Tags.Json.ID).getAsString())
					.collect(toSet()), containsInAnyOrder("storage01", "storage02"));
			MatcherAssert.assertThat(filterCriteria
					.getSet("Section")
					.stream()
					.map(e -> e.get(Tags.Json.ID).getAsString())
					.collect(toSet()), containsInAnyOrder("section001", "section002"));
		}
	}

	@Test
	public void shouldCreateFilterCriteriaFiltered1() {

		try (StrolchTransaction tx = runtimeMock.openUserTx(certificate, true);
			 Report report = new Report(tx, "stockReport")) {

			MapOfSets<String, JsonObject> filterCriteria = report
					.filter("Product", "product01")
					.generateFilterCriteria(1000);

			// assert sequence of filter criteria is correct
			List<String> types = new ArrayList<>(filterCriteria.keySet());
			assertEquals(3, types.size());
			assertEquals("Product", types.get(0));
			assertEquals("Storage", types.get(1));
			assertEquals("Section", types.get(2));

			assertFalse(filterCriteria.containsSet("Location"));
			assertFalse(filterCriteria.containsSet("Slot"));
			MatcherAssert.assertThat(filterCriteria
					.getSet("Product")
					.stream()
					.map(e -> e.get(Tags.Json.ID).getAsString())
					.collect(toSet()), containsInAnyOrder("product01"));
			MatcherAssert.assertThat(filterCriteria
					.getSet("Storage")
					.stream()
					.map(e -> e.get(Tags.Json.ID).getAsString())
					.collect(toSet()), containsInAnyOrder("storage01", "storage02"));
			MatcherAssert.assertThat(filterCriteria
					.getSet("Section")
					.stream()
					.map(e -> e.get(Tags.Json.ID).getAsString())
					.collect(toSet()), containsInAnyOrder("section001", "section002"));
		}
	}

	@Test
	public void shouldCreateFilterCriteriaFiltered2() {

		try (StrolchTransaction tx = runtimeMock.openUserTx(certificate, true);
			 Report report = new Report(tx, "stockReport")) {

			Date from = new Date(LocalDate.of(2017, 3, 1).toEpochDay() * 86400000);
			Date to = new Date(LocalDate.of(2017, 3, 5).toEpochDay() * 86400000);
			DateRange dateRange = new DateRange().from(from, true).to(to, false);

			MapOfSets<String, JsonObject> filterCriteria = report //
					.dateRange(dateRange) //
					.filter("Product", "product01") //
					.generateFilterCriteria(1000);

			assertTrue(filterCriteria.isEmpty());
		}
	}

	@Test
	public void shouldDoAdditionalJoin() {

		try (StrolchTransaction tx = runtimeMock.openUserTx(certificate, true);
			 Report report = new Report(tx, "slotsByOrderUsageReport")) {

			AtomicInteger slotsFound = new AtomicInteger();
			report.doReportAsJson().forEach(e -> {

				switch (e.get("slot").getAsString()) {
					case "Slot 1", "Slot 3" -> {
						assertEquals("Harry", e.get("firstName").getAsString());
						assertEquals("Barns", e.get("lastName").getAsString());
						slotsFound.getAndIncrement();
					}
					case "Slot 2", "Slot 4", "Slot 5" -> {
						assertEquals("Geoffrey", e.get("firstName").getAsString());
						assertEquals("Bobcat", e.get("lastName").getAsString());
						slotsFound.getAndIncrement();
					}
					case "Slot 6" -> {
						assertEquals("", e.get("firstName").getAsString());
						slotsFound.getAndIncrement();
					}
				}
			});

			assertEquals(6, slotsFound.get());
		}
	}

	@Test
	public void shouldExportReportAsCsv() throws IOException {
		try (StrolchTransaction tx = runtimeMock.openUserTx(certificate, true);
			 Report report = new Report(tx, "stockReport")) {

			ByteArrayOutputStream out = new ByteArrayOutputStream();
			report.doReportAsCsv(out);

			String csv = out.toString(StandardCharsets.UTF_8);
			assertTrue(csv.startsWith(StringHelper.UTF8_BOM));

			String[] lines = csv.substring(StringHelper.UTF8_BOM.length()).split("\r?\n");
			assertTrue(lines.length >= 5); // 1 header + 4 data rows
			String header = lines[0];
			assertTrue(header.contains("slot"));
			assertTrue(header.contains("product"));
			assertTrue(header.contains("quantity"));
		}
	}

	@Test
	public void shouldGenerateReportWithPage() {
		try (StrolchTransaction tx = runtimeMock.openUserTx(certificate, true);
			 Report report = new Report(tx, "stockReport")) {

			JsonObject page = report.generateReportWithPage(0, 2);
			assertEquals(4L, page.get("size").getAsLong());
			assertEquals(2, page.get("limit").getAsInt());
			assertEquals(0, page.get("offset").getAsInt());
			assertEquals(2, page.get("nextOffset").getAsInt());
			assertEquals(2, page.get("lastOffset").getAsInt());
			assertEquals(0, page.get("previousOffset").getAsInt());
			JsonArray rows = page.getAsJsonArray("rows");
			assertEquals(2, rows.size());
			JsonArray columns = page.getAsJsonArray("columns");
			assertFalse(columns.isEmpty());
		}
	}

	@Test
	public void shouldGenerateFacetsAsJson() {
		try (StrolchTransaction tx = runtimeMock.openUserTx(certificate, true);
			 Report report = new Report(tx, "stockReport")) {

			JsonArray facets = report.generateFacetsAsJson(10);
			assertNotNull(facets);
			assertFalse(facets.isEmpty());

			JsonArray facetValues = report.generateFacetValuesAsJson("Product", 10, null);
			assertNotNull(facetValues);
			assertFalse(facetValues.isEmpty());
		}
	}

	@Test
	public void shouldFilterByZonedDateTimeRange() {
		try (StrolchTransaction tx = runtimeMock.openUserTx(certificate, true);
			 Report report = new Report(tx, "stockReport")) {

			ZonedDateTime from = ISO8601.parseToZdt("2016-01-01T00:00:00Z");
			ZonedDateTime to = ISO8601.parseToZdt("2017-01-01T00:00:00Z");

			List<JsonObject> result = report
					.filter("Product", "product01")
					.dateRange(from, to)
					.doReportAsJson()
					.toList();

			assertTrue(result.isEmpty());
		}
	}
}