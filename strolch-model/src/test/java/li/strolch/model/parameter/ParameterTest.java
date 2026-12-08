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

package li.strolch.model.parameter;

import li.strolch.model.ModelGenerator;
import li.strolch.model.ParameterBag;
import li.strolch.model.Resource;
import li.strolch.model.StrolchValueType;
import li.strolch.utils.time.PeriodDuration;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import java.time.LocalDateTime;
import java.time.ZonedDateTime;
import java.util.Date;

import static java.util.Arrays.asList;
import static java.util.Collections.emptyList;
import static li.strolch.model.ModelGenerator.*;
import static li.strolch.model.StrolchModelConstants.INTERPRETATION_ENUMERATION;
import static org.junit.jupiter.api.Assertions.*;

public class ParameterTest {

	private Resource resource;

	@BeforeEach
	public void before() {
		this.resource = ModelGenerator.createResource("test", "Test", "Test");
	}

	@Test
	public void testStringParam() {

		StringParameter other = new StringParameter("other", "other", "ab");
		StringParameter p = resource.getParameter(BAG_ID, PARAM_STRING_ID, true);

		assertEquals("Strolch", p.getValue());

		p.clear();
		assertTrue(p.isEmpty());
		assertEquals("", p.getValue());

		p.setValueFrom(other);
		assertTrue(p.isEqualTo(other.getValue()));
		assertTrue(p.isEqualTo(other));
	}

	@Test
	public void testTextParam() {

		TextParameter other = new TextParameter("other", "other",
				"here we have the content\n\nand some more\n\n\ncontent over multiple lines");
		TextParameter p = resource.getParameter(BAG_ID, PARAM_TEXT_ID, true);

		assertEquals("Strolch\n\nmulti\n\n\nline", p.getValue());

		p.clear();
		assertTrue(p.isEmpty());
		assertEquals("", p.getValue());

		p.setValueFrom(other);
		assertTrue(p.isEqualTo(other.getValue()));
		assertTrue(p.isEqualTo(other));
	}

	@Test
	public void testIntegerParam() {

		IntegerParameter other = new IntegerParameter("other", "other", 42);
		IntegerParameter p = resource.getParameter(BAG_ID, PARAM_INTEGER_ID, true);

		assertEquals(Integer.valueOf(77), p.getValue());

		p.clear();
		assertTrue(p.isEmpty());
		assertEquals(Integer.valueOf(0), p.getValue());

		p.setValueFrom(other);
		assertTrue(p.isEqualTo(other.getValue()));
		assertTrue(p.isEqualTo(other));

		p.add(2);
		assertEquals(Integer.valueOf(44), p.getValue());
		p.subtract(1);
		assertEquals(Integer.valueOf(43), p.getValue());
		p.multiply(2);
		assertEquals(Integer.valueOf(86), p.getValue());
		p.divide(2);
		assertEquals(Integer.valueOf(43), p.getValue());
		p.increment();
		assertEquals(Integer.valueOf(44), p.getValue());
		p.decrement();
		assertEquals(Integer.valueOf(43), p.getValue());
	}

	@Test
	public void testLongParam() {

		LongParameter other = new LongParameter("other", "other", 4242424242424242L);
		LongParameter p = resource.getParameter(BAG_ID, PARAM_LONG_ID, true);

		assertEquals(Long.valueOf(4453234566L), p.getValue());

		p.clear();
		assertTrue(p.isEmpty());
		assertEquals(Long.valueOf(0L), p.getValue());

		p.setValueFrom(other);
		assertTrue(p.isEqualTo(other.getValue()));
		assertTrue(p.isEqualTo(other));

		p.add(2);
		assertEquals(Long.valueOf(4242424242424244L), p.getValue());
		p.subtract(1);
		assertEquals(Long.valueOf(4242424242424243L), p.getValue());
		p.multiply(2);
		assertEquals(Long.valueOf(8484848484848486L), p.getValue());
		p.divide(2);
		assertEquals(Long.valueOf(4242424242424243L), p.getValue());
		p.increment();
		assertEquals(Long.valueOf(4242424242424244L), p.getValue());
		p.decrement();
		assertEquals(Long.valueOf(4242424242424243L), p.getValue());
	}

	@Test
	public void testBooleanParam() {

		BooleanParameter other = new BooleanParameter("other", "other", true);
		BooleanParameter p = resource.getParameter(BAG_ID, PARAM_BOOLEAN_ID, true);

		assertEquals(Boolean.TRUE, p.getValue());

		p.clear();
		assertTrue(p.isEmpty());
		assertEquals(Boolean.FALSE, p.getValue());

		p.setValueFrom(other);
		assertTrue(p.isEqualTo(other.getValue()));
		assertTrue(p.isEqualTo(other));

		p.flip();
		assertEquals(Boolean.FALSE, p.getValue());
	}

	@Test
	public void testFloatParam() {

		FloatParameter other = new FloatParameter("other", "other", 42.42D);
		FloatParameter p = resource.getParameter(BAG_ID, PARAM_FLOAT_ID, true);

		assertEquals(Double.valueOf(44.3), p.getValue());

		p.clear();
		assertTrue(p.isEmpty());
		assertEquals(Double.valueOf(0.0D), p.getValue());

		p.setValueFrom(other);
		assertTrue(p.isEqualTo(other.getValue()));
		assertTrue(p.isEqualTo(other));

		p.add(2.1D);
		assertEquals(Double.valueOf(44.52D), p.getValue());
		p.subtract(1.2D);
		assertEquals(Double.valueOf(43.32D), p.getValue());
		p.multiply(2.2D);
		assertEquals(Double.valueOf(95.304D), p.getValue());
		p.divide(2.4D);
		assertEquals(Double.valueOf(39.71D), p.getValue());
		p.increment();
		assertEquals(Double.valueOf(40.71D), p.getValue());
		p.decrement();
		assertEquals(Double.valueOf(39.71D), p.getValue());
	}

	@Test
	public void testDateParam() {

		DateParameter other = new DateParameter("other", "other", new Date(42L));
		DateParameter p = resource.getParameter(BAG_ID, PARAM_DATE_ID, true);

		assertEquals(new Date(1354295525628L), p.getValue());

		p.clear();
		assertTrue(p.isEmpty());
		assertEquals(new Date(0L), p.getValue());

		p.setValueFrom(other);
		assertTrue(p.isEqualTo(other.getValue()));
		assertTrue(p.isEqualTo(other));

		LocalDateTime now = LocalDateTime.now();
		p.setValueFromLocalDateTime(now);
		LocalDateTime localDateTime = p.getValueLdt();
		assertEquals(now, localDateTime);

		assertTrue(p.isEqualTo(now));

		ZonedDateTime now1 = ZonedDateTime.now();
		p.setValueFromZonedDateTime(now1);
		ZonedDateTime zonedDateTime = p.getValueZdt();
		assertEquals(now1, zonedDateTime);
		assertTrue(p.isEqualTo(now1));
	}

	@Test
	public void testDurationParam() {

		DurationParameter other = new DurationParameter("other", "other", 42L);
		DurationParameter p = resource.getParameter(BAG_ID, PARAM_DURATION_ID, true);

		assertEquals(PeriodDuration.parse("P1D"), p.getValue());

		p.clear();
		assertTrue(p.isEmpty());
		assertEquals(PeriodDuration.ZERO, p.getValue());
		assertEquals(0L, p.toMillis());

		p.setValueFrom(other);
		assertTrue(p.isEqualTo(other.getValue()));
		assertTrue(p.isEqualTo(other));
	}

	@Test
	public void testStringListParam() {

		StringListParameter other = new StringListParameter("other", "other", asList("ab", "ba"));
		StringListParameter p = resource.getParameter(BAG_ID, PARAM_LIST_STRING_ID, true);

		assertEquals(asList("Hello", "World"), p.getValue());

		p.clear();
		assertTrue(p.isEmpty());
		assertEquals(emptyList(), p.getValue());

		p.setValueFrom(other);
		assertTrue(p.isEqualTo(other.getValue()));
		assertTrue(p.isEqualTo(other));

		p.addValue("ca");
		assertEquals(asList("ab", "ba", "ca"), p.getValue());
		p.removeValue("ba");
		assertEquals(asList("ab", "ca"), p.getValue());
		assertTrue(p.contains("ab"));
		assertFalse(p.contains("ba"));

		p.addValueIfNotContains("ba");
		p.addValueIfNotContains("ba");
		assertTrue(p.containsAll(asList("ab", "ba", "ca")));
		assertEquals(asList("ab", "ca", "ba"), p.getValue());
	}

	@Test
	public void testIntegerListParam() {

		IntegerListParameter other = new IntegerListParameter("other", "other", asList(42, 43));
		IntegerListParameter p = resource.getParameter(BAG_ID, PARAM_LIST_INTEGER_ID, true);

		assertEquals(asList(5, 10, 15), p.getValue());

		p.clear();
		assertTrue(p.isEmpty());
		assertEquals(emptyList(), p.getValue());

		p.setValueFrom(other);
		assertTrue(p.isEqualTo(other.getValue()));
		assertTrue(p.isEqualTo(other));

		p.addValue(44);
		assertEquals(asList(42, 43, 44), p.getValue());
		p.removeValue(43);
		assertEquals(asList(42, 44), p.getValue());
		assertTrue(p.contains(44));
		assertFalse(p.contains(43));

		p.addValueIfNotContains(43);
		p.addValueIfNotContains(43);
		assertTrue(p.containsAll(asList(42, 43, 44)));
		assertEquals(asList(42, 44, 43), p.getValue());
	}

	@Test
	public void testLongListParam() {

		LongListParameter other = new LongListParameter("other", "other", asList(4242424242424242L, 4343434343434343L));
		LongListParameter p = resource.getParameter(BAG_ID, PARAM_LIST_LONG_ID, true);

		assertEquals(asList(7L, 12L, 17L), p.getValue());

		p.clear();
		assertTrue(p.isEmpty());
		assertEquals(emptyList(), p.getValue());

		p.setValueFrom(other);
		assertTrue(p.isEqualTo(other.getValue()));
		assertTrue(p.isEqualTo(other));

		p.addValue(5656565656565656L);
		assertEquals(asList(4242424242424242L, 4343434343434343L, 5656565656565656L), p.getValue());
		p.removeValue(4343434343434343L);
		assertEquals(asList(4242424242424242L, 5656565656565656L), p.getValue());
		assertTrue(p.contains(5656565656565656L));
		assertFalse(p.contains(4343434343434343L));

		p.addValueIfNotContains(4343434343434343L);
		p.addValueIfNotContains(4343434343434343L);
		assertTrue(p.containsAll(asList(4242424242424242L, 5656565656565656L, 4343434343434343L)));
		assertEquals(asList(4242424242424242L, 5656565656565656L, 4343434343434343L), p.getValue());
	}

	@Test
	public void testFloatListParam() {

		FloatListParameter other = new FloatListParameter("other", "other", asList(42.42D, 43.43D));
		FloatListParameter p = resource.getParameter(BAG_ID, PARAM_LIST_FLOAT_ID, true);

		assertEquals(asList(6.0, 11.0, 16.0), p.getValue());

		p.clear();
		assertTrue(p.isEmpty());
		assertEquals(emptyList(), p.getValue());

		p.setValueFrom(other);
		assertTrue(p.isEqualTo(other.getValue()));
		assertTrue(p.isEqualTo(other));

		p.addValue(88.88D);
		assertEquals(asList(42.42D, 43.43D, 88.88D), p.getValue());
		p.removeValue(43.43D);
		assertEquals(asList(42.42D, 88.88D), p.getValue());
		assertTrue(p.contains(88.88D));
		assertFalse(p.contains(43.43D));

		p.addValueIfNotContains(43.43D);
		p.addValueIfNotContains(43.43D);
		assertTrue(p.containsAll(asList(42.42D, 88.88D, 43.43D)));
		assertEquals(asList(42.42D, 88.88D, 43.43D), p.getValue());
	}

	@Test
	public void testSetEnum() {
		// Test on ParameterBagContainer with default bag
		this.resource.setEnum("valueType", StrolchValueType.STRING);
		assertEquals(StrolchValueType.STRING.name(), this.resource.getString("valueType"));
		StringParameter param = this.resource.getStringP("valueType");
		assertEquals("ValueType", param.getName());
		assertEquals(INTERPRETATION_ENUMERATION, param.getInterpretation());
		assertEquals("StrolchValueType", param.getUom());

		// Update on default bag
		this.resource.setEnum("valueType", StrolchValueType.INTEGER);
		assertEquals(StrolchValueType.INTEGER.name(), this.resource.getString("valueType"));
		param = this.resource.getStringP("valueType");
		assertEquals(INTERPRETATION_ENUMERATION, param.getInterpretation());
		assertEquals("StrolchValueType", param.getUom());

		// Test on ParameterBagContainer with specific bag
		this.resource.setEnum(BAG_ID, "customEnum", StrolchValueType.FLOAT);
		assertEquals(StrolchValueType.FLOAT.name(), this.resource.getString(BAG_ID, "customEnum"));
		param = this.resource.getStringP(BAG_ID, "customEnum");
		assertEquals("CustomEnum", param.getName());
		assertEquals(INTERPRETATION_ENUMERATION, param.getInterpretation());
		assertEquals("StrolchValueType", param.getUom());

		// Test on ParameterizedElement (ParameterBag)
		ParameterBag bag = this.resource.getParameterBag(BAG_ID);
		bag.setEnum("bagEnum", StrolchValueType.BOOLEAN);
		assertEquals(StrolchValueType.BOOLEAN.name(), bag.getString("bagEnum"));
		param = bag.getStringP("bagEnum");
		assertEquals("BagEnum", param.getName());
		assertEquals(INTERPRETATION_ENUMERATION, param.getInterpretation());
		assertEquals("StrolchValueType", param.getUom());

		bag.setEnum("bagEnum", StrolchValueType.LONG);
		assertEquals(StrolchValueType.LONG.name(), bag.getString("bagEnum"));
		param = bag.getStringP("bagEnum");
		assertEquals(INTERPRETATION_ENUMERATION, param.getInterpretation());
		assertEquals("StrolchValueType", param.getUom());
	}
}
