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

package li.strolch.model;

import li.strolch.exception.StrolchModelException;
import li.strolch.model.activity.Action;
import li.strolch.model.activity.Activity;
import li.strolch.model.activity.TimeOrdering;
import li.strolch.model.parameter.*;
import li.strolch.model.timedstate.*;
import li.strolch.model.timevalue.impl.*;
import org.hamcrest.MatcherAssert;
import org.junit.jupiter.api.Test;

import java.util.Collections;
import java.util.Date;

import static li.strolch.model.ModelGenerator.*;
import static org.hamcrest.Matchers.containsString;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.junit.jupiter.api.Assertions.fail;

public class ReadonlyModelTest {

	@Test
	public void resourceShouldBeReadonly() {
		Resource resource = createResource("@res01", "Test resource", "MyType");
		resource.setReadOnly();
		assertTrue(resource.isReadOnly(), "Should be readOnly");
		assertElement(resource);
		assertParams(resource);
		assertStates(resource);
	}

	private void assertElement(StrolchElement element) {
		try {
			element.setId("sdf");
			fail("Should have failed as readOnly!");
		} catch (StrolchModelException e) {
			MatcherAssert.assertThat(e.getMessage(), containsString("is currently readOnly"));
		}
		try {
			element.setName("sdf");
			fail("Should have failed as readOnly!");
		} catch (StrolchModelException e) {
			MatcherAssert.assertThat(e.getMessage(), containsString("is currently readOnly"));
		}
	}

	@Test
	public void orderShouldBeReadonly() {
		Order order = createOrder("@ord01", "Test Order", "MyType");
		order.setReadOnly();
		assertTrue(order.isReadOnly(), "Should be readOnly");
		assertElement(order);
		assertParams(order);

		try {
			order.setState(State.CREATED);
			fail("Should have failed as readOnly!");
		} catch (StrolchModelException e) {
			MatcherAssert.assertThat(e.getMessage(), containsString("is currently readOnly"));
		}
	}

	@Test
	public void activityShouldBeReadonly() {
		Activity activity = createActivity("@act01", "Test Activity", "MyType", TimeOrdering.SERIES);
		activity.setReadOnly();
		assertTrue(activity.isReadOnly(), "Should be readOnly");
		assertElement(activity);
		assertParams(activity);

		try {
			activity.addElement(createAction("action_" + activity.getId(), "Action " + activity.getName(), "Use"));
			fail("Should have failed as readOnly!");
		} catch (StrolchModelException e) {
			MatcherAssert.assertThat(e.getMessage(), containsString("is currently readOnly"));
		}

		Action act = activity.getElement("action_" + activity.getId());
		assertElement(act);
		try {
			act.setState(State.EXECUTION);
			fail("Should have failed as readOnly!");
		} catch (StrolchModelException e) {
			MatcherAssert.assertThat(e.getMessage(), containsString("is currently readOnly"));
		}
		try {
			act.setResourceId("dfg");
			fail("Should have failed as readOnly!");
		} catch (StrolchModelException e) {
			MatcherAssert.assertThat(e.getMessage(), containsString("is currently readOnly"));
		}
		try {
			act.addChange(new ValueChange<>(1L, new FloatValue(1.0D), "sdf"));
			fail("Should have failed as readOnly!");
		} catch (StrolchModelException e) {
			MatcherAssert.assertThat(e.getMessage(), containsString("is currently readOnly"));
		}
	}

	private void assertParams(ParameterBagContainer bagContainer) {
		BooleanParameter boolP = bagContainer.getParameter(BAG_ID, PARAM_BOOLEAN_ID, true);
		assertElement(boolP);
		assertTrue(boolP.isReadOnly(), "Should be readOnly");
		try {
			boolP.setValue(false);
			fail("Should have failed as readOnly!");
		} catch (StrolchModelException e) {
			MatcherAssert.assertThat(e.getMessage(), containsString("is currently readOnly"));
		}

		StringParameter stringP = bagContainer.getParameter(BAG_ID, PARAM_STRING_ID, true);
		assertTrue(stringP.isReadOnly(), "Should be readOnly");
		try {
			stringP.setValue("sdf");
			fail("Should have failed as readOnly!");
		} catch (StrolchModelException e) {
			MatcherAssert.assertThat(e.getMessage(), containsString("is currently readOnly"));
		}

		IntegerParameter integerP = bagContainer.getParameter(BAG_ID, PARAM_INTEGER_ID, true);
		assertTrue(integerP.isReadOnly(), "Should be readOnly");
		try {
			integerP.setValue(1);
			fail("Should have failed as readOnly!");
		} catch (StrolchModelException e) {
			MatcherAssert.assertThat(e.getMessage(), containsString("is currently readOnly"));
		}

		DateParameter dateP = bagContainer.getParameter(BAG_ID, PARAM_DATE_ID, true);
		assertTrue(dateP.isReadOnly(), "Should be readOnly");
		try {
			dateP.setValue(new Date());
			fail("Should have failed as readOnly!");
		} catch (StrolchModelException e) {
			MatcherAssert.assertThat(e.getMessage(), containsString("is currently readOnly"));
		}

		FloatParameter doublP = bagContainer.getParameter(BAG_ID, PARAM_FLOAT_ID, true);
		assertTrue(doublP.isReadOnly(), "Should be readOnly");
		try {
			doublP.setValue(1.0D);
			fail("Should have failed as readOnly!");
		} catch (StrolchModelException e) {
			MatcherAssert.assertThat(e.getMessage(), containsString("is currently readOnly"));
		}

		LongParameter lonP = bagContainer.getParameter(BAG_ID, PARAM_LONG_ID, true);
		assertTrue(lonP.isReadOnly(), "Should be readOnly");
		try {
			lonP.setValue(1L);
			fail("Should have failed as readOnly!");
		} catch (StrolchModelException e) {
			MatcherAssert.assertThat(e.getMessage(), containsString("is currently readOnly"));
		}

		FloatListParameter doublesP = bagContainer.getParameter(BAG_ID, PARAM_LIST_FLOAT_ID, true);
		assertTrue(doublesP.isReadOnly(), "Should be readOnly");
		try {
			doublesP.setValue(Collections.singletonList(1.0D));
			fail("Should have failed as readOnly!");
		} catch (StrolchModelException e) {
			MatcherAssert.assertThat(e.getMessage(), containsString("is currently readOnly"));
		}

		IntegerListParameter integersP = bagContainer.getParameter(BAG_ID, PARAM_LIST_INTEGER_ID, true);
		assertTrue(integersP.isReadOnly(), "Should be readOnly");
		try {
			integersP.setValue(Collections.singletonList(1));
			fail("Should have failed as readOnly!");
		} catch (StrolchModelException e) {
			MatcherAssert.assertThat(e.getMessage(), containsString("is currently readOnly"));
		}

		LongListParameter longsP = bagContainer.getParameter(BAG_ID, PARAM_LIST_LONG_ID, true);
		assertTrue(longsP.isReadOnly(), "Should be readOnly");
		try {
			longsP.setValue(Collections.singletonList(1L));
			fail("Should have failed as readOnly!");
		} catch (StrolchModelException e) {
			MatcherAssert.assertThat(e.getMessage(), containsString("is currently readOnly"));
		}

		StringListParameter stringsP = bagContainer.getParameter(BAG_ID, PARAM_LIST_STRING_ID, true);
		assertTrue(stringsP.isReadOnly(), "Should be readOnly");
		try {
			stringsP.setValue(Collections.singletonList("dfgdfg"));
			fail("Should have failed as readOnly!");
		} catch (StrolchModelException e) {
			MatcherAssert.assertThat(e.getMessage(), containsString("is currently readOnly"));
		}
	}

	private void assertStates(Resource resource) {
		BooleanTimedState booleanState = resource.getTimedState(STATE_BOOLEAN_ID);
		assertTrue(booleanState.isReadOnly(), "Should be readOnly");
		try {
			booleanState.setStateFromStringAt(1L, "false");
			fail("Should have failed as readOnly!");
		} catch (StrolchModelException e) {
			MatcherAssert.assertThat(e.getMessage(), containsString("is currently readOnly"));
		}
		try {
			booleanState.getTimeEvolution().setValueAt(1L, new BooleanValue(false));
			fail("Should have failed as readOnly!");
		} catch (StrolchModelException e) {
			MatcherAssert.assertThat(e.getMessage(), containsString("is currently readOnly"));
		}

		FloatTimedState floatState = resource.getTimedState(STATE_FLOAT_ID);
		assertTrue(floatState.isReadOnly(), "Should be readOnly");
		try {
			floatState.setStateFromStringAt(1L, "1.0D");
			fail("Should have failed as readOnly!");
		} catch (StrolchModelException e) {
			MatcherAssert.assertThat(e.getMessage(), containsString("is currently readOnly"));
		}
		try {
			floatState.getTimeEvolution().setValueAt(1L, new FloatValue(2.0D));
			fail("Should have failed as readOnly!");
		} catch (StrolchModelException e) {
			MatcherAssert.assertThat(e.getMessage(), containsString("is currently readOnly"));
		}

		FloatListTimedState floatListState = resource.getTimedState(STATE_FLOAT_LIST_ID);
		assertTrue(floatListState.isReadOnly(), "Should be readOnly");
		try {
			floatListState.setStateFromStringAt(1L, "1.0D");
			fail("Should have failed as readOnly!");
		} catch (StrolchModelException e) {
			MatcherAssert.assertThat(e.getMessage(), containsString("is currently readOnly"));
		}
		try {
			floatListState.getTimeEvolution().setValueAt(1L, new FloatListValue(2.0D));
			fail("Should have failed as readOnly!");
		} catch (StrolchModelException e) {
			MatcherAssert.assertThat(e.getMessage(), containsString("is currently readOnly"));
		}

		IntegerTimedState integerState = resource.getTimedState(STATE_INTEGER_ID);
		assertTrue(integerState.isReadOnly(), "Should be readOnly");
		try {
			integerState.setStateFromStringAt(1L, "1");
			fail("Should have failed as readOnly!");
		} catch (StrolchModelException e) {
			MatcherAssert.assertThat(e.getMessage(), containsString("is currently readOnly"));
		}
		try {
			integerState.getTimeEvolution().setValueAt(1L, new IntegerValue(1));
			fail("Should have failed as readOnly!");
		} catch (StrolchModelException e) {
			MatcherAssert.assertThat(e.getMessage(), containsString("is currently readOnly"));
		}

		StringSetTimedState stringState = resource.getTimedState(STATE_STRING_ID);
		assertTrue(stringState.isReadOnly(), "Should be readOnly");
		try {
			stringState.setStateFromStringAt(1L, "sd");
			fail("Should have failed as readOnly!");
		} catch (StrolchModelException e) {
			MatcherAssert.assertThat(e.getMessage(), containsString("is currently readOnly"));
		}
		try {
			stringState.getTimeEvolution().setValueAt(1L, new StringSetValue("sd"));
			fail("Should have failed as readOnly!");
		} catch (StrolchModelException e) {
			MatcherAssert.assertThat(e.getMessage(), containsString("is currently readOnly"));
		}
	}
}
