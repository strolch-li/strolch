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

package li.strolch.execution;

import li.strolch.execution.service.StartActivityExecutionService;
import li.strolch.model.Locator;
import li.strolch.model.Resource;
import li.strolch.model.State;
import li.strolch.model.Tags;
import li.strolch.model.activity.Action;
import li.strolch.model.activity.Activity;
import li.strolch.model.parameter.BooleanParameter;
import li.strolch.persistence.api.StrolchTransaction;
import li.strolch.privilege.model.Certificate;
import li.strolch.service.LocatorArgument;
import li.strolch.service.SetParameterArg;
import li.strolch.service.SetParameterService;
import li.strolch.testbase.runtime.RuntimeMock;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.File;

import static li.strolch.model.StrolchModelConstants.BAG_PARAMETERS;
import static li.strolch.model.StrolchModelConstants.PolicyConstants.PARAM_RESERVED;
import static org.junit.jupiter.api.Assertions.*;

public class ReservationExecutionTest extends RuntimeMock {

	private static final Logger logger = LoggerFactory.getLogger(ReservationExecutionTest.class);

	@BeforeEach
	public void before() {
		mockRuntime(new File("target/" + ReservationExecutionTest.class.getName()),
				new File("src/test/resources/executiontest"));
		startContainer();
	}

	@AfterEach
	public void after() {
		destroyRuntime();
	}

	@Test
	public void shouldNotExecuteWhenReserved() {

		Locator activityLoc = Locator.valueOf(Tags.ACTIVITY, "ToStock", "produceMachine1");

		Certificate cert = loginTest();

		// before we execute, we reserve, so execution can't be done
		SetParameterService setParamSvc = new SetParameterService();
		SetParameterArg setParamArg = new SetParameterArg();
		setParamArg.locator = Locator.valueOf(Tags.RESOURCE, "Machine", "machine1", Tags.BAG, BAG_PARAMETERS,
				PARAM_RESERVED);
		setParamArg.valueAsString = "true";

		doServiceAssertResult(cert, setParamSvc, setParamArg);

		// now we try to start the execution of the activity
		StartActivityExecutionService svc = new StartActivityExecutionService();
		LocatorArgument arg = new LocatorArgument();
		arg.realm = "execution";
		arg.locator = activityLoc;

		doServiceAssertResult(cert, svc, arg);

		// and verify that the activity is still created as the 
		// first element tries to reserve the machine, which fail
		// as we previously reserved it manually
		try (StrolchTransaction tx = getRealm("execution").openTx(cert, ReservationExecutionTest.class, true)) {
			Action action = tx.findElement(activityLoc.append("produce"));
			assertEquals(State.CREATED, action.getState());
		}
	}

	@Test
	public void shouldExecuteWhenNotReserved() throws InterruptedException {

		Locator activityLoc = Locator.valueOf(Tags.ACTIVITY, "ToStock", "produceMachine2");

		Certificate cert = loginTest();

		try (StrolchTransaction tx = getRealm("execution").openTx(cert, ReservationExecutionTest.class, true)) {

			// verify that the machine is not reserved
			Resource machine = tx.getResourceBy("Machine", "machine1");
			BooleanParameter reservedP = machine.getParameter(BAG_PARAMETERS, PARAM_RESERVED);
			logger.info("Checking machine is not reserved initially");
			assertFalse(reservedP.getValue());
		}

		// start the execution of the activity
		StartActivityExecutionService svc = new StartActivityExecutionService();
		LocatorArgument arg = new LocatorArgument();
		arg.realm = "execution";
		arg.locator = activityLoc;

		doServiceAssertResult(cert, svc, arg);

		Thread.sleep(50L);

		try (StrolchTransaction tx = getRealm("execution").openTx(cert, ReservationExecutionTest.class, true)) {

			// and verify that the activity is in execution
			Action action = tx.findElement(activityLoc.append("reserve"));
			assertEquals(State.EXECUTED, action.getState());

			// verify that the machine is reserved
			Resource machine = tx.getResourceBy("Machine", "machine1");
			BooleanParameter reservedP = machine.getParameter(BAG_PARAMETERS, PARAM_RESERVED);
			logger.info("Checking machine is reserved, after reserve action is executed.");
			assertTrue(reservedP.getValue());
		}

		// now wait till execution should be finished
		Thread.sleep(300L);

		try (StrolchTransaction tx = getRealm("execution").openTx(cert, ReservationExecutionTest.class, true)) {

			// and now verify is executed
			Activity activity = tx.findElement(activityLoc);
			assertEquals(State.EXECUTED, activity.getState());

			// verify that the machine is not reserved anymore
			Resource machine = tx.getResourceBy("Machine", "machine1");
			BooleanParameter reservedP = machine.getParameter(BAG_PARAMETERS, PARAM_RESERVED);
			logger.info("Checking machine is released, after release action is executed.");
			assertFalse(reservedP.getValue());
		}
	}
}
