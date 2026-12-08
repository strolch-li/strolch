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
package li.strolch.persistence.postgresql.dao.test;

import li.strolch.db.DbException;
import li.strolch.db.DbSchemaVersionCheck;
import li.strolch.persistence.postgresql.PostgreSqlPersistenceHandler;
import li.strolch.utils.Version;
import org.junit.jupiter.api.BeforeAll;
import org.junit.jupiter.api.Test;
import org.slf4j.Logger;
import org.slf4j.LoggerFactory;

import java.io.File;
import java.sql.Connection;
import java.sql.DriverManager;
import java.sql.SQLException;
import java.text.MessageFormat;
import java.util.Arrays;

import static java.util.Comparator.comparing;
import static li.strolch.db.DbConstants.PROP_DB_HOST_OVERRIDE;
import static li.strolch.persistence.postgresql.PostgreSqlPersistenceHandler.SCRIPT_PREFIX_ARCHIVE;
import static li.strolch.persistence.postgresql.PostgreSqlPersistenceHandler.SCRIPT_PREFIX_STROLCH;
import static li.strolch.persistence.postgresql.dao.test.CachedDaoTest.*;
import static li.strolch.runtime.StrolchConstants.DEFAULT_REALM;
import static li.strolch.runtime.configuration.DbConnectionBuilder.overridePostgresqlHost;
import static org.junit.jupiter.api.Assertions.assertNotNull;

/**
 * @author Robert von Burg <eitch@eitchnet.ch>
 */
public class DbSchemaCreationTest {

	private static final Logger logger = LoggerFactory.getLogger(DbSchemaCreationTest.class);

	@BeforeAll
	public static void beforeClass() throws Exception {
		dropSchema(DbSchemaCreationTest.class.getSimpleName(), SCRIPT_PREFIX_ARCHIVE, DB_URL, DB_USERNAME, DB_PASSWORD);
		dropSchema(DbSchemaCreationTest.class.getSimpleName(), SCRIPT_PREFIX_STROLCH, DB_URL, DB_USERNAME, DB_PASSWORD);
	}

	@Test
	public void shouldCreate() throws Exception {
		create(SCRIPT_PREFIX_STROLCH);
		create(SCRIPT_PREFIX_ARCHIVE);
	}

	private void create(String scriptPrefix) throws Exception {

		logger.info("");
		logger.info("===============================================");
		logger.info("Trying to create DB schema for {}", scriptPrefix);
		logger.info("");

		String dbUrl = DB_URL;
		if (System.getProperties().containsKey(PROP_DB_HOST_OVERRIDE))
			dbUrl = overridePostgresqlHost(DbSchemaCreationTest.class.getSimpleName(), dbUrl);

		DbSchemaVersionCheck dbCheck = new DbSchemaVersionCheck(scriptPrefix, PostgreSqlPersistenceHandler.class, true,
				true, true);

		try (Connection con = DriverManager.getConnection(dbUrl, DB_USERNAME, DB_PASSWORD)) {

			// CREATE 0.1.0
			dbCheck.createSchema(con, DEFAULT_REALM, Version.valueOf("0.1.0"));

			File scriptsD = new File("src/main/resources");
			File[] scriptFiles = scriptsD.listFiles(
					f -> f.getName().startsWith(scriptPrefix) && f.getName().endsWith("_initial.sql"));
			assertNotNull(scriptFiles);
			Arrays.sort(scriptFiles, comparing(File::getName));
			for (File scriptFile : scriptFiles) {

				String name = scriptFile.getName();
				String versionS = name.substring((scriptPrefix + "_db_schema_").length(),
						name.length() - "_initial.sql".length());
				Version version = Version.valueOf(versionS);
				logger.info("Creating Version {}", version);

				dropSchema(DbSchemaCreationTest.class.getSimpleName(), scriptPrefix, dbUrl, DB_USERNAME, DB_PASSWORD);

				// CREATE
				dbCheck.createSchema(con, DEFAULT_REALM, version);
			}

		} catch (SQLException e) {
			String msg = "Failed to open DB connection to URL {0} due to: {1}";
			msg = MessageFormat.format(msg, dbUrl, e.getMessage());
			throw new DbException(msg, e);
		}
	}
}
