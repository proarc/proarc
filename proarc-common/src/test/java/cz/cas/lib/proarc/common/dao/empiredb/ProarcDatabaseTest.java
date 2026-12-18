/*
 * Copyright (C) 2013 Jan Pokorsky
 *
 * This program is free software: you can redistribute it and/or modify
 * it under the terms of the GNU General Public License as published by
 * the Free Software Foundation, either version 3 of the License, or
 * (at your option) any later version.
 *
 * This program is distributed in the hope that it will be useful,
 * but WITHOUT ANY WARRANTY; without even the implied warranty of
 * MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE. See the
 * GNU General Public License for more details.
 *
 * You should have received a copy of the GNU General Public License
 * along with this program. If not, see <http://www.gnu.org/licenses/>.
 */
package cz.cas.lib.proarc.common.dao.empiredb;

import java.sql.Connection;
import java.sql.ResultSet;
import java.sql.SQLException;
import java.sql.Savepoint;
import java.sql.Statement;
import org.apache.empire.db.DBCmdType;
import org.apache.empire.db.DBDatabase;
import org.apache.empire.db.DBDatabaseDriver;
import org.apache.empire.db.DBRelation;
import org.apache.empire.db.DBSQLScript;
import org.apache.empire.db.DBTable;
import org.dbunit.database.IDatabaseConnection;
import org.dbunit.dataset.IDataSet;
import org.dbunit.operation.DatabaseOperation;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertFalse;
import static org.junit.jupiter.api.Assertions.assertTrue;
import static org.junit.jupiter.api.Assertions.assertThrows;

/**
 *
 * @author Jan Pokorsky
 */
public class ProarcDatabaseTest {

    private DbUnitSupport support;
    private ProarcDatabase schema;
    private EmpireConfiguration emireCfg;
    private DBDatabaseDriver driver;

    @BeforeEach
    public void setUp() {
        support = new DbUnitSupport();
        emireCfg = support.getEmireCfg();
        schema = emireCfg.getSchema();
        driver = emireCfg.getDriver();
    }

    @AfterEach
    public void tearDown() {
    }

    @Test
    public void testCreateSchemaScript() throws Exception {
        Connection conn = emireCfg.getConnection();
        try {
            schema.open(driver, conn);
            DBSQLScript script = new DBSQLScript();
            schema.getCreateDDLScript(schema.getDriver(), script);
            System.out.println("### create script:\n" + script);
        } finally {
            conn.close();
        }
    }

    @Test
    public void testDropSchemaScript() throws Exception {
        Connection conn = emireCfg.getConnection();
        try {
            schema.open(driver, conn);
            DBSQLScript script = new DBSQLScript();
            dropConstraints(schema, script);
            dropTables(schema, script);
            System.out.println("### drop script:\n" + script);
        } finally {
            conn.close();
        }
    }

    @Test
    public void testInit() throws Exception {
        // clear DB
        dropSchema(schema);
        schema.init(emireCfg);
    }

    @Test
    public void testUpgrade() throws Exception {
        ProarcDatabaseV1 v1 = new ProarcDatabaseV1();
        ProarcDatabaseV2 v2 = new ProarcDatabaseV2();
        ProarcDatabaseV3 v3 = new ProarcDatabaseV3();
        ProarcDatabaseV4 v4 = new ProarcDatabaseV4();
        final IDatabaseConnection con = support.getConnection();
        try {
            // clear DB
            dropSchema(schema);
            dropSchema(v4);
            dropSchema(v3);
            dropSchema(v2);
            dropSchema(v1);
            v1.init(emireCfg);
            assertEquals(1, ProarcDatabase.schemaExists(schema, con.getConnection()));

            IDataSet db = support.loadFlatXmlDataStream(getClass(), "proarc_v1.xml", true);
            try {
                DatabaseOperation.INSERT.execute(con, db);
                con.getConnection().commit();
            } finally {
                support.clearDtdSchema();
            }
            schema.init(emireCfg);
            assertEquals(ProarcDatabase.VERSION, ProarcDatabase.schemaExists(schema, con.getConnection()));
        } finally {
            con.close();
            dropSchema(schema);
            dropSchema(v1);
        }
    }

    @Test
    public void testUpgradeFromVersion22DisablesReviewPermission() throws Exception {
        ProarcDatabaseV22 oldSchema = new ProarcDatabaseV22();
        dropSchema(schema);
        oldSchema.init(emireCfg);
        try (Connection conn = emireCfg.getConnection();
                java.sql.Statement statement = conn.createStatement()) {
            statement.executeUpdate("INSERT INTO PROARC_USERS (USERNAME, SURNAME, HOME, PREPARE_BATCH_FUNCTION, SYS_ADMIN_FUNCTION) "
                    + "VALUES ('admin', 'Admin', 'admin', TRUE, TRUE)");
            conn.commit();
        }

        schema.init(emireCfg);
        // A second initialization must not rerun the migration.
        schema.init(emireCfg);
        try (Connection conn = emireCfg.getConnection();
                java.sql.Statement statement = conn.createStatement()) {
            assertEquals(ProarcDatabase.VERSION, ProarcDatabase.schemaExists(schema, conn));
            try (java.sql.ResultSet result = statement.executeQuery(
                    "SELECT CHECK_BATCH_FUNCTION, PREPARE_BATCH_FUNCTION, SYS_ADMIN_FUNCTION FROM PROARC_USERS")) {
                assertTrue(result.next());
                assertFalse(result.getBoolean(1));
                assertFalse(result.wasNull());
                assertTrue(result.getBoolean(2));
                assertTrue(result.getBoolean(3));
            }
            statement.executeUpdate("INSERT INTO PROARC_USERS (USERNAME, SURNAME, HOME) VALUES ('new', 'New', 'new')");
            try (java.sql.ResultSet result = statement.executeQuery(
                    "SELECT CHECK_BATCH_FUNCTION FROM PROARC_USERS WHERE USERNAME = 'new'")) {
                assertTrue(result.next());
                assertFalse(result.getBoolean(1));
                assertFalse(result.wasNull());
            }
        }
    }

    @Test
    public void testWorkflowTablesOnFreshDatabase() throws Exception {
        dropSchema(schema);
        schema.init(emireCfg);
        try (Connection conn = emireCfg.getConnection()) {
            verifyWorkflowTables(conn);
        }
    }

    @Test
    public void testUpgradeFromVersion23PreservesDataAndCreatesWorkflowTables() throws Exception {
        dropSchema(schema);
        new ProarcDatabaseV23().init(emireCfg);
        try (Connection conn = emireCfg.getConnection(); Statement statement = conn.createStatement()) {
            assertEquals(23, ProarcDatabase.schemaExists(schema, conn));
            statement.executeUpdate("INSERT INTO PROARC_USERS (USERNAME, SURNAME, HOME) "
                    + "VALUES ('existing', 'Existing', 'existing')");
            statement.executeUpdate("INSERT INTO PROARC_GROUPS (NAME, TITLE) VALUES ('existing', 'Existing group')");
            statement.executeUpdate("INSERT INTO PROARC_WF_JOB (PROFILE_NAME, STATE, PRIORITY, LABEL, CREATED) "
                    + "VALUES ('existing', 'OPEN', 1, 'Existing job', CURRENT_TIMESTAMP)");
            conn.commit();
        }
        schema.init(emireCfg);
        // Reopening an upgraded database must not attempt to create the tables again.
        schema.init(emireCfg);
        try (Connection conn = emireCfg.getConnection(); Statement statement = conn.createStatement()) {
            assertEquals(ProarcDatabase.VERSION, ProarcDatabase.schemaExists(schema, conn));
            assertCount(statement, "SELECT COUNT(*) FROM PROARC_USERS WHERE USERNAME = 'existing'", 1);
            assertCount(statement, "SELECT COUNT(*) FROM PROARC_GROUPS WHERE NAME = 'existing'", 1);
            assertCount(statement, "SELECT COUNT(*) FROM PROARC_WF_JOB WHERE LABEL = 'Existing job'", 1);
            verifyWorkflowTables(conn);
        }
    }

    private void verifyWorkflowTables(Connection conn) throws Exception {
        try (Statement statement = conn.createStatement()) {
            statement.executeUpdate("INSERT INTO PROARC_USERS (USERID, USERNAME, SURNAME, HOME) "
                    + "VALUES (101, 'first', 'First', 'first'), (102, 'second', 'Second', 'second')");
            statement.executeUpdate("INSERT INTO PROARC_WF_JOB (ID, PROFILE_NAME, STATE, PRIORITY, LABEL, CREATED) "
                    + "VALUES (101, 'test', 'OPEN', 1, 'First job', CURRENT_TIMESTAMP), "
                    + "(102, 'test', 'OPEN', 1, 'Second job', CURRENT_TIMESTAMP)");
            statement.executeUpdate("INSERT INTO PROARC_WF_USERGROUP (ID, LABEL, HINT, NOTE) "
                    + "VALUES (101, 'First group', 'Help', 'Note'), (102, 'Second group', NULL, NULL)");
            statement.executeUpdate("INSERT INTO PROARC_WF_USERGROUP_MEMBER (GROUP_ID, USER_ID) "
                    + "VALUES (101, 101), (101, 102), (102, 101)");
            statement.executeUpdate("INSERT INTO PROARC_WF_LABEL (ID, LABEL, COLOR) "
                    + "VALUES (101, 'First label', '#FF0000'), (102, 'Second label', '#00FF00')");
            statement.executeUpdate("INSERT INTO PROARC_WF_JOB_LABEL (JOB_ID, LABEL_ID) "
                    + "VALUES (101, 101), (101, 102), (102, 101)");
            assertCount(statement, "SELECT COUNT(*) FROM PROARC_WF_USERGROUP_MEMBER WHERE USER_ID = 101", 2);
            assertCount(statement, "SELECT COUNT(*) FROM PROARC_WF_JOB_LABEL WHERE JOB_ID = 101", 2);
            assertCount(statement, "SELECT COUNT(*) FROM PROARC_WF_JOB_LABEL WHERE LABEL_ID = 101", 2);
            assertCount(statement, "SELECT COUNT(*) FROM PROARC_WF_USERGROUP "
                    + "WHERE CREATED IS NOT NULL AND TIMESTAMP IS NOT NULL", 2);
            assertCount(statement, "SELECT COUNT(*) FROM PROARC_WF_LABEL "
                    + "WHERE CREATED IS NOT NULL AND TIMESTAMP IS NOT NULL", 2);
            // Deliberately insert messages out of order, including equal creation times.
            statement.executeUpdate("INSERT INTO PROARC_WF_CONVERSATION (ID, CREATED, COMMENT, JOB_ID, USER_ID) "
                    + "VALUES (103, '2026-12-03 12:00:00', 'Newest', 101, 102), "
                    + "(102, '2026-12-03 11:00:00', 'Second', 101, 102), "
                    + "(101, '2026-12-03 11:00:00', 'First', 101, 101)");
            try (ResultSet result = statement.executeQuery(
                    "SELECT ID FROM PROARC_WF_CONVERSATION WHERE JOB_ID = 101 ORDER BY CREATED ASC, ID ASC")) {
                for (int id = 101; id <= 103; id++) {
                    assertTrue(result.next());
                    assertEquals(id, result.getInt(1));
                }
                assertFalse(result.next());
            }
            statement.executeUpdate("INSERT INTO PROARC_NOTIFICATION (LABEL, JOB_ID, USER_ID, CONVERSATION_ID) "
                    + "VALUES ('New message', 101, 101, 103), ('New message', 101, 102, 103)");
            assertCount(statement, "SELECT COUNT(*) FROM PROARC_NOTIFICATION "
                    + "WHERE STATE = 'UNREAD' AND TIMESTAMP IS NOT NULL", 2);
            statement.executeUpdate("UPDATE PROARC_NOTIFICATION SET STATE = 'READ' WHERE USER_ID = 101");
            assertCount(statement, "SELECT COUNT(*) FROM PROARC_NOTIFICATION WHERE USER_ID = 101 AND STATE = 'UNREAD'", 0);
            assertCount(statement, "SELECT COUNT(*) FROM PROARC_NOTIFICATION WHERE USER_ID = 102 AND STATE = 'UNREAD'", 1);
            assertRejected(conn, "INSERT INTO PROARC_WF_USERGROUP_MEMBER VALUES (101, 101)");
            assertRejected(conn, "INSERT INTO PROARC_WF_USERGROUP_MEMBER VALUES (999, 101)");
            assertRejected(conn, "INSERT INTO PROARC_WF_USERGROUP_MEMBER VALUES (101, 999)");
            assertRejected(conn, "INSERT INTO PROARC_WF_JOB_LABEL VALUES (101, 101)");
            assertRejected(conn, "INSERT INTO PROARC_WF_JOB_LABEL VALUES (999, 101)");
            assertRejected(conn, "INSERT INTO PROARC_WF_JOB_LABEL VALUES (101, 999)");
            assertRejected(conn, "INSERT INTO PROARC_WF_CONVERSATION (COMMENT, JOB_ID, USER_ID) VALUES ('Invalid', 999, 101)");
            assertRejected(conn, "INSERT INTO PROARC_WF_CONVERSATION (COMMENT, JOB_ID, USER_ID) VALUES ('Invalid', 101, 999)");
            assertRejected(conn, "INSERT INTO PROARC_NOTIFICATION (LABEL, JOB_ID, USER_ID, CONVERSATION_ID) "
                    + "VALUES ('Duplicate', 101, 101, 103)");
            assertRejected(conn, "INSERT INTO PROARC_NOTIFICATION (LABEL, JOB_ID, USER_ID, CONVERSATION_ID) "
                    + "VALUES ('Invalid', 999, 101, 101)");
            assertRejected(conn, "INSERT INTO PROARC_NOTIFICATION (LABEL, JOB_ID, USER_ID, CONVERSATION_ID) "
                    + "VALUES ('Invalid', 101, 999, 101)");
            assertRejected(conn, "INSERT INTO PROARC_NOTIFICATION (LABEL, JOB_ID, USER_ID, CONVERSATION_ID) "
                    + "VALUES ('Invalid', 101, 101, 999)");
        }
        conn.rollback();
    }

    @Test
    public void testUpgradeFromVersion25PreservesNotificationAndAllowsSystemWithoutJob() throws Exception {
        dropSchema(schema);
        new ProarcDatabaseV25().init(emireCfg);
        try (Connection conn = emireCfg.getConnection(); Statement statement = conn.createStatement()) {
            statement.executeUpdate("INSERT INTO PROARC_USERS (USERID, USERNAME, SURNAME, HOME) "
                    + "VALUES (101, 'existing', 'Existing', 'existing')");
            statement.executeUpdate("INSERT INTO PROARC_WF_JOB (ID, PROFILE_NAME, STATE, PRIORITY, LABEL, CREATED) "
                    + "VALUES (101, 'test', 'OPEN', 1, 'Existing job', CURRENT_TIMESTAMP)");
            statement.executeUpdate("INSERT INTO PROARC_WF_CONVERSATION (ID, COMMENT, JOB_ID, USER_ID) "
                    + "VALUES (101, 'Existing comment', 101, 101)");
            statement.executeUpdate("INSERT INTO PROARC_NOTIFICATION (LABEL, JOB_ID, USER_ID, CONVERSATION_ID) "
                    + "VALUES ('Existing notification', 101, 101, 101)");
            conn.commit();
        }
        schema.init(emireCfg);
        schema.init(emireCfg);
        try (Connection conn = emireCfg.getConnection(); Statement statement = conn.createStatement()) {
            assertCount(statement, "SELECT COUNT(*) FROM PROARC_NOTIFICATION WHERE NOTIFICATION_GROUP = 'komentarWf' "
                    + "AND LABEL = 'Existing notification' AND JOB_ID = 101 AND CONVERSATION_ID = 101", 1);
            statement.executeUpdate("INSERT INTO PROARC_WF_CONVERSATION (ID, COMMENT, JOB_ID, USER_ID) "
                    + "VALUES (102, 'General message', NULL, 101)");
            statement.executeUpdate("INSERT INTO PROARC_NOTIFICATION (LABEL, USER_ID, NOTIFICATION_GROUP, CONVERSATION_ID) "
                    + "VALUES ('Disk full', 101, 'system', NULL), ('General chat', 101, 'obecnyChat', 102)");
            assertCount(statement, "SELECT COUNT(*) FROM PROARC_NOTIFICATION WHERE JOB_ID IS NULL "
                    + "AND CONVERSATION_ID IS NULL", 1);
            assertCount(statement, "SELECT COUNT(*) FROM PROARC_NOTIFICATION WHERE JOB_ID IS NULL "
                    + "AND CONVERSATION_ID = 102 AND NOTIFICATION_GROUP = 'obecnyChat'", 1);
        }
    }

    @Test
    public void testUpgradeFromVersion26CreatesPreferencesWithEnabledDefaults() throws Exception {
        dropSchema(schema);
        new ProarcDatabaseV26().init(emireCfg);
        try (Connection conn = emireCfg.getConnection(); Statement statement = conn.createStatement()) {
            assertEquals(26, ProarcDatabase.schemaExists(schema, conn));
            statement.executeUpdate("INSERT INTO PROARC_USERS (USERID, USERNAME, SURNAME, HOME) "
                    + "VALUES (101, 'existing', 'Existing', 'existing')");
            conn.commit();
        }
        schema.init(emireCfg);
        try (Connection conn = emireCfg.getConnection(); Statement statement = conn.createStatement()) {
            assertEquals(ProarcDatabase.VERSION, ProarcDatabase.schemaExists(schema, conn));
            assertCount(statement, "SELECT COUNT(*) FROM PROARC_USERS WHERE USERID = 101", 1);
            assertCount(statement, "SELECT COUNT(*) FROM PROARC_NOTIFICATION_PREFERENCE", 0);
            statement.executeUpdate("INSERT INTO PROARC_NOTIFICATION_PREFERENCE (USER_ID) VALUES (101)");
            try (ResultSet row = statement.executeQuery(
                    "SELECT WORKFLOW_ENABLED, CHAT_ENABLED FROM PROARC_NOTIFICATION_PREFERENCE WHERE USER_ID = 101")) {
                assertTrue(row.next());
                assertTrue(row.getBoolean(1));
                assertTrue(row.getBoolean(2));
            }
            statement.executeUpdate("UPDATE PROARC_NOTIFICATION_PREFERENCE SET CHAT_ENABLED = FALSE WHERE USER_ID = 101");
            conn.commit();
        }
        schema.init(emireCfg);
        try (Connection conn = emireCfg.getConnection(); Statement statement = conn.createStatement()) {
            assertCount(statement, "SELECT COUNT(*) FROM PROARC_NOTIFICATION_PREFERENCE WHERE CHAT_ENABLED = FALSE", 1);
        }
    }

    @Test
    public void testMilestonesOnFreshDatabase() throws Exception {
        dropSchema(schema);
        schema.init(emireCfg);
        try (Connection conn = emireCfg.getConnection()) {
            verifyMilestones(conn);
        }
    }

    @Test
    public void testUpgradeFromVersion27PreservesDataAndCreatesMilestones() throws Exception {
        dropSchema(schema);
        new ProarcDatabaseV27().init(emireCfg);
        try (Connection conn = emireCfg.getConnection(); Statement statement = conn.createStatement()) {
            assertEquals(27, ProarcDatabase.schemaExists(schema, conn));
            statement.executeUpdate("INSERT INTO PROARC_WF_JOB (PROFILE_NAME, STATE, PRIORITY, LABEL, CREATED) "
                    + "VALUES ('existing', 'OPEN', 1, 'Existing job', CURRENT_TIMESTAMP)");
            conn.commit();
        }
        schema.init(emireCfg);
        schema.init(emireCfg);
        try (Connection conn = emireCfg.getConnection(); Statement statement = conn.createStatement()) {
            assertEquals(ProarcDatabase.VERSION, ProarcDatabase.schemaExists(schema, conn));
            assertCount(statement, "SELECT COUNT(*) FROM PROARC_WF_JOB WHERE LABEL = 'Existing job' "
                    + "AND MILESTONE_ID IS NULL", 1);
            verifyMilestones(conn);
        }
    }

    @Test
    public void testUpgradeCopiesAssignmentsToTheCurrentTask() throws Exception {
        dropSchema(schema);
        new ProarcDatabaseV27().init(emireCfg);
        try (Connection conn = emireCfg.getConnection(); Statement statement = conn.createStatement()) {
            statement.executeUpdate("""
                    INSERT INTO proarc_users (userid, username, surname, home)
                    VALUES (20, 'first', 'First', 'first'), (21, 'scanner', 'Scanner', 'scanner'),
                           (30, 'second', 'Second', 'second')
                    """);
            statement.executeUpdate("INSERT INTO PROARC_WF_USERGROUP (ID, LABEL) VALUES (9, 'Scanning')");
            statement.executeUpdate("""
                    INSERT INTO proarc_wf_job (id, profile_name, state, priority, label, created, group_id, owner_id)
                    VALUES (101, 'test', 'OPEN', 1, 'First', CURRENT_TIMESTAMP, 9, 20),
                           (102, 'test', 'OPEN', 1, 'Second', CURRENT_TIMESTAMP, 9, 30)
                    """);
            statement.executeUpdate("""
                    INSERT INTO proarc_wf_task (id, job_id, type_ref, state, priority, created, "ORDER", owner_id)
                    VALUES (201, 101, 'test', 'READY', 1, CURRENT_TIMESTAMP, 1, NULL),
                           (202, 101, 'test', 'STARTED', 1, CURRENT_TIMESTAMP, 2, 21),
                           (203, 101, 'test', 'STARTED', 1, CURRENT_TIMESTAMP, 3, NULL),
                           (204, 102, 'test', 'READY', 1, CURRENT_TIMESTAMP, 1, NULL),
                           (205, 102, 'test', 'FINISHED', 1, CURRENT_TIMESTAMP, 0, NULL),
                           (206, 102, 'test', 'FINISHED', 1, CURRENT_TIMESTAMP, 0, 21),
                           (207, 102, 'test', 'WAITING', 1, CURRENT_TIMESTAMP, 4, 20)
                    """);
            conn.commit();
        }

        schema.init(emireCfg);
        schema.init(emireCfg);
        try (Connection conn = emireCfg.getConnection(); Statement statement = conn.createStatement()) {
            assertEquals(ProarcDatabase.VERSION, ProarcDatabase.schemaExists(schema, conn));
            assertCount(statement, "SELECT COUNT(*) FROM proarc_wf_task WHERE id = 202 AND assignee_group_id = 9 AND assignee_user_id = 21 AND owner_id IS NULL", 1);
            assertCount(statement, "SELECT COUNT(*) FROM proarc_wf_task WHERE id = 204 AND assignee_group_id = 9 AND assignee_user_id = 30 AND owner_id IS NULL", 1);
            assertCount(statement, "SELECT COUNT(*) FROM proarc_wf_task WHERE id IN (201, 203, 205) "
                    + "AND assignee_group_id IS NULL AND assignee_user_id IS NULL AND owner_id IS NULL", 3);
            assertCount(statement, "SELECT COUNT(*) FROM proarc_wf_task WHERE id = 206 AND owner_id = 21 AND assignee_user_id = 21", 1);
            assertCount(statement, "SELECT COUNT(*) FROM proarc_wf_task WHERE id = 207 AND owner_id IS NULL AND assignee_user_id = 20", 1);
            assertRejected(conn, "UPDATE proarc_wf_task SET assignee_group_id = 999 WHERE id = 202");
            assertRejected(conn, "UPDATE proarc_wf_task SET assignee_user_id = 999 WHERE id = 202");
        }
    }

    private void verifyMilestones(Connection conn) throws Exception {
        try (Statement statement = conn.createStatement()) {
            statement.executeUpdate("INSERT INTO PROARC_WF_JOB (ID, PROFILE_NAME, STATE, PRIORITY, LABEL, CREATED) "
                    + "VALUES (101, 'test', 'OPEN', 1, 'First', CURRENT_TIMESTAMP), "
                    + "(102, 'test', 'OPEN', 1, 'Second', CURRENT_TIMESTAMP)");
            statement.executeUpdate("INSERT INTO PROARC_WF_MILESTONE (LABEL, HINT, DUE_DATE) "
                    + "VALUES ('Release', 'Description', '2027-01-31'), ('Later', NULL, NULL)");
            int first;
            int second;
            try (ResultSet rows = statement.executeQuery("SELECT ID FROM PROARC_WF_MILESTONE ORDER BY ID")) {
                assertTrue(rows.next());
                first = rows.getInt(1);
                assertTrue(rows.next());
                second = rows.getInt(1);
            }
            assertCount(statement, "SELECT COUNT(*) FROM PROARC_WF_MILESTONE "
                    + "WHERE CREATED IS NOT NULL AND TIMESTAMP IS NOT NULL", 2);
            assertCount(statement, "SELECT COUNT(*) FROM PROARC_WF_JOB WHERE ID IN (101, 102) "
                    + "AND MILESTONE_ID IS NULL", 2);
            assertCount(statement, "SELECT COUNT(*) FROM information_schema.tables "
                    + "WHERE table_schema = 'public' AND table_name = 'proarc_wf_job_milestone'", 0);
            assertCount(statement, "SELECT COUNT(*) FROM pg_indexes WHERE schemaname = 'public' "
                    + "AND indexname = 'proarc_wf_job_milestone_idx'", 1);
            statement.executeUpdate("UPDATE PROARC_WF_JOB SET MILESTONE_ID = " + first + " WHERE ID IN (101, 102)");
            assertCount(statement, "SELECT COUNT(*) FROM PROARC_WF_JOB WHERE MILESTONE_ID = " + first, 2);
            assertRejected(conn, "UPDATE PROARC_WF_JOB SET MILESTONE_ID = 999 WHERE ID = 101");
            assertRejected(conn, "INSERT INTO PROARC_WF_MILESTONE (LABEL) VALUES (NULL)");
            assertRejected(conn, "DELETE FROM PROARC_WF_MILESTONE WHERE ID = " + first);
            statement.executeUpdate("UPDATE PROARC_WF_JOB SET MILESTONE_ID = " + second + " WHERE ID = 101");
            assertCount(statement, "SELECT COUNT(*) FROM PROARC_WF_JOB WHERE MILESTONE_ID = " + second, 1);
            assertCount(statement, "SELECT COUNT(*) FROM PROARC_WF_JOB WHERE MILESTONE_ID = " + first, 1);
            statement.executeUpdate("UPDATE PROARC_WF_JOB SET MILESTONE_ID = NULL WHERE ID = 101");
            assertCount(statement, "SELECT COUNT(*) FROM PROARC_WF_JOB WHERE ID = 101 AND MILESTONE_ID IS NULL", 1);
            statement.executeUpdate("DELETE FROM PROARC_WF_MILESTONE WHERE ID = " + second);
            statement.executeUpdate("DELETE FROM PROARC_WF_JOB WHERE ID = 102");
            statement.executeUpdate("DELETE FROM PROARC_WF_MILESTONE WHERE ID = " + first);
        }
        conn.rollback();
    }

    private void assertCount(Statement statement, String query, int expected) throws SQLException {
        try (ResultSet result = statement.executeQuery(query)) {
            assertTrue(result.next());
            assertEquals(expected, result.getInt(1));
        }
    }

    private void assertRejected(Connection conn, String sql) throws SQLException {
        Savepoint savepoint = conn.setSavepoint();
        try (Statement statement = conn.createStatement()) {
            assertThrows(SQLException.class, () -> statement.executeUpdate(sql));
        } finally {
            conn.rollback(savepoint);
            conn.releaseSavepoint(savepoint);
        }
    }

    @Test
    public void testSchemaExists() throws Exception {
        schema.init(emireCfg);
        Connection c = emireCfg.getConnection();
        try {
            boolean result = ProarcDatabase.schemaExists(schema, c) > 0;
            assertTrue(result);
        } finally {
            c.close();
        }
    }

    @Test
    public void testSchemaNotExists() throws Exception {
        dropSchema(schema);
        Connection c = emireCfg.getConnection();
        try {
            boolean result = ProarcDatabase.schemaExists(schema, c) > 0;
            assertFalse(result);
        } finally {
            c.close();
        }
    }

    private void dropSchema(DBDatabase schema) throws Exception {
        Connection conn = emireCfg.getConnection();
        try {
            schema.open(driver, conn);
            DBSQLScript script = new DBSQLScript();
            dropConstraints(schema, script);
            dropTables(schema, script);
//            System.out.println("### drop script:\n" + script);
            conn.setAutoCommit(true);
            try {
                script.executeAll(driver, conn, true);
            } finally {
                conn.setAutoCommit(false);
            }
        } finally {
            conn.close();
        }
    }

    private void dropTables(DBDatabase schema, DBSQLScript script) {
        for (DBTable table : schema.getTables()) {
            driver.getDDLScript(DBCmdType.DROP, table, script);
        }
    }

    private void dropConstraints(DBDatabase schema, DBSQLScript script) {
        for (DBRelation relation : schema.getRelations()) {
            EmpireUtils.dropRelation(relation, driver, script);
        }
    }

}
