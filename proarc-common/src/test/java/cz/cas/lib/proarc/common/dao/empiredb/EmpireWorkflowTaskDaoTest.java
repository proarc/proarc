/*
 * Copyright (C) 2015 Jan Pokorsky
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

import cz.cas.lib.proarc.common.dao.ConcurrentModificationException;
import cz.cas.lib.proarc.common.workflow.model.Task;
import cz.cas.lib.proarc.common.workflow.model.Task.State;
import cz.cas.lib.proarc.common.workflow.model.TaskFilter;
import cz.cas.lib.proarc.common.workflow.model.TaskView;
import cz.cas.lib.proarc.common.workflow.model.WorkflowUserGroup;
import java.math.BigDecimal;
import java.sql.Timestamp;
import java.util.Arrays;
import java.util.List;
import org.dbunit.dataset.CompositeDataSet;
import org.dbunit.dataset.IDataSet;
import org.dbunit.dataset.ReplacementDataSet;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.assertEquals;
import static org.junit.jupiter.api.Assertions.assertNotNull;
import static org.junit.jupiter.api.Assertions.assertNull;
import static org.junit.jupiter.api.Assertions.assertThrows;

/**
 *
 * @author Jan Pokorsky
 */
public class EmpireWorkflowTaskDaoTest {

    private DbUnitSupport support;
    private ProarcDatabase schema;
    private EmpireDaoFactory daos;
    private SqlTransaction tx;
    private EmpireWorkflowTaskDao dao;
    private Timestamp dbTimestamp;

    @BeforeEach
    public void setUp() {
        support = new DbUnitSupport();
        schema = support.getEmireCfg().getSchema();
        daos = new EmpireDaoFactory(support.getEmireCfg());
        daos.init();
        tx = daos.createTransaction();
        dao = daos.createWorkflowTaskDao();
        dao.setTransaction(tx);
    }

    @AfterEach
    public void tearDown() {
        if (tx != null) {
            tx.close();
        }
    }

    private IDataSet database(IDataSet... ds) throws Exception {
        ReplacementDataSet rds = new ReplacementDataSet(new CompositeDataSet(ds));
        rds.addReplacementObject("{$user.home}", "relative/path/");
        dbTimestamp = new Timestamp(System.currentTimeMillis());
        rds.addReplacementObject("{$now}", dbTimestamp);
        return rds;
    }

    @Test
    public void testCreate() throws Exception {
        IDataSet db = database(
                support.loadFlatXmlDataStream(getClass(), "user.xml"),
                support.loadFlatXmlDataStream(getClass(), "wf_job.xml")
        );
        support.cleanInsert(support.getConnection(tx), db);
        tx.commit();

        Task task = dao.create();
        task.addCreated(dbTimestamp).addJobId(BigDecimal.ONE).addNote("note")
                .addOwnerId(BigDecimal.ONE).addPriority(1).addTypeRef("profileName")
                .setState(State.READY)
                .addTimestamp(dbTimestamp);
        dao.update(task);
        tx.commit();

        assertNotNull(task.getId());
        Task result = dao.find(task.getId());
        assertNotNull(result);
        assertEquals(result.getCreated(), task.getCreated());
        assertEquals(result.getId(), task.getId());
        assertEquals(result.getJobId(), task.getJobId());
        assertEquals(result.getNote(), task.getNote());
        assertEquals(result.getOwnerId(), task.getOwnerId());
        assertEquals(result.getPriority(), task.getPriority());
        assertEquals(result.getState(), task.getState());
        assertEquals(result.getTimestamp(), task.getTimestamp());
        assertEquals(result.getTypeRef(), task.getTypeRef());
    }

    @Test
    public void testUpdateAssignment() throws Exception {
        IDataSet db = database(
                support.loadFlatXmlDataStream(getClass(), "user.xml"),
                support.loadFlatXmlDataStream(getClass(), "wf_job.xml"),
                support.loadFlatXmlDataStream(getClass(), "wf_task.xml")
        );
        support.cleanInsert(support.getConnection(tx), db);
        var groups = daos.createWorkflowUserGroupDao();
        groups.setTransaction(tx);
        WorkflowUserGroup group = groups.create();
        group.setLabel("Scanning");
        groups.update(group);
        tx.commit();

        Task original = dao.find(BigDecimal.ONE);
        Task grouped = dao.updateAssignment(original.getId(), true, group.getId(), original.getTimestamp());
        tx.commit();
        assertEquals(group.getId(), grouped.getAssigneeGroupId());
        assertEquals(original.getOwnerId(), grouped.getOwnerId());

        Task assigned = dao.updateAssignment(grouped.getId(), false, BigDecimal.valueOf(2), grouped.getTimestamp());
        tx.commit();
        assertEquals(BigDecimal.valueOf(2), assigned.getAssigneeUserId());
        assertEquals(original.getOwnerId(), assigned.getOwnerId());
        TaskFilter filter = new TaskFilter();
        filter.setAssigneeUserId(BigDecimal.valueOf(2));
        filter.setAssigneeGroupId(group.getId());
        assertEquals(List.of(original.getId()), dao.view(filter).stream().map(Task::getId).toList());
        filter.setAssigneeUserId(BigDecimal.ONE);
        assertEquals(0, dao.view(filter).size());

        assertThrows(ConcurrentModificationException.class, () ->
                dao.updateAssignment(original.getId(), true, null, new Timestamp(0)));
        tx.rollback();
        Task unassigned = dao.updateAssignment(assigned.getId(), false, null, assigned.getTimestamp());
        tx.commit();
        Task saved = dao.find(original.getId());
        assertNull(unassigned.getAssigneeUserId());
        assertNull(saved.getAssigneeUserId());
        assertEquals(original.getOwnerId(), saved.getOwnerId());
        assertEquals(group.getId(), saved.getAssigneeGroupId());
        assertEquals(original.getState(), saved.getState());
    }

    @Test
    public void testView() throws Exception {
        IDataSet db = database(
                support.loadFlatXmlDataStream(getClass(), "user.xml"),
                support.loadFlatXmlDataStream(getClass(), "wf_job.xml"),
                support.loadFlatXmlDataStream(getClass(), "wf_task.xml")
        );
        support.cleanInsert(support.getConnection(tx), db);
        tx.commit();

        TaskFilter filter = new TaskFilter();
        filter.setJobId(BigDecimal.ONE);
        filter.setJobLabel("Monograph1");
        List<TaskView> tasks = dao.view(filter);
        assertEquals(1, tasks.size());
        TaskView t = tasks.get(0);
        assertEquals(BigDecimal.ONE, t.getId());
        assertEquals(State.STARTED, t.getState());
        assertEquals("Monograph1", t.getJobLabel());
        assertEquals("test", t.getUserName());

        filter = new TaskFilter();
        filter.setProfileName(Arrays.asList("task.id1", "task.id2"));
        tasks = dao.view(filter);
        assertEquals(2, tasks.size());
    }

}
