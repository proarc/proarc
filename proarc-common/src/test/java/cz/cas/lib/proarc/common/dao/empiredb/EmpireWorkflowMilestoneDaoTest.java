/*
 * Copyright (C) 2026 Lukas Sykora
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
import cz.cas.lib.proarc.common.dao.WorkflowItemInUseException;
import cz.cas.lib.proarc.common.workflow.WorkflowCollaborationManager;
import cz.cas.lib.proarc.common.workflow.model.Job;
import java.math.BigDecimal;
import java.sql.Date;
import java.sql.Statement;
import java.sql.Timestamp;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.*;

class EmpireWorkflowMilestoneDaoTest {

    private EmpireDaoFactory factory;
    private WorkflowCollaborationManager manager;
    private static final BigDecimal JOB = BigDecimal.ONE;
    private static final BigDecimal OTHER_JOB = BigDecimal.valueOf(2);

    @BeforeEach
    void setUp() throws Exception {
        DbUnitSupport support = new DbUnitSupport();
        factory = new EmpireDaoFactory(support.getEmireCfg());
        manager = new WorkflowCollaborationManager(factory);
        SqlTransaction tx = factory.createTransaction();
        try (Statement statement = tx.getConnection().createStatement()) {
            statement.executeUpdate("INSERT INTO PROARC_WF_JOB (ID, PROFILE_NAME, STATE, PRIORITY, LABEL, CREATED) "
                    + "VALUES (1, 'test', 'OPEN', 1, 'First job', CURRENT_TIMESTAMP), "
                    + "(2, 'test', 'OPEN', 1, 'Second job', CURRENT_TIMESTAMP)");
            tx.commit();
        } finally {
            tx.close();
        }
    }

    private Job job(BigDecimal id) {
        SqlTransaction tx = factory.createTransaction();
        try {
            var dao = factory.createWorkflowJobDao();
            dao.setTransaction(tx);
            return dao.find(id);
        } finally {
            tx.close();
        }
    }

    @Test
    void crudKeepsCreationTimeAndRejectsStaleOrInvalidEdits() {
        var first = manager.saveMilestone(null, null, "First", "Description", Date.valueOf("2027-01-31"));
        var second = manager.saveMilestone(null, null, "Second", null, null);
        assertNotNull(first.getId());
        assertNotNull(first.getCreated());
        assertNotNull(first.getTimestamp());
        assertEquals(2, manager.findMilestones(null).size());
        var found = manager.findMilestones(first.getId()).get(0);
        assertEquals("Description", found.getHint());
        assertEquals(Date.valueOf("2027-01-31"), found.getDueDate());
        var changed = manager.saveMilestone(first.getId(), first.getTimestamp(), "Changed", null, null);
        assertEquals(first.getCreated(), changed.getCreated());
        found = manager.findMilestones(first.getId()).get(0);
        assertEquals("Changed", found.getLabel());
        assertNull(found.getHint());
        assertNull(found.getDueDate());
        assertThrows(ConcurrentModificationException.class, () -> manager.saveMilestone(
                first.getId(), new Timestamp(0), "Stale", null, null));
        assertThrows(IllegalArgumentException.class, () -> manager.saveMilestone(null, null, "  ", null, null));
        assertThrows(IllegalArgumentException.class, () -> manager.saveMilestone(null, null, null, null, null));
        assertThrows(NullPointerException.class, () -> manager.saveMilestone(first.getId(), null, "Invalid", null, null));
        assertEquals("Changed", manager.findMilestones(first.getId()).get(0).getLabel());
        assertEquals(2, manager.findMilestones(null).size());
        manager.deleteMilestone(second.getId());
        assertEquals(1, manager.findMilestones(null).size());
        assertThrows(IllegalArgumentException.class, () -> manager.findMilestones(second.getId()));
        assertThrows(IllegalArgumentException.class, () -> manager.deleteMilestone(second.getId()));
    }

    @Test
    void assignmentIsSingleSupportsBothDirectionsAndRejectsStaleOrUnknownTargets() {
        var first = manager.saveMilestone(null, null, "First", null, null);
        var second = manager.saveMilestone(null, null, "Second", null, null);
        assertTrue(manager.findJobMilestone(JOB).isEmpty());
        assertTrue(manager.findMilestoneJobs(first.getId()).isEmpty());
        Job initial = job(JOB);
        Job assigned = manager.assignJobMilestone(JOB, first.getId(), initial.getTimestamp());
        manager.assignJobMilestone(OTHER_JOB, first.getId(), job(OTHER_JOB).getTimestamp());
        assertEquals(first.getId(), assigned.getMilestoneId());
        assertEquals(first.getId(), manager.findJobMilestone(JOB).get(0).getId());
        assertEquals(java.util.List.of(JOB, OTHER_JOB), manager.findMilestoneJobs(first.getId()).stream().map(Job::getId).toList());
        assertThrows(ConcurrentModificationException.class, () -> manager.assignJobMilestone(
                JOB, second.getId(), new Timestamp(0)));
        assertThrows(IllegalArgumentException.class, () -> manager.assignJobMilestone(
                JOB, BigDecimal.valueOf(999), assigned.getTimestamp()));
        assertThrows(IllegalArgumentException.class, () -> manager.assignJobMilestone(
                BigDecimal.valueOf(999), first.getId(), new Timestamp(0)));
        assertEquals(first.getId(), job(JOB).getMilestoneId());
        Job replaced = manager.assignJobMilestone(JOB, second.getId(), assigned.getTimestamp());
        assertEquals(java.util.List.of(OTHER_JOB), manager.findMilestoneJobs(first.getId()).stream().map(Job::getId).toList());
        assertEquals(java.util.List.of(JOB), manager.findMilestoneJobs(second.getId()).stream().map(Job::getId).toList());
        manager.assignJobMilestone(JOB, null, replaced.getTimestamp());
        assertTrue(manager.findJobMilestone(JOB).isEmpty());
        assertNull(job(JOB).getMilestoneId());
        assertThrows(IllegalArgumentException.class, () -> manager.findMilestoneJobs(BigDecimal.valueOf(999)));
        assertThrows(IllegalArgumentException.class, () -> manager.findJobMilestone(BigDecimal.valueOf(999)));
    }

    @Test
    void usedMilestoneCannotBeDeletedAndJobsStayUnchanged() {
        var milestone = manager.saveMilestone(null, null, "Release", null, null);
        Job assigned = manager.assignJobMilestone(JOB, milestone.getId(), job(JOB).getTimestamp());
        Job otherAssigned = manager.assignJobMilestone(OTHER_JOB, milestone.getId(), job(OTHER_JOB).getTimestamp());
        var inUse = assertThrows(WorkflowItemInUseException.class, () -> manager.deleteMilestone(milestone.getId()));
        assertTrue(inUse.getMessage().contains("used by a workflow job"));
        assertEquals(1, manager.findMilestones(null).size());
        assertEquals(milestone.getId(), job(JOB).getMilestoneId());
        assertEquals(milestone.getId(), job(OTHER_JOB).getMilestoneId());
        assertEquals(assigned.getTimestamp(), job(JOB).getTimestamp());
        assertEquals(otherAssigned.getTimestamp(), job(OTHER_JOB).getTimestamp());
        assertEquals("First job", job(JOB).getLabel());
        assertEquals("Second job", job(OTHER_JOB).getLabel());
        manager.assignJobMilestone(JOB, null, assigned.getTimestamp());
        assertThrows(WorkflowItemInUseException.class, () -> manager.deleteMilestone(milestone.getId()));
        manager.assignJobMilestone(OTHER_JOB, null, otherAssigned.getTimestamp());
        manager.deleteMilestone(milestone.getId());
        assertTrue(manager.findMilestones(null).isEmpty());
    }

    @Test
    void deletionWaitsForConcurrentAssignmentAndThenRejectsIt() throws Exception {
        var milestone = manager.saveMilestone(null, null, "Release", null, null);
        Job original = job(JOB);
        SqlTransaction pending = factory.createTransaction();
        var executor = java.util.concurrent.Executors.newSingleThreadExecutor();
        try {
            var jobs = factory.createWorkflowJobDao();
            jobs.setTransaction(pending);
            jobs.assignMilestone(JOB, milestone.getId(), original.getTimestamp());
            var started = new java.util.concurrent.CountDownLatch(1);
            var deletion = executor.submit(() -> {
                started.countDown();
                return assertThrows(WorkflowItemInUseException.class, () -> manager.deleteMilestone(milestone.getId()));
            });
            assertTrue(started.await(5, java.util.concurrent.TimeUnit.SECONDS));
            assertThrows(java.util.concurrent.TimeoutException.class,
                    () -> deletion.get(200, java.util.concurrent.TimeUnit.MILLISECONDS));
            pending.commit();
            assertTrue(deletion.get(5, java.util.concurrent.TimeUnit.SECONDS).getMessage().contains("used by a workflow job"));
            assertEquals(milestone.getId(), job(JOB).getMilestoneId());
            assertEquals(1, manager.findMilestones(null).size());
        } finally {
            pending.rollback();
            pending.close();
            executor.shutdownNow();
        }
    }

    @Test
    void rollingBackUnusedMilestoneDeletionRestoresMilestone() {
        var milestone = manager.saveMilestone(null, null, "Release", null, null);
        SqlTransaction tx = factory.createTransaction();
        try {
            var dao = factory.createWorkflowMilestoneDao();
            dao.setTransaction(tx);
            dao.delete(milestone.getId());
            tx.rollback();
        } finally {
            tx.close();
        }
        assertNull(job(JOB).getMilestoneId());
        assertEquals(1, manager.findMilestones(null).size());
    }
}
