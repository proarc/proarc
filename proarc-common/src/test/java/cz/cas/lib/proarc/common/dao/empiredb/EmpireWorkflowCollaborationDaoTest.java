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
import cz.cas.lib.proarc.common.notification.Notification;
import cz.cas.lib.proarc.common.workflow.model.WorkflowConversation;
import cz.cas.lib.proarc.common.workflow.model.WorkflowLabel;
import cz.cas.lib.proarc.common.workflow.model.WorkflowUserGroup;
import cz.cas.lib.proarc.common.workflow.WorkflowCollaborationManager;
import java.math.BigDecimal;
import java.sql.Statement;
import java.sql.Timestamp;
import java.util.List;
import java.util.concurrent.CountDownLatch;
import java.util.concurrent.ExecutorService;
import java.util.concurrent.Executors;
import java.util.concurrent.Future;
import java.util.concurrent.TimeUnit;
import java.util.concurrent.TimeoutException;
import org.junit.jupiter.api.AfterEach;
import org.junit.jupiter.api.BeforeEach;
import org.junit.jupiter.api.Test;

import static org.junit.jupiter.api.Assertions.*;

public class EmpireWorkflowCollaborationDaoTest {

    private EmpireDaoFactory factory;
    private SqlTransaction tx;
    private EmpireWorkflowUserGroupDao groups;
    private EmpireWorkflowLabelDao labels;
    private EmpireWorkflowConversationDao conversations;
    private EmpireNotificationDao notifications;

    private static final BigDecimal JOB = BigDecimal.ONE;
    private static final BigDecimal OTHER_JOB = BigDecimal.valueOf(2);

    @BeforeEach
    public void setUp() throws Exception {
        DbUnitSupport support = new DbUnitSupport();
        factory = new EmpireDaoFactory(support.getEmireCfg());
        tx = factory.createTransaction();
        groups = factory.createWorkflowUserGroupDao();
        labels = factory.createWorkflowLabelDao();
        conversations = factory.createWorkflowConversationDao();
        notifications = factory.createNotificationDao();
        groups.setTransaction(tx);
        labels.setTransaction(tx);
        conversations.setTransaction(tx);
        notifications.setTransaction(tx);
        try (Statement statement = tx.getConnection().createStatement()) {
            statement.executeUpdate("INSERT INTO PROARC_USERS (USERID, USERNAME, SURNAME, HOME) "
                    + "VALUES (1, 'first', 'First', 'first'), (2, 'second', 'Second', 'second'), "
                    + "(3, 'third', 'Third', 'third'), (4, 'observer', 'Observer', 'observer')");
            statement.executeUpdate("INSERT INTO PROARC_WF_JOB (ID, PROFILE_NAME, STATE, PRIORITY, LABEL, CREATED) "
                    + "VALUES (1, 'test', 'OPEN', 1, 'First job', CURRENT_TIMESTAMP), "
                    + "(2, 'test', 'OPEN', 1, 'Second job', CURRENT_TIMESTAMP)");
        }
        tx.commit();
    }

    @AfterEach
    public void tearDown() {
        if (tx != null) {
            tx.rollback();
            tx.close();
        }
    }

    @Test
    public void groupsSupportMembershipsUpdatesAndDeletion() {
        WorkflowUserGroup first = group("First");
        WorkflowUserGroup second = group("Second");
        assertNotNull(first.getId());
        assertNotNull(first.getCreated());
        assertNotNull(first.getTimestamp());
        assertEquals("Help", groups.find(first.getId()).getHint());
        assertEquals("Note", groups.find(first.getId()).getNote());
        assertEquals(2, groups.findAll().size());
        assertTrue(groups.findByUserId(4).isEmpty());

        groups.addMember(first.getId(), 1);
        groups.addMember(first.getId(), 2);
        groups.addMember(second.getId(), 1);
        assertEquals(List.of(1, 2), groups.findMemberIds(first.getId()));
        assertEquals(2, groups.findByUserId(1).size());
        groups.removeMember(first.getId(), 2);
        assertTrue(groups.findByUserId(2).isEmpty());

        Timestamp created = first.getCreated();
        first.setCreated(new Timestamp(0));
        first.setLabel("Changed");
        groups.update(first);
        assertEquals(created, groups.find(first.getId()).getCreated());
        assertEquals("Changed", groups.find(first.getId()).getLabel());
        WorkflowUserGroup stale = groups.find(first.getId());
        stale.setTimestamp(new Timestamp(0));
        stale.setLabel("Stale");
        assertThrows(ConcurrentModificationException.class, () -> groups.update(stale));

        groups.delete(first.getId());
        assertNull(groups.find(first.getId()));
        assertTrue(groups.findMemberIds(first.getId()).isEmpty());
        assertEquals(1, groups.findByUserId(1).size());
    }

    @Test
    public void labelsSupportManyJobsUpdatesAndDeletion() {
        WorkflowLabel first = label("First");
        WorkflowLabel second = label("Second");
        assertNotNull(first.getId());
        assertNotNull(first.getCreated());
        assertNotNull(first.getTimestamp());
        assertEquals("#AABBCC", labels.find(first.getId()).getColor());
        assertEquals("Help", labels.find(first.getId()).getHint());
        assertEquals(2, labels.findAll().size());
        labels.addToJob(first.getId(), JOB);
        labels.addToJob(second.getId(), JOB);
        labels.addToJob(first.getId(), OTHER_JOB);
        assertEquals(2, labels.findByJobId(JOB).size());
        assertEquals(1, labels.findByJobId(OTHER_JOB).size());
        labels.removeFromJob(first.getId(), OTHER_JOB);
        assertTrue(labels.findByJobId(OTHER_JOB).isEmpty());

        Timestamp created = first.getCreated();
        first.setCreated(new Timestamp(0));
        first.setColor("#112233");
        labels.update(first);
        assertEquals(created, labels.find(first.getId()).getCreated());
        assertEquals("#112233", labels.find(first.getId()).getColor());
        WorkflowLabel stale = labels.find(first.getId());
        stale.setTimestamp(new Timestamp(0));
        assertThrows(ConcurrentModificationException.class, () -> labels.update(stale));
        WorkflowLabel invalid = labels.create();
        invalid.setLabel("Invalid");
        invalid.setColor("red");
        assertThrows(IllegalArgumentException.class, () -> labels.update(invalid));

        Timestamp jobTimestamp = factoryJob(JOB).getTimestamp();
        var inUse = assertThrows(WorkflowItemInUseException.class, () -> labels.delete(first.getId()));
        assertTrue(inUse.getMessage().contains("used by a workflow job"));
        assertNotNull(labels.find(first.getId()));
        assertEquals(2, labels.findByJobId(JOB).size());
        assertEquals(jobTimestamp, factoryJob(JOB).getTimestamp());
        labels.removeFromJob(first.getId(), JOB);
        labels.delete(first.getId());
        assertNull(labels.find(first.getId()));
        assertEquals(1, labels.findByJobId(JOB).size());
        assertNotNull(factoryJob(JOB));
    }

    @Test
    public void messagesNotifyDistinctPreviousAuthorsOnlyAndStayImmutable() throws Exception {
        assertTrue(conversations.findByJobId(JOB).isEmpty());
        WorkflowConversation first = append(JOB, 1, "First message");
        assertFalse(notifications.hasUnread(1));
        append(JOB, 1, "Another message");
        assertFalse(notifications.hasUnread(1));
        WorkflowConversation second = append(JOB, 2, "Hello");
        assertEquals(1, notifications.countUnread(1));
        assertFalse(notifications.hasUnread(2));
        append(OTHER_JOB, 4, "Unrelated");
        WorkflowConversation third = append(JOB, 3, "New participant");
        assertEquals(2, notifications.countUnread(1));
        assertEquals(1, notifications.countUnread(2));
        assertFalse(notifications.hasUnread(3));
        assertFalse(notifications.hasUnread(4));

        List<Notification> inbox = notifications.findByUserId(1, Notification.State.UNREAD);
        Notification newest = inbox.get(0);
        assertEquals(third.getId(), newest.getConversationId());
        assertEquals(JOB, newest.getJobId());
        assertEquals(Notification.Group.komentarWf, newest.getGroup());
        assertTrue(newest.getLabel().contains("New participant"));
        assertTrue(newest.getLabel().contains("1"));
        assertEquals(second.getId(), inbox.get(1).getConversationId());
        assertNotNull(newest.getTimestamp());
        assertEquals(Notification.State.UNREAD, newest.getState());
        assertNotNull(notifications.find(newest.getId(), 1));
        assertNull(notifications.find(newest.getId(), 2));
        assertFalse(notifications.markRead(newest.getId(), 2));
        Timestamp sentAt = newest.getTimestamp();
        assertTrue(notifications.markRead(newest.getId(), 1));
        assertFalse(notifications.markRead(newest.getId(), 1));
        assertEquals(sentAt, notifications.find(newest.getId(), 1).getTimestamp());
        assertEquals(1, notifications.countUnread(1));
        assertEquals(1, notifications.markAllRead(1));
        assertFalse(notifications.hasUnread(1));
        assertEquals(2, notifications.findByUserId(1, Notification.State.READ).size());
        assertEquals(2, notifications.findByUserId(1, null).size());
        assertTrue(notifications.hasUnread(2));

        first.setComment("Edited");
        assertThrows(IllegalArgumentException.class, () -> conversations.append(first));
        assertEquals("First message", conversations.find(first.getId()).getComment());

        // Equal creation times must still have a stable order by ID.
        try (Statement statement = tx.getConnection().createStatement()) {
            statement.executeUpdate("UPDATE PROARC_WF_CONVERSATION SET CREATED = '2026-12-03 12:00:00' WHERE JOB_ID = 1");
        }
        List<WorkflowConversation> messages = conversations.findByJobId(JOB);
        assertEquals(4, messages.size());
        for (int i = 1; i < messages.size(); i++) {
            assertTrue(messages.get(i - 1).getId().compareTo(messages.get(i).getId()) < 0);
        }
    }

    @Test
    public void rollingBackRemovesMessageAndItsNotifications() {
        append(JOB, 1, "Existing");
        tx.commit();
        WorkflowConversation rolledBack = append(JOB, 2, "Rolled back");
        assertTrue(notifications.hasUnread(1));
        tx.rollback();
        assertNull(conversations.find(rolledBack.getId()));
        assertEquals(1, conversations.findByJobId(JOB).size());
        assertFalse(notifications.hasUnread(1));
    }

    @Test
    public void rejectsInvalidMessagesAndMismatchedNotificationJobs() {
        WorkflowConversation blank = conversations.create();
        blank.setJobId(JOB);
        blank.setUserId(1);
        blank.setComment(" ");
        assertThrows(IllegalArgumentException.class, () -> conversations.append(blank));
        blank.setComment("Missing job");
        blank.setJobId(BigDecimal.valueOf(999));
        assertThrows(IllegalArgumentException.class, () -> conversations.append(blank));
        WorkflowConversation message = append(JOB, 1, "Valid");
        Notification wrongJob = notifications.create();
        wrongJob.setUserId(2);
        wrongJob.setJobId(OTHER_JOB);
        wrongJob.setConversationId(message.getId());
        wrongJob.setLabel("Invalid reference");
        assertThrows(IllegalArgumentException.class, () -> notifications.insert(wrongJob));
        assertFalse(notifications.hasUnread(2));
    }

    @Test
    public void deletingJobCleansCollaborationDataAndKeepsSharedLabels() {
        WorkflowLabel shared = label("Shared");
        labels.addToJob(shared.getId(), JOB);
        labels.addToJob(shared.getId(), OTHER_JOB);
        append(JOB, 1, "First");
        append(JOB, 2, "Second");
        append(OTHER_JOB, 1, "Other job");
        EmpireWorkflowJobDao jobs = factory.createWorkflowJobDao();
        jobs.setTransaction(tx);
        jobs.delete(JOB);
        assertNull(jobs.find(JOB));
        assertTrue(conversations.findByJobId(JOB).isEmpty());
        assertTrue(notifications.findByUserId(1, null).isEmpty());
        assertTrue(labels.findByJobId(JOB).isEmpty());
        assertNotNull(labels.find(shared.getId()));
        assertEquals(1, labels.findByJobId(OTHER_JOB).size());
        assertEquals(1, conversations.findByJobId(OTHER_JOB).size());
    }

    @Test
    public void concurrentFirstCommentsSerializeAndNotifyTheFirstAuthor() throws Exception {
        WorkflowConversation first = append(JOB, 1, "First uncommitted");
        ExecutorService executor = Executors.newSingleThreadExecutor();
        CountDownLatch started = new CountDownLatch(1);
        Future<WorkflowConversation> next = executor.submit(() -> {
            SqlTransaction otherTx = factory.createTransaction();
            try {
                EmpireWorkflowConversationDao otherDao = factory.createWorkflowConversationDao();
                otherDao.setTransaction(otherTx);
                WorkflowConversation message = otherDao.create();
                message.setJobId(JOB);
                message.setUserId(2);
                message.setComment("Concurrent second");
                started.countDown();
                otherDao.append(message);
                otherTx.commit();
                return message;
            } finally {
                otherTx.rollback();
                otherTx.close();
            }
        });
        try {
            assertTrue(started.await(5, TimeUnit.SECONDS));
            assertThrows(TimeoutException.class, () -> next.get(200, TimeUnit.MILLISECONDS));
            tx.commit();
            WorkflowConversation second = next.get(10, TimeUnit.SECONDS);
            assertTrue(first.getId().compareTo(second.getId()) < 0);
            assertEquals(2, conversations.findByJobId(JOB).size());
            assertEquals(1, notifications.countUnread(1));
            assertFalse(notifications.hasUnread(2));
        } finally {
            tx.rollback();
            executor.shutdownNow();
            assertTrue(executor.awaitTermination(10, TimeUnit.SECONDS));
        }
    }

    private WorkflowUserGroup group(String label) {
        WorkflowUserGroup group = groups.create();
        group.setLabel(label);
        group.setHint("Help");
        group.setNote("Note");
        groups.update(group);
        return group;
    }

    @Test
    public void managerCommitsMessagesNotificationsAndSingleGroupAssignments() {
        WorkflowCollaborationManager manager = new WorkflowCollaborationManager(factory);
        WorkflowUserGroup first = manager.saveGroup(null, null, "First group", null, null);
        WorkflowUserGroup second = manager.saveGroup(null, null, "Second group", null, null);
        assertEquals(List.of(1), manager.changeMember(first.getId(), 1, true));
        assertEquals(1, manager.findGroups(null, 1).size());
        assertTrue(manager.changeMember(first.getId(), 1, false).isEmpty());
        var job = manager.assignJobGroup(JOB, first.getId(), factoryJob(JOB).getTimestamp());
        manager.assignJobGroup(OTHER_JOB, first.getId(), factoryJob(OTHER_JOB).getTimestamp());
        assertEquals(2, manager.findGroupJobs(first.getId()).size());
        assertEquals(first.getId(), factoryJob(JOB).getGroupId());
        var ordinaryEdit = factoryJob(JOB);
        ordinaryEdit.setGroupId(null);
        ordinaryEdit.setNote("Ordinary edit preserves group assignment");
        EmpireWorkflowJobDao jobDao = factory.createWorkflowJobDao();
        jobDao.setTransaction(tx);
        jobDao.update(ordinaryEdit);
        tx.commit();
        assertEquals(first.getId(), factoryJob(JOB).getGroupId());
        job = factoryJob(JOB);
        assertThrows(ConcurrentModificationException.class,
                () -> manager.assignJobGroup(JOB, second.getId(), new Timestamp(0)));
        job = manager.assignJobGroup(JOB, second.getId(), job.getTimestamp());
        assertEquals(1, manager.findGroupJobs(first.getId()).size());
        assertEquals(1, manager.findGroupJobs(second.getId()).size());
        manager.assignJobGroup(JOB, null, job.getTimestamp());
        assertNull(factoryJob(JOB).getGroupId());
        manager.changeMember(first.getId(), 1, true);
        var otherBeforeDelete = factoryJob(OTHER_JOB);
        var inUse = assertThrows(WorkflowItemInUseException.class, () -> manager.deleteGroup(first.getId()));
        assertTrue(inUse.getMessage().contains("used by a workflow job"));
        assertEquals(first.getId(), factoryJob(OTHER_JOB).getGroupId());
        assertEquals(otherBeforeDelete.getTimestamp(), factoryJob(OTHER_JOB).getTimestamp());
        assertEquals(List.of(1), manager.findMembers(first.getId()));
        manager.assignJobGroup(OTHER_JOB, null, otherBeforeDelete.getTimestamp());
        manager.deleteGroup(first.getId());
        assertNotNull(factoryJob(OTHER_JOB));
        assertNull(factoryJob(OTHER_JOB).getGroupId());

        WorkflowLabel label = manager.saveLabel(null, null, "Shared", "Help", "#AABBCC");
        assertEquals(1, manager.changeJobLabel(JOB, label.getId(), true).size());
        assertEquals(1, manager.findJobLabels(JOB).size());
        assertThrows(WorkflowItemInUseException.class, () -> manager.deleteLabel(label.getId()));
        assertEquals(1, manager.findJobLabels(JOB).size());
        assertTrue(manager.changeJobLabel(JOB, label.getId(), false).isEmpty());
        manager.deleteLabel(label.getId());
        assertTrue(manager.findLabels(null).isEmpty());
        WorkflowConversation message = manager.appendComment(JOB, 1, "First via manager");
        manager.appendComment(JOB, 2, "Reply via manager");
        assertEquals(2, manager.findConversation(JOB).size());
        assertEquals(message.getId(), manager.findConversation(JOB).get(0).getId());
        assertEquals(1, manager.countUnread(1));
        Notification notification = manager.findNotifications(1, null).get(0);
        assertFalse(manager.markRead(notification.getId(), 2));
        assertTrue(manager.markRead(notification.getId(), 1));
        assertEquals(0, manager.countUnread(1));
        assertThrows(RuntimeException.class, () -> manager.appendComment(JOB, 999, "Invalid author"));
        assertEquals(2, manager.findConversation(JOB).size());
    }

    @Test
    public void bulkReadRestrictsRecipientAndGroupAndSkipsAlreadyReadNotifications() {
        append(JOB, 1, "First comment");
        append(JOB, 2, "Reply");
        append(null, 2, "General chat");
        tx.commit();
        WorkflowCollaborationManager manager = new WorkflowCollaborationManager(factory);
        manager.notifySystem(List.of(1, 2), "First disk warning");
        manager.notifySystem(List.of(1, 2), "Second disk warning");
        assertEquals(4, manager.countUnread(1));
        Notification alreadyRead = manager.findNotifications(1, null, Notification.Group.system).get(0);
        assertTrue(manager.markRead(alreadyRead.getId(), 1));
        Timestamp sentAt = alreadyRead.getTimestamp();

        assertEquals(1, manager.markAllRead(1, Notification.Group.system));
        assertEquals(0, manager.markAllRead(1, Notification.Group.system));
        assertEquals(2, manager.findNotifications(1, Notification.State.READ, Notification.Group.system).size());
        assertEquals(2, manager.countUnread(1));
        assertEquals(2, manager.countUnread(2));
        assertEquals(sentAt, notifications.find(alreadyRead.getId(), 1).getTimestamp());

        assertEquals(1, manager.markAllRead(1, Notification.Group.obecnyChat));
        assertEquals(1, manager.countUnread(1));
        assertEquals(1, manager.markAllRead(1, Notification.Group.komentarWf));
        assertEquals(0, manager.countUnread(1));
        assertEquals(2, manager.countUnread(2));
        assertEquals(1, manager.countUnread(4));

        append(null, 2, "Another chat message");
        tx.commit();
        manager.notifySystem(List.of(1), "Third disk warning");
        assertEquals(2, manager.markAllRead(1));
        assertEquals(0, manager.markAllRead(1));
        assertEquals(0, manager.countUnread(1));
        assertEquals(2, manager.countUnread(2));
    }

    @Test
    public void preferencesPersistAndSuppressOnlyNewOptionalNotifications() {
        WorkflowCollaborationManager manager = new WorkflowCollaborationManager(factory);
        assertTrue(manager.getNotificationPreferences(1).komentarWf());
        assertTrue(manager.getNotificationPreferences(1).obecnyChat());
        assertTrue(manager.getNotificationPreferences(1).isSystem());
        manager.saveNotificationPreferences(1, false, true);
        append(JOB, 1, "First");
        append(JOB, 2, "Reply");
        append(null, 2, "Chat");
        tx.commit();
        manager.notifySystem(List.of(1), "System warning");
        assertEquals(0, manager.findNotifications(1, null, Notification.Group.komentarWf).size());
        assertEquals(1, manager.findNotifications(1, null, Notification.Group.obecnyChat).size());
        assertEquals(1, manager.findNotifications(1, null, Notification.Group.system).size());
        assertEquals(1, manager.findNotifications(3, null, Notification.Group.obecnyChat).size());

        manager.saveNotificationPreferences(1, true, false);
        append(JOB, 2, "Workflow enabled again");
        append(null, 2, "Chat disabled now");
        tx.commit();
        assertEquals(1, manager.findNotifications(1, null, Notification.Group.komentarWf).size());
        assertEquals(1, manager.findNotifications(1, null, Notification.Group.obecnyChat).size());
        assertFalse(new WorkflowCollaborationManager(factory).getNotificationPreferences(1).obecnyChat());

        manager.saveNotificationPreferences(1, false, false);
        append(JOB, 2, "Muted workflow");
        append(null, 2, "Muted chat");
        tx.commit();
        manager.notifySystem(List.of(1), "Another system warning");
        assertEquals(1, manager.findNotifications(1, null, Notification.Group.komentarWf).size());
        assertEquals(1, manager.findNotifications(1, null, Notification.Group.obecnyChat).size());
        assertEquals(2, manager.findNotifications(1, null, Notification.Group.system).size());
        assertEquals(4, manager.findConversation(JOB).size());
        assertEquals(3, manager.findChatMessages(null, 10).size());
        assertTrue(manager.getNotificationPreferences(2).komentarWf());
        assertTrue(manager.getNotificationPreferences(2).obecnyChat());
        assertThrows(NullPointerException.class, () -> manager.saveNotificationPreferences(1, null, true));
        assertThrows(RuntimeException.class, () -> manager.saveNotificationPreferences(999, false, false));
        assertFalse(manager.getNotificationPreferences(1).komentarWf());
    }

    private WorkflowLabel label(String name) {
        WorkflowLabel label = labels.create();
        label.setLabel(name);
        label.setHint("Help");
        label.setColor("#AABBCC");
        labels.update(label);
        return label;
    }

    private WorkflowConversation append(BigDecimal jobId, int userId, String text) {
        WorkflowConversation message = conversations.create();
        message.setJobId(jobId);
        message.setUserId(userId);
        message.setComment(text);
        conversations.append(message);
        return message;
    }

    private cz.cas.lib.proarc.common.workflow.model.Job factoryJob(BigDecimal id) {
        EmpireWorkflowJobDao jobs = factory.createWorkflowJobDao();
        jobs.setTransaction(tx);
        return jobs.find(id);
    }
}
