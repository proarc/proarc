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
package cz.cas.lib.proarc.common.workflow;

import cz.cas.lib.proarc.common.dao.Dao;
import cz.cas.lib.proarc.common.dao.DaoFactory;
import cz.cas.lib.proarc.common.dao.Transaction;
import cz.cas.lib.proarc.common.dao.WorkflowUserGroupDao;
import cz.cas.lib.proarc.common.dao.WorkflowLabelDao;
import cz.cas.lib.proarc.common.dao.WorkflowMilestoneDao;
import cz.cas.lib.proarc.common.notification.Notification;
import cz.cas.lib.proarc.common.notification.NotificationPreferences;
import cz.cas.lib.proarc.common.workflow.model.Job;
import cz.cas.lib.proarc.common.workflow.model.Task;
import cz.cas.lib.proarc.common.workflow.model.WorkflowConversation;
import cz.cas.lib.proarc.common.workflow.model.WorkflowLabel;
import cz.cas.lib.proarc.common.workflow.model.WorkflowMilestone;
import cz.cas.lib.proarc.common.workflow.model.WorkflowUserGroup;
import java.math.BigDecimal;
import java.sql.Date;
import java.sql.Timestamp;
import java.util.List;
import java.util.Objects;
import java.util.function.Function;

/** Transaction boundary for workflow collaboration and personal notifications. */
public final class WorkflowCollaborationManager {

    private final DaoFactory factory;

    public WorkflowCollaborationManager(DaoFactory factory) {
        this.factory = Objects.requireNonNull(factory, "factory");
    }

    private <D extends Dao> D bind(D dao, Transaction tx) {
        dao.setTransaction(tx);
        return dao;
    }

    private <T> T transaction(boolean write, Function<Transaction, T> action) {
        Transaction tx = factory.createTransaction();
        try {
            T result = action.apply(tx);
            if (write) {
                tx.commit();
            }
            return result;
        } catch (RuntimeException | Error ex) {
            tx.rollback();
            throw ex;
        } finally {
            tx.close();
        }
    }

    private static <T> T requireFound(T value, Object id) {
        if (value == null) {
            throw new IllegalArgumentException("Not found: " + id);
        }
        return value;
    }

    public List<WorkflowUserGroup> findGroups(BigDecimal id, Integer userId) {
        return transaction(false, tx -> {
            WorkflowUserGroupDao dao = bind(factory.createWorkflowUserGroupDao(), tx);
            return id != null ? List.of(requireFound(dao.find(id), id))
                    : userId != null ? dao.findByUserId(userId) : dao.findAll();
        });
    }

    public WorkflowUserGroup saveGroup(BigDecimal id, Timestamp timestamp, String label, String hint, String note) {
        return transaction(true, tx -> {
            WorkflowUserGroupDao dao = bind(factory.createWorkflowUserGroupDao(), tx);
            WorkflowUserGroup group = id == null ? dao.create() : requireFound(dao.find(id), id);
            if (id != null) {
                group.setTimestamp(Objects.requireNonNull(timestamp, "timestamp"));
            }
            group.setLabel(label);
            group.setHint(hint);
            group.setNote(note);
            dao.update(group);
            return group;
        });
    }

    public WorkflowUserGroup deleteGroup(BigDecimal id) {
        Objects.requireNonNull(id, "id");
        return transaction(true, tx -> {
            WorkflowUserGroupDao dao = bind(factory.createWorkflowUserGroupDao(), tx);
            WorkflowUserGroup group = requireFound(dao.find(id), id);
            dao.delete(id);
            return group;
        });
    }

    public List<Integer> findMembers(BigDecimal groupId) {
        Objects.requireNonNull(groupId, "groupId");
        return transaction(false, tx -> {
            WorkflowUserGroupDao dao = bind(factory.createWorkflowUserGroupDao(), tx);
            requireFound(dao.find(groupId), groupId);
            return dao.findMemberIds(groupId);
        });
    }

    public List<Integer> changeMember(BigDecimal groupId, Integer userId, boolean add) {
        Objects.requireNonNull(groupId, "groupId");
        Objects.requireNonNull(userId, "userId");
        return transaction(true, tx -> {
            WorkflowUserGroupDao dao = bind(factory.createWorkflowUserGroupDao(), tx);
            requireFound(dao.find(groupId), groupId);
            requireFound(bind(factory.createUser(), tx).find(userId), userId);
            if (add) {
                dao.addMember(groupId, userId);
            } else {
                dao.removeMember(groupId, userId);
            }
            return dao.findMemberIds(groupId);
        });
    }

    public List<WorkflowLabel> findLabels(BigDecimal id) {
        return transaction(false, tx -> {
            WorkflowLabelDao dao = bind(factory.createWorkflowLabelDao(), tx);
            return id == null ? dao.findAll() : List.of(requireFound(dao.find(id), id));
        });
    }

    public WorkflowLabel saveLabel(BigDecimal id, Timestamp timestamp, String label, String hint, String color) {
        return transaction(true, tx -> {
            WorkflowLabelDao dao = bind(factory.createWorkflowLabelDao(), tx);
            WorkflowLabel result = id == null ? dao.create() : requireFound(dao.find(id), id);
            if (id != null) {
                result.setTimestamp(Objects.requireNonNull(timestamp, "timestamp"));
            }
            result.setLabel(label);
            result.setHint(hint);
            result.setColor(color);
            dao.update(result);
            return result;
        });
    }

    public WorkflowLabel deleteLabel(BigDecimal id) {
        Objects.requireNonNull(id, "id");
        return transaction(true, tx -> {
            WorkflowLabelDao dao = bind(factory.createWorkflowLabelDao(), tx);
            WorkflowLabel label = requireFound(dao.find(id), id);
            dao.delete(id);
            return label;
        });
    }

    public List<WorkflowLabel> findJobLabels(BigDecimal jobId) {
        Objects.requireNonNull(jobId, "jobId");
        return transaction(false, tx -> {
            requireFound(bind(factory.createWorkflowJobDao(), tx).find(jobId), jobId);
            return bind(factory.createWorkflowLabelDao(), tx).findByJobId(jobId);
        });
    }

    public List<WorkflowLabel> changeJobLabel(BigDecimal jobId, BigDecimal labelId, boolean add) {
        Objects.requireNonNull(jobId, "jobId");
        Objects.requireNonNull(labelId, "labelId");
        return transaction(true, tx -> {
            requireFound(bind(factory.createWorkflowJobDao(), tx).find(jobId), jobId);
            WorkflowLabelDao dao = bind(factory.createWorkflowLabelDao(), tx);
            requireFound(dao.find(labelId), labelId);
            if (add) {
                dao.addToJob(labelId, jobId);
            } else {
                dao.removeFromJob(labelId, jobId);
            }
            return dao.findByJobId(jobId);
        });
    }

    public List<Job> findGroupJobs(BigDecimal groupId) {
        Objects.requireNonNull(groupId, "groupId");
        return transaction(false, tx -> {
            requireFound(bind(factory.createWorkflowUserGroupDao(), tx).find(groupId), groupId);
            return bind(factory.createWorkflowJobDao(), tx).findByGroupId(groupId);
        });
    }

    public Job assignJobGroup(BigDecimal jobId, BigDecimal groupId, Timestamp timestamp) {
        Objects.requireNonNull(jobId, "jobId");
        Objects.requireNonNull(timestamp, "timestamp");
        return transaction(true, tx -> {
            if (groupId != null) {
                requireFound(bind(factory.createWorkflowUserGroupDao(), tx).find(groupId), groupId);
            }
            return bind(factory.createWorkflowJobDao(), tx).assignGroup(jobId, groupId, timestamp);
        });
    }

    public Task assignTaskGroup(BigDecimal taskId, BigDecimal groupId, Timestamp timestamp) {
        return transaction(true, tx -> {
            if (groupId != null) {
                requireFound(bind(factory.createWorkflowUserGroupDao(), tx).find(groupId), groupId);
            }
            return bind(factory.createWorkflowTaskDao(), tx).updateAssignment(taskId, true, groupId, timestamp);
        });
    }

    public Task assignTaskUser(BigDecimal taskId, Integer userId, Timestamp timestamp) {
        return transaction(true, tx -> {
            if (userId != null) {
                requireFound(bind(factory.createUser(), tx).find(userId), userId);
            }
            BigDecimal assigneeUserId = userId == null ? null : BigDecimal.valueOf(userId);
            return bind(factory.createWorkflowTaskDao(), tx).updateAssignment(taskId, false, assigneeUserId, timestamp);
        });
    }

    public List<WorkflowMilestone> findMilestones(BigDecimal id) {
        return transaction(false, tx -> {
            WorkflowMilestoneDao dao = bind(factory.createWorkflowMilestoneDao(), tx);
            return id == null ? dao.findAll() : List.of(requireFound(dao.find(id), id));
        });
    }

    public WorkflowMilestone saveMilestone(BigDecimal id, Timestamp timestamp, String label,
            String hint, Date dueDate) {
        return transaction(true, tx -> {
            WorkflowMilestoneDao dao = bind(factory.createWorkflowMilestoneDao(), tx);
            WorkflowMilestone result = id == null ? dao.create() : requireFound(dao.find(id), id);
            if (id != null) {
                result.setTimestamp(Objects.requireNonNull(timestamp, "timestamp"));
            }
            result.setLabel(label);
            result.setHint(hint);
            result.setDueDate(dueDate);
            dao.update(result);
            return result;
        });
    }

    public WorkflowMilestone deleteMilestone(BigDecimal id) {
        Objects.requireNonNull(id, "id");
        return transaction(true, tx -> {
            WorkflowMilestoneDao dao = bind(factory.createWorkflowMilestoneDao(), tx);
            WorkflowMilestone milestone = requireFound(dao.find(id), id);
            dao.delete(id);
            return milestone;
        });
    }

    public List<Job> findMilestoneJobs(BigDecimal milestoneId) {
        Objects.requireNonNull(milestoneId, "milestoneId");
        return transaction(false, tx -> {
            requireFound(bind(factory.createWorkflowMilestoneDao(), tx).find(milestoneId), milestoneId);
            return bind(factory.createWorkflowJobDao(), tx).findByMilestoneId(milestoneId);
        });
    }

    /** Returns an empty list for an existing job without a milestone. */
    public List<WorkflowMilestone> findJobMilestone(BigDecimal jobId) {
        Objects.requireNonNull(jobId, "jobId");
        return transaction(false, tx -> {
            Job job = requireFound(bind(factory.createWorkflowJobDao(), tx).find(jobId), jobId);
            return job.getMilestoneId() == null ? List.of()
                    : List.of(requireFound(bind(factory.createWorkflowMilestoneDao(), tx)
                            .find(job.getMilestoneId()), job.getMilestoneId()));
        });
    }

    public Job assignJobMilestone(BigDecimal jobId, BigDecimal milestoneId, Timestamp timestamp) {
        Objects.requireNonNull(jobId, "jobId");
        Objects.requireNonNull(timestamp, "timestamp");
        return transaction(true, tx -> {
            var jobs = bind(factory.createWorkflowJobDao(), tx);
            requireFound(jobs.find(jobId), jobId);
            if (milestoneId != null) {
                requireFound(bind(factory.createWorkflowMilestoneDao(), tx).find(milestoneId), milestoneId);
            }
            return jobs.assignMilestone(jobId, milestoneId, timestamp);
        });
    }

    public List<WorkflowConversation> findConversation(BigDecimal jobId) {
        Objects.requireNonNull(jobId, "jobId");
        return transaction(false, tx -> {
            requireFound(bind(factory.createWorkflowJobDao(), tx).find(jobId), jobId);
            return bind(factory.createWorkflowConversationDao(), tx).findByJobId(jobId);
        });
    }

    /** Author is supplied by the authenticated caller, never by client form data. */
    public WorkflowConversation appendComment(BigDecimal jobId, Integer authorId, String comment) {
        Objects.requireNonNull(jobId, "jobId");
        return transaction(true, tx -> {
            var dao = bind(factory.createWorkflowConversationDao(), tx);
            WorkflowConversation message = dao.create();
            message.setJobId(jobId);
            message.setUserId(authorId);
            message.setComment(comment);
            dao.append(message);
            return message;
        });
    }

    public List<Notification> findNotifications(Integer userId, Notification.State state) {
        return findNotifications(userId, state, null);
    }

    public List<Notification> findNotifications(Integer userId, Notification.State state, Notification.Group group) {
        return transaction(false, tx -> bind(factory.createNotificationDao(), tx).findByUserId(userId, state, group));
    }

    public List<WorkflowConversation> findChatMessages(BigDecimal afterId, int limit) {
        return findChatMessages(afterId, null, limit);
    }

    public List<WorkflowConversation> findChatMessages(BigDecimal afterId, BigDecimal beforeId, int limit) {
        return transaction(false, tx -> bind(factory.createWorkflowConversationDao(), tx)
                .findChatMessages(afterId, beforeId, limit));
    }

    /** The caller supplies the authenticated user's ID. */
    public WorkflowConversation appendChatMessage(Integer authorId, String comment) {
        return transaction(true, tx -> {
            WorkflowConversation message = new WorkflowConversation();
            message.setUserId(authorId);
            message.setComment(comment);
            bind(factory.createWorkflowConversationDao(), tx).append(message);
            return message;
        });
    }

    public int countUnread(Integer userId) {
        return transaction(false, tx -> bind(factory.createNotificationDao(), tx).countUnread(userId));
    }

    public NotificationPreferences getNotificationPreferences(Integer userId) {
        return transaction(false, tx -> bind(factory.createNotificationDao(), tx).getPreferences(userId));
    }

    public NotificationPreferences saveNotificationPreferences(Integer userId, Boolean workflow, Boolean chat) {
        Objects.requireNonNull(workflow, "komentarWf");
        Objects.requireNonNull(chat, "obecnyChat");
        NotificationPreferences preferences = new NotificationPreferences(workflow, chat);
        return transaction(true, tx -> {
            bind(factory.createNotificationDao(), tx).savePreferences(userId, preferences);
            return preferences;
        });
    }

    public void notifySystem(List<Integer> recipients, String label) {
        transaction(true, tx -> {
            var dao = bind(factory.createNotificationDao(), tx);
            for (Integer userId : recipients) {
                if (!dao.hasSystemNotification(userId, label)) {
                    Notification notification = dao.create();
                    notification.setGroup(Notification.Group.system);
                    notification.setUserId(userId);
                    notification.setLabel(label);
                    dao.insert(notification);
                }
            }
            return null;
        });
    }

    public boolean markRead(BigDecimal id, Integer userId) {
        return transaction(true, tx -> bind(factory.createNotificationDao(), tx).markRead(id, userId));
    }

    public int markAllRead(Integer userId) {
        return markAllRead(userId, null);
    }

    public int markAllRead(Integer userId, Notification.Group group) {
        return transaction(true, tx -> bind(factory.createNotificationDao(), tx).markAllRead(userId, group));
    }
}
