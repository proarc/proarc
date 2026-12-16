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

import cz.cas.lib.proarc.common.dao.WorkflowConversationDao;
import cz.cas.lib.proarc.common.notification.Notification;
import cz.cas.lib.proarc.common.workflow.model.WorkflowConversation;
import java.math.BigDecimal;
import java.sql.PreparedStatement;
import java.sql.ResultSet;
import java.sql.SQLException;
import java.sql.Timestamp;
import java.util.ArrayList;
import java.util.Collections;
import java.util.List;
import java.util.Objects;
import java.util.HashSet;
import java.util.Set;
import org.apache.empire.data.bean.BeanResult;
import org.apache.empire.db.DBCommand;
import org.apache.empire.db.DBReader;
import org.apache.empire.db.DBRecord;
import org.apache.empire.db.exceptions.RecordNotFoundException;

public final class EmpireWorkflowConversationDao extends EmpireDao implements WorkflowConversationDao {

    private final ProarcDatabase.WorkflowConversationTable table;

    public EmpireWorkflowConversationDao(ProarcDatabase db) {
        super(db);
        table = db.tableWorkflowConversation;
    }

    @Override
    public WorkflowConversation create() {
        return new WorkflowConversation();
    }

    @Override
    public void append(WorkflowConversation message) {
        Objects.requireNonNull(message, "message");
        if (message.getId() != null) {
            throw new IllegalArgumentException("Existing messages cannot be edited.");
        }
        Objects.requireNonNull(message.getUserId(), "userId");
        if (message.getComment() == null || message.getComment().isBlank()) {
            throw new IllegalArgumentException("A comment is required.");
        }
        boolean generalChat = message.getJobId() == null;
        if (generalChat) {
            lockGeneralChat();
        } else {
            lockJob(message.getJobId());
        }
        List<Integer> recipients = generalChat ? findOtherUsers(message.getUserId())
                : findPreviousAuthors(message.getJobId(), message.getUserId());
        recipients = filterRecipients(recipients, generalChat);
        DBRecord record = new DBRecord();
        try {
            record.create(table);
            message.setCreated(new Timestamp(System.currentTimeMillis()));
            record.setRecordValues(message);
            record.update(getConnection());
            record.setBeanProperties(message);
        } finally {
            record.close();
        }
        EmpireNotificationDao notifications = new EmpireNotificationDao(db);
        notifications.setTransaction(tx);
        for (Integer userId : recipients) {
            Notification notification = notifications.create();
            notification.setGroup(generalChat ? Notification.Group.obecnyChat : Notification.Group.komentarWf);
            notification.setUserId(userId);
            notification.setJobId(message.getJobId());
            notification.setConversationId(message.getId());
            notification.setLabel(generalChat
                    ? "V obecném chatu přibyla zpráva: " + message.getComment()
                    : "V konverzaci u jobu " + message.getJobId().toPlainString()
                            + " přibyla zpráva: " + message.getComment());
            notifications.insert(notification);
        }
    }

    @Override
    public List<WorkflowConversation> findChatMessages(BigDecimal afterId, BigDecimal beforeId, int limit) {
        if (limit < 1 || limit > 500
                || afterId != null && (afterId.signum() < 0 || afterId.stripTrailingZeros().scale() > 0)
                || beforeId != null && (beforeId.signum() < 0 || beforeId.stripTrailingZeros().scale() > 0)
                || afterId != null && beforeId != null) {
            throw new IllegalArgumentException("limit must be 1..500; supply at most one nonnegative integer cursor");
        }
        boolean newestFirst = afterId == null;
        String cursorClause = afterId != null ? " AND ID > ?" : beforeId != null ? " AND ID < ?" : "";
        List<WorkflowConversation> messages = new ArrayList<>();
        try (PreparedStatement query = getConnection().prepareStatement(
                "SELECT ID, CREATED, COMMENT, USER_ID FROM PROARC_WF_CONVERSATION WHERE JOB_ID IS NULL"
                        + cursorClause + " ORDER BY ID " + (newestFirst ? "DESC" : "ASC") + " LIMIT ?")) {
            int parameter = 1;
            if (afterId != null || beforeId != null) {
                query.setBigDecimal(parameter++, afterId != null ? afterId : beforeId);
            }
            query.setInt(parameter, limit);
            try (ResultSet rows = query.executeQuery()) {
                while (rows.next()) {
                    WorkflowConversation message = new WorkflowConversation();
                    message.setId(rows.getBigDecimal(1));
                    message.setCreated(rows.getTimestamp(2));
                    message.setComment(rows.getString(3));
                    message.setUserId(rows.getInt(4));
                    messages.add(message);
                }
            }
            if (newestFirst) {
                java.util.Collections.reverse(messages);
            }
            return List.copyOf(messages);
        } catch (SQLException ex) {
            throw new IllegalStateException("Cannot read general chat", ex);
        }
    }

    private void lockGeneralChat() {
        // Serialize chat posts so polling with the last seen ID cannot miss a later commit of a lower ID.
        try (PreparedStatement lock = getConnection().prepareStatement(
                "SELECT ID FROM PROARC_VERSION WHERE ID = 0 FOR UPDATE")) {
            try (ResultSet row = lock.executeQuery()) {
                if (!row.next()) {
                    throw new IllegalStateException("Database version row is missing");
                }
            }
        } catch (SQLException ex) {
            throw new IllegalStateException("Cannot lock general chat", ex);
        }
    }

    private List<Integer> findOtherUsers(Integer authorId) {
        DBCommand cmd = db.createCommand();
        cmd.select(db.tableUser.id);
        cmd.where(db.tableUser.id.isNot(authorId));
        List<Integer> ids = new ArrayList<>();
        DBReader reader = new DBReader();
        try {
            reader.open(cmd, getConnection());
            while (reader.moveNext()) {
                ids.add(reader.getInt(0));
            }
        } finally {
            reader.close();
        }
        return ids;
    }

    private List<Integer> filterRecipients(List<Integer> recipients, boolean generalChat) {
        if (recipients.isEmpty()) return recipients;
        String column = generalChat ? "CHAT_ENABLED" : "WORKFLOW_ENABLED";
        Set<Integer> disabled = new HashSet<>();
        try (PreparedStatement query = getConnection().prepareStatement(
                "SELECT USER_ID FROM PROARC_NOTIFICATION_PREFERENCE WHERE " + column + " = FALSE");
                ResultSet rows = query.executeQuery()) {
            while (rows.next()) disabled.add(rows.getInt(1));
            return recipients.stream().filter(id -> !disabled.contains(id)).toList();
        } catch (SQLException ex) {
            throw new IllegalStateException("Cannot read notification recipients' preferences", ex);
        }
    }

    /**
     * Serializes appends to a job until the caller commits or rolls back. The next append
     * then sees this message's author when selecting recipients under READ COMMITTED.
     */
    private void lockJob(BigDecimal jobId) {
        try (PreparedStatement statement = getConnection().prepareStatement(
                "SELECT ID FROM PROARC_WF_JOB WHERE ID = ? FOR UPDATE")) {
            statement.setBigDecimal(1, jobId);
            try (ResultSet result = statement.executeQuery()) {
                if (!result.next()) {
                    throw new IllegalArgumentException("Job not found: " + jobId);
                }
            }
        } catch (SQLException ex) {
            throw new IllegalStateException("Cannot lock workflow job " + jobId, ex);
        }
    }

    private List<Integer> findPreviousAuthors(BigDecimal jobId, Integer authorId) {
        DBCommand cmd = db.createCommand();
        cmd.selectDistinct();
        cmd.select(table.userId);
        cmd.where(table.jobId.is(jobId));
        cmd.where(table.userId.isNot(authorId));
        DBReader reader = new DBReader();
        List<Integer> ids = new ArrayList<>();
        try {
            reader.open(cmd, getConnection());
            while (reader.moveNext()) {
                ids.add(reader.getInt(0));
            }
        } finally {
            reader.close();
        }
        return ids;
    }

    @Override
    public WorkflowConversation find(BigDecimal id) {
        Objects.requireNonNull(id, "id");
        DBRecord record = new DBRecord();
        try {
            record.read(table, id, getConnection());
            WorkflowConversation result = new WorkflowConversation();
            record.setBeanProperties(result);
            return result;
        } catch (RecordNotFoundException ex) {
            return null;
        } finally {
            record.close();
        }
    }

    @Override
    public List<WorkflowConversation> findByJobId(BigDecimal jobId) {
        Objects.requireNonNull(jobId, "jobId");
        BeanResult<WorkflowConversation> beans = new BeanResult<>(WorkflowConversation.class, table);
        DBCommand cmd = beans.getCommand();
        cmd.where(table.jobId.is(jobId));
        cmd.orderBy(table.created);
        cmd.orderBy(table.id);
        beans.fetch(getConnection());
        return Collections.unmodifiableList(beans);
    }
}
