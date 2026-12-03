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
        Objects.requireNonNull(message.getJobId(), "jobId");
        Objects.requireNonNull(message.getUserId(), "userId");
        if (message.getComment() == null || message.getComment().isBlank()) {
            throw new IllegalArgumentException("A comment is required.");
        }
        lockJob(message.getJobId());
        List<Integer> recipients = findPreviousAuthors(message.getJobId(), message.getUserId());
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
            notification.setUserId(userId);
            notification.setJobId(message.getJobId());
            notification.setConversationId(message.getId());
            notification.setLabel("V konverzaci u jobu " + message.getJobId().toPlainString()
                    + " přibyla zpráva: " + message.getComment());
            notifications.insert(notification);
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
