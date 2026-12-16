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

import cz.cas.lib.proarc.common.dao.NotificationDao;
import cz.cas.lib.proarc.common.notification.Notification;
import cz.cas.lib.proarc.common.notification.NotificationPreferences;
import java.sql.PreparedStatement;
import java.sql.ResultSet;
import java.sql.SQLException;
import java.math.BigDecimal;
import java.sql.Timestamp;
import java.util.Collections;
import java.util.List;
import java.util.Objects;
import org.apache.empire.data.bean.BeanResult;
import org.apache.empire.db.DBCommand;
import org.apache.empire.db.DBRecord;

public final class EmpireNotificationDao extends EmpireDao implements NotificationDao {

    private final ProarcDatabase.NotificationTable table;

    public EmpireNotificationDao(ProarcDatabase db) {
        super(db);
        table = db.tableNotification;
    }

    @Override
    public Notification create() {
        Notification notification = new Notification();
        notification.setState(Notification.State.UNREAD);
        notification.setGroup(Notification.Group.komentarWf);
        return notification;
    }

    @Override
    public NotificationPreferences getPreferences(Integer userId) {
        Objects.requireNonNull(userId, "userId");
        try (PreparedStatement query = getConnection().prepareStatement(
                "SELECT WORKFLOW_ENABLED, CHAT_ENABLED FROM PROARC_NOTIFICATION_PREFERENCE WHERE USER_ID = ?")) {
            query.setInt(1, userId);
            try (ResultSet row = query.executeQuery()) {
                return row.next() ? new NotificationPreferences(row.getBoolean(1), row.getBoolean(2))
                        : NotificationPreferences.defaults();
            }
        } catch (SQLException ex) {
            throw new IllegalStateException("Cannot read notification preferences", ex);
        }
    }

    @Override
    public void savePreferences(Integer userId, NotificationPreferences preferences) {
        Objects.requireNonNull(userId, "userId");
        Objects.requireNonNull(preferences, "preferences");
        try (PreparedStatement query = getConnection().prepareStatement(
                "INSERT INTO PROARC_NOTIFICATION_PREFERENCE (USER_ID, WORKFLOW_ENABLED, CHAT_ENABLED) VALUES (?, ?, ?) "
                        + "ON CONFLICT (USER_ID) DO UPDATE SET WORKFLOW_ENABLED = EXCLUDED.WORKFLOW_ENABLED, "
                        + "CHAT_ENABLED = EXCLUDED.CHAT_ENABLED")) {
            query.setInt(1, userId);
            query.setBoolean(2, preferences.komentarWf());
            query.setBoolean(3, preferences.obecnyChat());
            query.executeUpdate();
        } catch (SQLException ex) {
            throw new IllegalStateException("Cannot save notification preferences", ex);
        }
    }

    @Override
    public void insert(Notification notification) {
        Objects.requireNonNull(notification, "notification");
        if (notification.getId() != null) {
            throw new IllegalArgumentException("Only new notifications can be inserted.");
        }
        Objects.requireNonNull(notification.getUserId(), "userId");
        Objects.requireNonNull(notification.getGroup(), "group");
        if (notification.getGroup() == Notification.Group.komentarWf) {
            Objects.requireNonNull(notification.getJobId(), "jobId");
            Objects.requireNonNull(notification.getConversationId(), "conversationId");
        } else if (notification.getGroup() == Notification.Group.obecnyChat) {
            Objects.requireNonNull(notification.getConversationId(), "conversationId");
            if (notification.getJobId() != null) {
                throw new IllegalArgumentException("General chat notifications cannot reference a workflow job.");
            }
        } else if (notification.getJobId() != null || notification.getConversationId() != null) {
            throw new IllegalArgumentException("System notifications cannot reference a job or message.");
        }
        if (notification.getLabel() == null || notification.getLabel().isBlank()) {
            throw new IllegalArgumentException("Notification text is required.");
        }
        DBRecord message = new DBRecord();
        DBRecord record = new DBRecord();
        try {
            if (notification.getConversationId() != null) {
                message.read(db.tableWorkflowConversation, notification.getConversationId(), getConnection());
                BigDecimal messageJobId = message.isNull(db.tableWorkflowConversation.jobId)
                        ? null : message.getDecimal(db.tableWorkflowConversation.jobId);
                if (notification.getGroup() == Notification.Group.komentarWf
                        ? messageJobId == null || notification.getJobId().compareTo(messageJobId) != 0
                        : messageJobId != null) {
                    throw new IllegalArgumentException("The message does not belong to the notification job or chat.");
                }
            }
            record.create(table);
            notification.setTimestamp(new Timestamp(System.currentTimeMillis()));
            notification.setState(Notification.State.UNREAD);
            record.setRecordValues(notification);
            record.update(getConnection());
            record.setBeanProperties(notification);
        } finally {
            message.close();
            record.close();
        }
    }

    @Override
    public Notification find(BigDecimal id, Integer userId) {
        Objects.requireNonNull(id, "id");
        Objects.requireNonNull(userId, "userId");
        BeanResult<Notification> beans = new BeanResult<>(Notification.class, table);
        DBCommand cmd = beans.getCommand();
        cmd.where(table.id.is(id));
        cmd.where(table.userId.is(userId));
        beans.fetch(getConnection());
        return beans.isEmpty() ? null : beans.get(0);
    }

    @Override
    public List<Notification> findByUserId(Integer userId, Notification.State state, Notification.Group group) {
        Objects.requireNonNull(userId, "userId");
        BeanResult<Notification> beans = new BeanResult<>(Notification.class, table);
        DBCommand cmd = beans.getCommand();
        cmd.where(table.userId.is(userId));
        if (state != null) {
            cmd.where(table.state.is(state.name()));
        }
        if (group != null) {
            cmd.where(table.group.is(group.name()));
        }
        cmd.orderBy(table.timestamp, true);
        cmd.orderBy(table.id, true);
        beans.fetch(getConnection());
        return Collections.unmodifiableList(beans);
    }

    @Override
    public int countUnread(Integer userId) {
        Objects.requireNonNull(userId, "userId");
        DBCommand cmd = db.createCommand();
        cmd.select(table.id.count());
        cmd.where(table.userId.is(userId));
        cmd.where(table.state.is(Notification.State.UNREAD.name()));
        return db.querySingleInt(cmd, 0, getConnection());
    }

    @Override
    public boolean hasUnread(Integer userId) {
        return countUnread(userId) > 0;
    }

    @Override
    public boolean hasSystemNotification(Integer userId, String label) {
        Objects.requireNonNull(userId, "userId");
        Objects.requireNonNull(label, "label");
        DBCommand cmd = db.createCommand();
        cmd.select(table.id.count());
        cmd.where(table.userId.is(userId));
        cmd.where(table.group.is(Notification.Group.system.name()));
        cmd.where(table.label.is(label));
        return db.querySingleInt(cmd, 0, getConnection()) > 0;
    }

    @Override
    public boolean markRead(BigDecimal id, Integer userId) {
        Objects.requireNonNull(id, "id");
        Objects.requireNonNull(userId, "userId");
        DBCommand cmd = db.createCommand();
        cmd.set(table.state.to(Notification.State.READ.name()));
        cmd.where(table.id.is(id));
        cmd.where(table.userId.is(userId));
        cmd.where(table.state.is(Notification.State.UNREAD.name()));
        return db.executeUpdate(cmd, getConnection()) > 0;
    }

    @Override
    public int markAllRead(Integer userId, Notification.Group group) {
        Objects.requireNonNull(userId, "userId");
        DBCommand cmd = db.createCommand();
        cmd.set(table.state.to(Notification.State.READ.name()));
        cmd.where(table.userId.is(userId));
        cmd.where(table.state.is(Notification.State.UNREAD.name()));
        if (group != null) {
            cmd.where(table.group.is(group.name()));
        }
        return db.executeUpdate(cmd, getConnection());
    }
}
