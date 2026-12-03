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
        return notification;
    }

    @Override
    public void insert(Notification notification) {
        Objects.requireNonNull(notification, "notification");
        if (notification.getId() != null) {
            throw new IllegalArgumentException("Only new notifications can be inserted.");
        }
        Objects.requireNonNull(notification.getUserId(), "userId");
        Objects.requireNonNull(notification.getJobId(), "jobId");
        Objects.requireNonNull(notification.getConversationId(), "conversationId");
        if (notification.getLabel() == null || notification.getLabel().isBlank()) {
            throw new IllegalArgumentException("Notification text is required.");
        }
        DBRecord message = new DBRecord();
        DBRecord record = new DBRecord();
        try {
            message.read(db.tableWorkflowConversation, notification.getConversationId(), getConnection());
            if (notification.getJobId().compareTo(message.getDecimal(db.tableWorkflowConversation.jobId)) != 0) {
                throw new IllegalArgumentException("The message does not belong to the notification job.");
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
    public List<Notification> findByUserId(Integer userId, Notification.State state) {
        Objects.requireNonNull(userId, "userId");
        BeanResult<Notification> beans = new BeanResult<>(Notification.class, table);
        DBCommand cmd = beans.getCommand();
        cmd.where(table.userId.is(userId));
        if (state != null) {
            cmd.where(table.state.is(state.name()));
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
    public int markAllRead(Integer userId) {
        Objects.requireNonNull(userId, "userId");
        DBCommand cmd = db.createCommand();
        cmd.set(table.state.to(Notification.State.READ.name()));
        cmd.where(table.userId.is(userId));
        cmd.where(table.state.is(Notification.State.UNREAD.name()));
        return db.executeUpdate(cmd, getConnection());
    }
}
