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

import cz.cas.lib.proarc.common.dao.WorkflowLabelDao;
import cz.cas.lib.proarc.common.workflow.model.WorkflowLabel;
import cz.cas.lib.proarc.common.dao.ConcurrentModificationException;
import java.math.BigDecimal;
import java.sql.Timestamp;
import java.util.Collections;
import java.util.List;
import java.util.Objects;
import org.apache.empire.data.bean.BeanResult;
import org.apache.empire.db.DBCommand;
import org.apache.empire.db.DBRecord;
import org.apache.empire.db.exceptions.RecordNotFoundException;
import org.apache.empire.db.exceptions.RecordUpdateInvalidException;

public final class EmpireWorkflowLabelDao extends EmpireDao implements WorkflowLabelDao {

    private final ProarcDatabase.WorkflowLabelTable table;

    public EmpireWorkflowLabelDao(ProarcDatabase db) {
        super(db);
        table = db.tableWorkflowLabel;
    }

    @Override
    public WorkflowLabel create() {
        return new WorkflowLabel();
    }

    @Override
    public void update(WorkflowLabel label) {
        Objects.requireNonNull(label, "label");
        if (label.getLabel() == null || label.getLabel().isBlank()) {
            throw new IllegalArgumentException("A label is required.");
        }
        if (label.getColor() != null && !label.getColor().matches("#[0-9a-fA-F]{6}")) {
            throw new IllegalArgumentException("Color must use #RRGGBB format.");
        }
        DBRecord record = new DBRecord();
        try {
            Timestamp created;
            if (label.getId() == null) {
                record.create(table);
                created = new Timestamp(System.currentTimeMillis());
                label.setTimestamp(created);
            } else {
                Objects.requireNonNull(label.getTimestamp(), "timestamp");
                record.read(table, label.getId(), getConnection());
                created = (Timestamp) record.getValue(table.created);
            }
            label.setCreated(created);
            record.setRecordValues(label);
            // setRecordValues skips the read-only optimistic lock column.
            record.setValue(table.timestamp, label.getTimestamp());
            record.setModified(table.label, true);
            try {
                record.update(getConnection());
            } catch (RecordUpdateInvalidException ex) {
                throw new ConcurrentModificationException(ex);
            }
            record.setBeanProperties(label);
        } finally {
            record.close();
        }
    }

    @Override
    public WorkflowLabel find(BigDecimal id) {
        Objects.requireNonNull(id, "id");
        DBRecord record = new DBRecord();
        try {
            record.read(table, id, getConnection());
            WorkflowLabel result = new WorkflowLabel();
            record.setBeanProperties(result);
            return result;
        } catch (RecordNotFoundException ex) {
            return null;
        } finally {
            record.close();
        }
    }

    @Override
    public List<WorkflowLabel> findAll() {
        BeanResult<WorkflowLabel> beans = new BeanResult<>(WorkflowLabel.class, table);
        beans.getCommand().orderBy(table.label, table.id);
        beans.fetch(getConnection());
        return Collections.unmodifiableList(beans);
    }

    @Override
    public List<WorkflowLabel> findByJobId(BigDecimal jobId) {
        Objects.requireNonNull(jobId, "jobId");
        BeanResult<WorkflowLabel> beans = new BeanResult<>(WorkflowLabel.class, table);
        DBCommand cmd = beans.getCommand();
        cmd.join(table.id, db.tableWorkflowJobLabel.labelId);
        cmd.where(db.tableWorkflowJobLabel.jobId.is(jobId));
        cmd.orderBy(table.label, table.id);
        beans.fetch(getConnection());
        return Collections.unmodifiableList(beans);
    }

    @Override
    public void addToJob(BigDecimal labelId, BigDecimal jobId) {
        Objects.requireNonNull(labelId, "labelId");
        Objects.requireNonNull(jobId, "jobId");
        DBRecord record = new DBRecord();
        try {
            record.create(db.tableWorkflowJobLabel);
            record.setValue(db.tableWorkflowJobLabel.labelId, labelId);
            record.setValue(db.tableWorkflowJobLabel.jobId, jobId);
            record.update(getConnection());
        } finally {
            record.close();
        }
    }

    @Override
    public void removeFromJob(BigDecimal labelId, BigDecimal jobId) {
        Objects.requireNonNull(labelId, "labelId");
        Objects.requireNonNull(jobId, "jobId");
        DBCommand cmd = db.createCommand();
        cmd.where(db.tableWorkflowJobLabel.labelId.is(labelId));
        cmd.where(db.tableWorkflowJobLabel.jobId.is(jobId));
        db.executeDelete(db.tableWorkflowJobLabel, cmd, getConnection());
    }

    @Override
    public void delete(BigDecimal id) {
        Objects.requireNonNull(id, "id");
        DBCommand cmd = db.createCommand();
        cmd.where(db.tableWorkflowJobLabel.labelId.is(id));
        db.executeDelete(db.tableWorkflowJobLabel, cmd, getConnection());
        cmd = db.createCommand();
        cmd.where(table.id.is(id));
        db.executeDelete(table, cmd, getConnection());
    }
}
