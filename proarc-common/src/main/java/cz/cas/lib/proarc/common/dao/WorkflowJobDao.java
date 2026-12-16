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
package cz.cas.lib.proarc.common.dao;

import cz.cas.lib.proarc.common.workflow.model.Job;
import cz.cas.lib.proarc.common.workflow.model.JobFilter;
import cz.cas.lib.proarc.common.workflow.model.JobView;
import java.math.BigDecimal;
import java.util.List;

/**
 *
 * @author Jan Pokorsky
 */
public interface WorkflowJobDao extends Dao {

    Job create();

    Job find(BigDecimal id);

    List<Job> findByGroupId(BigDecimal groupId);

    /** Replaces or clears the sole group assignment using the supplied optimistic lock. */
    Job assignGroup(BigDecimal jobId, BigDecimal groupId, java.sql.Timestamp timestamp);

    List<Job> findByMilestoneId(BigDecimal milestoneId);

    /** Replaces or clears the sole milestone using the supplied optimistic lock. */
    Job assignMilestone(BigDecimal jobId, BigDecimal milestoneId, java.sql.Timestamp timestamp);

    void update(Job job) throws ConcurrentModificationException;

    List<JobView> view(JobFilter filter);

    String getDevice(BigDecimal id);

    List<BigDecimal> getJobIdFromDevice(String deviceId);

    void delete(BigDecimal id);
}
