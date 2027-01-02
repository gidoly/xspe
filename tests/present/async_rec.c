/* async_rec.c - deterministic perf & correctness test for common/async_rec.h.
 * SPDX-License-Identifier: GPL-3.0-or-later
 */
#if !defined(CTIL_ONE_THREAD) && !defined(_WIN32)
#ifndef _POSIX_C_SOURCE
#define _POSIX_C_SOURCE 200809L
#endif
#endif

#include <stdint.h>
#include <stdio.h>
#include <string.h>

#include "async_rec.h"

enum {
	OP_MIXED = 1u,
	OP_MILESTONE = 2u,
	OP_HOLD = 3u,
	OP_REENTER = 4u,
	OP_FAIL = 5u
};

struct pkt_mixed {
	uint64_t seq;
	uint32_t expected_bytes;
	uint32_t seed;
};

struct rec_state {
	struct async_rec *q;
	uint64_t main_tid;
	uint64_t expected_seq;
	uint64_t order_errors;
	uint64_t payload_errors;
	uint64_t off_thread_runs;
	uint64_t total_runs;
	uint64_t milestones_seen;
	uint64_t last_milestone_seq;
	uint64_t burn_ns;
	int hold_gate;
	int hold_entered;
	int reenter_ok;
};

static uint8_t pattern_byte(uint32_t seed, uint32_t idx)
{
	return (uint8_t)((seed * 31u + idx * 17u + 0x5Au) & 0xFFu);
}

static int test_exec(void *ctx, uint32_t op, const void *payload,
		     uint32_t bytes, uint64_t milestone_seq)
{
	struct rec_state *st = (struct rec_state *)ctx;
	st->total_runs++;
	if (async_rec_self_tid() != st->main_tid)
		st->off_thread_runs++;
	if (milestone_seq != 0u) {
		st->milestones_seen++;
		st->last_milestone_seq = milestone_seq;
	}
	if (op == OP_MIXED) {
		const struct pkt_mixed *p = (const struct pkt_mixed *)payload;
		const uint8_t *tail_bytes = (const uint8_t *)payload + sizeof *p;
		uint32_t extra, k;
		if (bytes < sizeof *p || p->expected_bytes != bytes) {
			st->payload_errors++;
			return 0;
		}
		if (p->seq != st->expected_seq)
			st->order_errors++;
		st->expected_seq = p->seq + 1u;
		extra = bytes - (uint32_t)sizeof *p;
		for (k = 0; k < extra; k++) {
			if (tail_bytes[k] != pattern_byte(p->seed, k)) {
				st->payload_errors++;
				break;
			}
		}
#ifndef CTIL_ONE_THREAD
		if (st->burn_ns != 0u) {
			uint64_t t0 = async_rec_now_ns(st->q);
			while ((async_rec_now_ns(st->q) - t0) < st->burn_ns)
				async_rec_yield();
		}
#endif
		return 0;
	}
	if (op == OP_MILESTONE) {
		return 0;
	}
	if (op == OP_HOLD) {
#ifndef CTIL_ONE_THREAD
		__atomic_store_n(&st->hold_entered, 1, __ATOMIC_RELEASE);
		while (__atomic_load_n(&st->hold_gate, __ATOMIC_ACQUIRE) == 0)
			async_rec_yield();
#endif
		return 0;
	}
	if (op == OP_REENTER) {
		/* Must return immediately without deadlocking when called on worker thread */
		(void)async_rec_drain(st->q);
		(void)async_rec_wait_milestone(st->q, 999999u);
		st->reenter_ok = 1;
		return 0;
	}
	if (op == OP_FAIL) {
		return -19;
	}
	return 0;
}

static int push_mixed(struct async_rec *q, uint64_t seq, uint32_t extra_bytes,
		      int as_milestone, uint64_t *out_mseq)
{
	uint32_t total = (uint32_t)sizeof(struct pkt_mixed) + extra_bytes;
	uint8_t *dst = (uint8_t *)async_rec_reserve(q, OP_MIXED, total);
	struct pkt_mixed hdr;
	uint32_t k;
	if (!dst)
		return -1;
	hdr.seq = seq;
	hdr.expected_bytes = total;
	hdr.seed = (uint32_t)(seq * 2654435761u);
	memcpy(dst, &hdr, sizeof hdr);
	for (k = 0; k < extra_bytes; k++)
		dst[sizeof hdr + k] = pattern_byte(hdr.seed, k);
	if (as_milestone) {
		uint64_t mseq = async_rec_commit_milestone(q);
		if (out_mseq)
			*out_mseq = mseq;
	} else {
		async_rec_commit(q);
	}
	return 0;
}

int main(void)
{
	struct async_rec q;
	struct rec_state st;
	uint64_t i;

	/* 1. Mode allow checks (deterministic, disable, env_val="0", CTIL_ONE_THREAD) */
#ifdef CTIL_ONE_THREAD
	if (async_rec_mode_allows(0u, NULL) != 0 ||
	    async_rec_mode_allows(0u, "1") != 0) {
		fprintf(stderr, "CTIL_ONE_THREAD must disallow async\n");
		return 1;
	}
#else
	if (async_rec_mode_allows(0u, NULL) != 1 ||
	    async_rec_mode_allows(0u, "1") != 1 ||
	    async_rec_mode_allows(0u, "0") != 0 ||
	    async_rec_mode_allows(ASYNC_SUBMIT_MODE_DETERMINISTIC, "1") != 0 ||
	    async_rec_mode_allows(ASYNC_SUBMIT_MODE_DISABLE, "1") != 0) {
		fprintf(stderr, "async_rec_mode_allows mismatch\n");
		return 1;
	}
#endif

	/* 2. FIFO ordering across 100k mixed-size packets + ring wrap-around */
	memset(&st, 0, sizeof st);
	st.q = &q;
	st.main_tid = async_rec_self_tid();
	st.expected_seq = 1u;
	if (async_rec_start_ex(&q, test_exec, &st, (64u << 10),
			       async_rec_mode_allows(0u, NULL)) != 0) {
		fprintf(stderr, "async_rec_start_ex (FIFO) failed\n");
		return 1;
	}
	for (i = 1u; i <= 100000u; i++) {
		uint32_t extra = (uint32_t)((i * 37u) % 257u);
		if (push_mixed(&q, i, extra, 0, NULL) != 0) {
			fprintf(stderr, "push_mixed failed at %llu\n",
				(unsigned long long)i);
			async_rec_stop(&q);
			return 1;
		}
	}
	if (async_rec_drain(&q) != 0) {
		fprintf(stderr, "FIFO drain returned error\n");
		async_rec_stop(&q);
		return 1;
	}
	if (st.order_errors != 0u || st.payload_errors != 0u ||
	    st.expected_seq != 100001u || st.total_runs != 100000u) {
		fprintf(stderr, "FIFO mismatch: ord=%llu pay=%llu exp=%llu runs=%llu\n",
			(unsigned long long)st.order_errors,
			(unsigned long long)st.payload_errors,
			(unsigned long long)st.expected_seq,
			(unsigned long long)st.total_runs);
		async_rec_stop(&q);
		return 1;
	}
#ifndef CTIL_ONE_THREAD
	if (st.off_thread_runs != 100000u || q.wraps == 0u || q.publishes == 0u) {
		fprintf(stderr, "async counters unexpected: off=%llu wraps=%llu pub=%llu\n",
			(unsigned long long)st.off_thread_runs,
			(unsigned long long)q.wraps,
			(unsigned long long)q.publishes);
		async_rec_stop(&q);
		return 1;
	}
	/* Oversize guard (> cap/2 returns NULL) */
	if (async_rec_reserve(&q, OP_MILESTONE, q.cap / 2u) != NULL ||
	    q.oversize_rejects == 0u) {
		fprintf(stderr, "oversize guard did not reject > cap/2\n");
		async_rec_stop(&q);
		return 1;
	}
	/* Re-entrancy guard from worker thread */
	if (async_rec_reserve(&q, OP_REENTER, 0u) == NULL) {
		fprintf(stderr, "reserve OP_REENTER failed\n");
		async_rec_stop(&q);
		return 1;
	}
	async_rec_commit(&q);
	if (async_rec_drain(&q) != 0 || st.reenter_ok != 1) {
		fprintf(stderr, "re-entrancy guard failed\n");
		async_rec_stop(&q);
		return 1;
	}
#else
	if (st.off_thread_runs != 0u || q.inline_runs != 100000u) {
		fprintf(stderr, "CTIL_ONE_THREAD ran off-thread\n");
		async_rec_stop(&q);
		return 1;
	}
#endif
	async_rec_stop(&q);

#ifndef CTIL_ONE_THREAD
	/* 3. 32 KiB batch publish + milestone early wakeup before later packets finish */
	memset(&st, 0, sizeof st);
	st.q = &q;
	st.main_tid = async_rec_self_tid();
	st.expected_seq = 1u;
	if (async_rec_start_ex(&q, test_exec, &st, (64u << 10), 1) != 0) {
		fprintf(stderr, "async_rec_start_ex (milestone) failed\n");
		return 1;
	}
	{
		uint64_t mseq = 0u;
		uint64_t pub_before = q.publishes;
		/* Small commit (< 32 KiB) must NOT publish yet */
		if (push_mixed(&q, 1u, 16u, 0, NULL) != 0) {
			fprintf(stderr, "push_mixed (batch) failed\n");
			async_rec_stop(&q);
			return 1;
		}
		if (q.publishes != pub_before || async_rec_behind_bytes(&q) == 0u) {
			fprintf(stderr, "expected deferred publish < 32 KiB\n");
			async_rec_stop(&q);
			return 1;
		}
		/* Milestone commit publishes immediately */
		if (push_mixed(&q, 2u, 16u, 1, &mseq) != 0 || mseq != 1u) {
			fprintf(stderr, "milestone commit failed\n");
			async_rec_stop(&q);
			return 1;
		}
		/* Enqueue a blocking OP_HOLD packet AFTER the milestone */
		if (async_rec_reserve(&q, OP_HOLD, 0u) == NULL) {
			fprintf(stderr, "reserve OP_HOLD failed\n");
			async_rec_stop(&q);
			return 1;
		}
		async_rec_commit(&q);
		async_rec_publish(&q);

		/* wait_milestone(1) MUST return while OP_HOLD is still blocked! */
		if (async_rec_wait_milestone(&q, mseq) != 0) {
			fprintf(stderr, "wait_milestone(1) failed\n");
			__atomic_store_n(&st.hold_gate, 1, __ATOMIC_RELEASE);
			async_rec_stop(&q);
			return 1;
		}
		if (st.last_milestone_seq != 1u) {
			fprintf(stderr, "milestone_seq mismatch\n");
			__atomic_store_n(&st.hold_gate, 1, __ATOMIC_RELEASE);
			async_rec_stop(&q);
			return 1;
		}
		/* Release OP_HOLD and drain cleanly */
		__atomic_store_n(&st.hold_gate, 1, __ATOMIC_RELEASE);
		if (async_rec_drain(&q) != 0 || st.hold_entered != 1) {
			fprintf(stderr, "post-hold drain failed\n");
			async_rec_stop(&q);
			return 1;
		}
	}
	async_rec_stop(&q);

	/* 4. Spin-then-park backpressure on a small 64 KiB ring */
	memset(&st, 0, sizeof st);
	st.q = &q;
	st.main_tid = async_rec_self_tid();
	st.expected_seq = 1u;
	st.burn_ns = 600000u; /* 600 us > 200 us ASYNC_REC_SPIN_NS -> guarantees spin + park */
	if (async_rec_start_ex(&q, test_exec, &st, (64u << 10), 1) != 0) {
		fprintf(stderr, "async_rec_start_ex (backpressure) failed\n");
		return 1;
	}
	for (i = 1u; i <= 32u; i++) {
		if (push_mixed(&q, i, 4096u, 0, NULL) != 0) {
			fprintf(stderr, "backpressure push failed at %llu\n",
				(unsigned long long)i);
			async_rec_stop(&q);
			return 1;
		}
	}
	if (async_rec_drain(&q) != 0 || st.order_errors != 0u ||
	    st.payload_errors != 0u || st.total_runs != 32u ||
	    q.spin_waits == 0u || q.park_waits == 0u) {
		fprintf(stderr, "backpressure check failed: runs=%llu spin=%llu park=%llu\n",
			(unsigned long long)st.total_runs,
			(unsigned long long)q.spin_waits,
			(unsigned long long)q.park_waits);
		async_rec_stop(&q);
		return 1;
	}
	async_rec_stop(&q);
#endif

	/* 5. Deterministic / disabled / env="0" inline execution (0 worker runs) */
	memset(&st, 0, sizeof st);
	st.q = &q;
	st.main_tid = async_rec_self_tid();
	st.expected_seq = 1u;
	if (async_rec_start_ex(&q, test_exec, &st, (64u << 10),
			       async_rec_mode_allows(ASYNC_SUBMIT_MODE_DETERMINISTIC, "1")) != 0) {
		fprintf(stderr, "async_rec_start_ex (inline) failed\n");
		return 1;
	}
	for (i = 1u; i <= 128u; i++) {
		uint64_t mseq = 0u;
		if (push_mixed(&q, i, (uint32_t)(i * 16u), (i == 64u), &mseq) != 0) {
			fprintf(stderr, "inline push failed\n");
			async_rec_stop(&q);
			return 1;
		}
		if (i == 64u && mseq != 1u) {
			fprintf(stderr, "inline milestone seq mismatch\n");
			async_rec_stop(&q);
			return 1;
		}
	}
	if (st.off_thread_runs != 0u || q.worker_runs != 0u ||
	    q.inline_runs != 128u || st.order_errors != 0u ||
	    st.payload_errors != 0u || async_rec_behind_bytes(&q) != 0u) {
		fprintf(stderr, "inline mode mismatch: off=%llu wrk=%llu inl=%llu\n",
			(unsigned long long)st.off_thread_runs,
			(unsigned long long)q.worker_runs,
			(unsigned long long)q.inline_runs);
		async_rec_stop(&q);
		return 1;
	}
	async_rec_stop(&q);

	/* 6. Clean async_rec_stop drain + error propagation (async_rec_err) */
	memset(&st, 0, sizeof st);
	st.q = &q;
	st.main_tid = async_rec_self_tid();
	st.expected_seq = 1u;
	if (async_rec_start_ex(&q, test_exec, &st, (64u << 10),
			       async_rec_mode_allows(0u, NULL)) != 0) {
		fprintf(stderr, "async_rec_start_ex (err) failed\n");
		return 1;
	}
	if (push_mixed(&q, 1u, 32u, 0, NULL) != 0) {
		async_rec_stop(&q);
		return 1;
	}
	if (async_rec_reserve(&q, OP_FAIL, 0u) == NULL) {
		async_rec_stop(&q);
		return 1;
	}
	async_rec_commit(&q);
	if (push_mixed(&q, 2u, 32u, 0, NULL) != 0) {
		async_rec_stop(&q);
		return 1;
	}
	/* Do not call async_rec_drain before stop: async_rec_stop must publish & drain */
	async_rec_stop(&q);
	if (async_rec_err(&q) != -19 || st.total_runs != 3u ||
	    st.expected_seq != 3u) {
		fprintf(stderr, "stop/err mismatch: err=%d runs=%llu exp=%llu\n",
			async_rec_err(&q),
			(unsigned long long)st.total_runs,
			(unsigned long long)st.expected_seq);
		return 1;
	}

	/* 7. Producer-local staging batch, partial-batch flush, & 120k burst */
	memset(&st, 0, sizeof st);
	st.q = &q;
	st.main_tid = async_rec_self_tid();
	st.expected_seq = 1u;
	if (async_rec_start_ex(&q, test_exec, &st, (64u << 10),
			       async_rec_mode_allows(0u, NULL)) != 0) {
		fprintf(stderr, "async_rec_start_ex (batch) failed\n");
		return 1;
	}
	{
		uint64_t seq = 1u;
		uint64_t expected_milestones = 0u;
		uint64_t mseq = 0u;
		uint64_t empty_runs = 0u;
		uint32_t pkt_slot = (uint32_t)sizeof(struct async_rec_hdr) +
				    async_rec_align16((uint32_t)sizeof(struct pkt_mixed));
		uint32_t init_batch = q.batch_bytes;
		uint32_t batch_cmds;
		uint32_t max_observed_batch = init_batch;
		struct pkt_mixed pkt;

		/* 7.0. Refuse NULL payload with non-zero length before reserving */
		if (async_rec_push(&q, OP_MIXED, NULL, (uint32_t)sizeof pkt) == 0 ||
		    q.cur_ptr != NULL || q.pending != 0u || q.publishes != 0u) {
			fprintf(stderr, "null-payload refusal failed\n");
			async_rec_stop(&q);
			return 1;
		}
		/* Allow NULL payload when payload_bytes == 0 */
		if (async_rec_push(&q, OP_MILESTONE, NULL, 0u) != 0) {
			fprintf(stderr, "zero-byte null payload push failed\n");
			async_rec_stop(&q);
			return 1;
		}
		empty_runs++;
		if (async_rec_drain(&q) != 0) {
			fprintf(stderr, "post-empty drain failed\n");
			async_rec_stop(&q);
			return 1;
		}
		{
			uint64_t pub_base = q.publishes;
			uint64_t pend_base = q.pending;
			init_batch = q.batch_bytes;
			batch_cmds = init_batch > pkt_slot
				     ? (init_batch + pkt_slot - 1u) / pkt_slot
				     : 1u;

			/* 7a. Stage commands below adaptive batch_bytes threshold */
			for (i = 0u; i < (uint64_t)(batch_cmds - 1u); i++) {
				pkt.seq = seq;
				pkt.expected_bytes = (uint32_t)sizeof pkt;
				pkt.seed = (uint32_t)(seq * 2654435761u);
				if (async_rec_push(&q, OP_MIXED, &pkt, (uint32_t)sizeof pkt) != 0) {
					fprintf(stderr, "async_rec_push failed at %llu\n",
						(unsigned long long)seq);
					async_rec_stop(&q);
					return 1;
				}
				seq++;
			}
#ifndef CTIL_ONE_THREAD
			if (q.publishes != pub_base ||
			    q.pending_cmds != (batch_cmds - 1u) ||
			    (q.pending - pend_base) >= (uint64_t)init_batch) {
				fprintf(stderr, "batch threshold premature publish: pub=%llu pend=%u\n",
					(unsigned long long)q.publishes, q.pending_cmds);
				async_rec_stop(&q);
				return 1;
			}
#else
			(void)pub_base;
			(void)pend_base;
#endif
			/* Next command crosses batch_bytes -> single publish */
			pkt.seq = seq;
			pkt.expected_bytes = (uint32_t)sizeof pkt;
			pkt.seed = (uint32_t)(seq * 2654435761u);
			if (async_rec_push(&q, OP_MIXED, &pkt, (uint32_t)sizeof pkt) != 0) {
				async_rec_stop(&q);
				return 1;
			}
			seq++;
#ifndef CTIL_ONE_THREAD
			if (q.publishes != (pub_base + 1u) || q.pending_cmds != 0u) {
				fprintf(stderr, "batch threshold did not publish: pub=%llu pend=%u\n",
					(unsigned long long)q.publishes, q.pending_cmds);
				async_rec_stop(&q);
				return 1;
			}
#endif

			/* 7b. Partial batch flushed by async_rec_flush */
			{
				uint32_t cur_cmds = q.batch_bytes > pkt_slot
						    ? (q.batch_bytes + pkt_slot - 1u) / pkt_slot
						    : 2u;
				uint32_t partial_cmds = cur_cmds > 2u ? (cur_cmds / 2u) : 1u;
				for (i = 0u; i < (uint64_t)partial_cmds; i++) {
					pkt.seq = seq;
					pkt.expected_bytes = (uint32_t)sizeof pkt;
					pkt.seed = (uint32_t)(seq * 2654435761u);
					if (async_rec_push(&q, OP_MIXED, &pkt, (uint32_t)sizeof pkt) != 0) {
						async_rec_stop(&q);
						return 1;
					}
					seq++;
				}
#ifndef CTIL_ONE_THREAD
				if (q.publishes != (pub_base + 1u) ||
				    q.pending_cmds != partial_cmds) {
					fprintf(stderr, "partial batch state mismatch: pub=%llu pend=%u\n",
						(unsigned long long)q.publishes, q.pending_cmds);
					async_rec_stop(&q);
					return 1;
				}
#endif
			}
			async_rec_flush(&q);
#ifndef CTIL_ONE_THREAD
			if (q.publishes != (pub_base + 2u) || q.pending_cmds != 0u) {
				fprintf(stderr, "async_rec_flush mismatch: pub=%llu pend=%u\n",
					(unsigned long long)q.publishes, q.pending_cmds);
				async_rec_stop(&q);
				return 1;
			}
#endif
		}

		/* 7c. Partial batch flushed by milestone + wait_milestone */
		for (i = 0u; i < 13u; i++) {
			if (push_mixed(&q, seq++, 0u, 0, NULL) != 0) {
				async_rec_stop(&q);
				return 1;
			}
		}
		if (push_mixed(&q, seq++, 0u, 1, &mseq) != 0 || mseq != ++expected_milestones) {
			fprintf(stderr, "partial-batch milestone commit failed\n");
			async_rec_stop(&q);
			return 1;
		}
		if (async_rec_wait_milestone(&q, mseq) != 0 || st.expected_seq != seq) {
			fprintf(stderr, "partial-batch wait_milestone mismatch: exp=%llu want=%llu\n",
				(unsigned long long)st.expected_seq,
				(unsigned long long)seq);
			async_rec_stop(&q);
			return 1;
		}

		/* 7d. Partial batch flushed by async_rec_drain */
		for (i = 0u; i < 11u; i++) {
			if (push_mixed(&q, seq++, 0u, 0, NULL) != 0) {
				async_rec_stop(&q);
				return 1;
			}
		}
		if (async_rec_drain(&q) != 0 || st.expected_seq != seq) {
			fprintf(stderr, "partial-batch drain mismatch\n");
			async_rec_stop(&q);
			return 1;
		}

		/* 7e. 120k high-volume burst with interleaved milestones */
		for (i = 1u; i <= 120000u; i++) {
			if ((i % 10000u) == 0u) {
				if (push_mixed(&q, seq++, 0u, 1, &mseq) != 0 ||
				    mseq != ++expected_milestones) {
					fprintf(stderr, "burst milestone failed at %llu\n",
						(unsigned long long)i);
					async_rec_stop(&q);
					return 1;
				}
			} else {
				pkt.seq = seq++;
				pkt.expected_bytes = (uint32_t)sizeof pkt;
				pkt.seed = (uint32_t)(pkt.seq * 2654435761u);
				if (async_rec_push(&q, OP_MIXED, &pkt, (uint32_t)sizeof pkt) != 0) {
					fprintf(stderr, "burst push failed at %llu\n",
						(unsigned long long)i);
					async_rec_stop(&q);
					return 1;
				}
				if (q.batch_bytes > max_observed_batch)
					max_observed_batch = q.batch_bytes;
			}
		}
		if (async_rec_wait_milestone(&q, expected_milestones) != 0) {
			fprintf(stderr, "burst final wait_milestone failed\n");
			async_rec_stop(&q);
			return 1;
		}

		/* 7f. Final partial batch flushed strictly by async_rec_stop (no drain/flush) */
		for (i = 0u; i < 7u; i++) {
			pkt.seq = seq++;
			pkt.expected_bytes = (uint32_t)sizeof pkt;
			pkt.seed = (uint32_t)(pkt.seq * 2654435761u);
			if (async_rec_push(&q, OP_MIXED, &pkt, (uint32_t)sizeof pkt) != 0) {
				async_rec_stop(&q);
				return 1;
			}
		}
		async_rec_stop(&q);
		if (st.order_errors != 0u || st.payload_errors != 0u ||
		    st.expected_seq != seq || st.total_runs != (seq - 1u + empty_runs) ||
		    st.milestones_seen != expected_milestones) {
			fprintf(stderr, "batch stress mismatch: ord=%llu pay=%llu exp=%llu want=%llu ms=%llu\n",
				(unsigned long long)st.order_errors,
				(unsigned long long)st.payload_errors,
				(unsigned long long)st.expected_seq,
				(unsigned long long)seq,
				(unsigned long long)st.milestones_seen);
			return 1;
		}
#ifndef CTIL_ONE_THREAD
		if (q.publishes == 0u || q.publishes >= (120000u / 32u) ||
		    max_observed_batch <= init_batch ||
		    q.batch_bytes < q.min_batch_bytes ||
		    q.batch_bytes > q.max_batch_bytes ||
		    q.idle_spin_ns > (ASYNC_REC_SPIN_NS / 4u)) {
			fprintf(stderr,
				"adaptive batch/spin unexpected: pub=%llu batch=%u..%u max_obs=%u spin_ns=%llu\n",
				(unsigned long long)q.publishes,
				q.min_batch_bytes, q.max_batch_bytes,
				max_observed_batch,
				(unsigned long long)q.idle_spin_ns);
			return 1;
		}
#if !ASYNC_REC_HAS_CPU_RELAX
		if (q.idle_spin_ns != 0u || q.idle_spin_hits != 0u ||
		    q.idle_spin_misses != 0u) {
			fprintf(stderr, "yield fallback must skip idle spin\n");
			return 1;
		}
#endif
#else
		(void)max_observed_batch;
#endif
	}

	printf("async_rec ok\n");
	return 0;
}
