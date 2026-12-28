//////////////////////////////////////////////////////////////////////////
// host events: what the host's own threads have to say to the tasks of its
// node, and the jobs it does for them, said done.
//
// The host can not interrupt a task: it has no way into the VP but the
// calls it is made. So what a thread of the host has to say, a frame drawn,
// a pair built, a read done, it posts, a mailbox id of this node and a
// value, (pii_post), to a ring here. The kernel takes what is in the ring
// each round of its loop, (pii_events), and mails each value to its
// mailbox, which the task waiting there reads as it reads any mail: no
// task asks the host again and again if it is done. A node asleep, the
// kernel in (pii_sleep) with nothing to run, is woken by the post at once,
// which is as near an interrupt as there is.
//
// Included once, by the pii file of the host: the ring is the program's,
// and every thread of it may post. A full ring refuses, -1: 4096 waiting is
// more than a node has jobs out.
//////////////////////////////////////////////////////////////////////////

#ifndef HOST_EVENTS_H
#define HOST_EVENTS_H

#include <inttypes.h>
#include "pii.h"

#ifdef _WIN64
	#include <windows.h>
	static SRWLOCK ev_lock = SRWLOCK_INIT;
	static CONDITION_VARIABLE ev_cond = CONDITION_VARIABLE_INIT;
	#define EV_LOCK() AcquireSRWLockExclusive(&ev_lock)
	#define EV_UNLOCK() ReleaseSRWLockExclusive(&ev_lock)
	#define EV_SIGNAL() WakeAllConditionVariable(&ev_cond)
#else
	#include <pthread.h>
	#include <time.h>
	static pthread_mutex_t ev_lock = PTHREAD_MUTEX_INITIALIZER;
	static pthread_cond_t ev_cond = PTHREAD_COND_INITIALIZER;
	#define EV_LOCK() pthread_mutex_lock(&ev_lock)
	#define EV_UNLOCK() pthread_mutex_unlock(&ev_lock)
	#define EV_SIGNAL() pthread_cond_broadcast(&ev_cond)
#endif

const uint32_t ev_ring_size = 4096;
static struct { uint64_t mbox; int64_t value; } ev_ring[ev_ring_size];
static uint32_t ev_head = 0, ev_count = 0;
//how many wait, read with no lock by the kernel's each round and by the
//sleep: 0 is the common case and costs one load. The compiler's own atomic
//loads and stores, not <atomic>, which put 40 KB on the Windows host
static uint32_t ev_waiting = 0;
#define EV_WAITING() __atomic_load_n(&ev_waiting, __ATOMIC_ACQUIRE)
#define EV_SET_WAITING(n) __atomic_store_n(&ev_waiting, (n), __ATOMIC_RELEASE)

int64_t pii_post(uint64_t mbox, int64_t value)
{
	//any thread of the host, or the VP itself: value mailed to mailbox mbox
	//of this node by the kernel the next round of its loop. 0, or -1 if the
	//ring is full
	EV_LOCK();
	if (ev_count == ev_ring_size)
	{
		EV_UNLOCK();
		return -1;
	}
	auto e = &ev_ring[(ev_head + ev_count) % ev_ring_size];
	e->mbox = mbox;
	e->value = value;
	EV_SET_WAITING(++ev_count);
	EV_SIGNAL();
	EV_UNLOCK();
	return 0;
}

int64_t pii_events(int64_t *buf, uint64_t max)
{
	//as many as max of the posts waiting, oldest first, into buf, the
	//longs of pii_event_mbox and the rest each: how many
	if (!EV_WAITING() || !max) return 0;
	EV_LOCK();
	uint64_t n = ev_count < max ? ev_count : max;
	for (uint64_t i = 0; i < n; ++i)
	{
		auto e = &ev_ring[(ev_head + i) % ev_ring_size];
		buf[i * pii_event_size + pii_event_mbox] = (int64_t)e->mbox;
		buf[i * pii_event_size + pii_event_value] = e->value;
	}
	ev_head = (ev_head + (uint32_t)n) % ev_ring_size;
	ev_count -= (uint32_t)n;
	EV_SET_WAITING(ev_count);
	EV_UNLOCK();
	return (int64_t)n;
}

static bool ev_any()
{
	return EV_WAITING() != 0;
}

#ifndef _WIN64
static void ev_wait(uint64_t usec)
{
	//asleep for usec, or till a post, whichever is first
	EV_LOCK();
	if (!ev_count)
	{
#ifdef __APPLE__
		struct timespec ts = {(time_t)(usec / 1000000), (long)((usec % 1000000) * 1000)};
		pthread_cond_timedwait_relative_np(&ev_cond, &ev_lock, &ts);
#else
		struct timespec ts;
		clock_gettime(CLOCK_REALTIME, &ts);
		uint64_t ns = (uint64_t)ts.tv_nsec + (usec % 1000000) * 1000;
		ts.tv_sec += (time_t)(usec / 1000000 + ns / 1000000000);
		ts.tv_nsec = (long)(ns % 1000000000);
		pthread_cond_timedwait(&ev_cond, &ev_lock, &ts);
#endif
	}
	EV_UNLOCK();
}
#endif

#endif
