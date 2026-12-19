let schedules = {|
#define NEVER UINT64_MAX

enum timing_kind { ONCE, PERIODIC, UNION, INTERSECTION, DIFFERENCE, EMPTY };

struct timing {
    enum timing_kind kind;
    uint64_t offset;
    uint64_t period;
    size_t left;
    size_t right;
    uint64_t prefix;
    uint64_t cycle;
};

static uint64_t min_time(uint64_t a, uint64_t b)
{
    return a < b ? a : b;
}

static uint64_t add_time(uint64_t a, uint64_t b)
{
    return a > NEVER - b ? NEVER : a + b;
}
|}

let scheduler = {|
static bool contains(size_t id, uint64_t time)
{
    const struct timing *rule = &timings[id];
    switch (rule->kind) {
    case ONCE: return time == rule->offset;
    case PERIODIC:
        return time >= rule->offset && (time - rule->offset) % rule->period == 0;
    case UNION: return contains(rule->left, time) || contains(rule->right, time);
    case INTERSECTION: return contains(rule->left, time) && contains(rule->right, time);
    case DIFFERENCE: return contains(rule->left, time) && !contains(rule->right, time);
    case EMPTY: return false;
    }
    return false;
}

/* Return a lower bound on the next matching time. */
static uint64_t candidate(size_t id, uint64_t from)
{
    const struct timing *rule = &timings[id];
    switch (rule->kind) {
    case ONCE: return rule->offset >= from ? rule->offset : NEVER;
    case PERIODIC: {
        if (from <= rule->offset) return rule->offset;
        uint64_t remainder = (from - rule->offset) % rule->period;
        return remainder == 0 ? from : add_time(from, rule->period - remainder);
    }
    case UNION:
        return min_time(candidate(rule->left, from), candidate(rule->right, from));
    case INTERSECTION: {
        uint64_t a = candidate(rule->left, from);
        uint64_t b = candidate(rule->right, from);
        return a > b ? a : b;
    }
    case DIFFERENCE: return candidate(rule->left, from);
    case EMPTY: return NEVER;
    }
    return NEVER;
}

static uint64_t next_time(size_t id, uint64_t from)
{
    const struct timing *rule = &timings[id];
    uint64_t limit = add_time(from > rule->prefix ? from : rule->prefix, rule->cycle);
    for (uint64_t t = candidate(id, from); t < limit; t = candidate(id, t + 1)) {
        if (contains(id, t)) return t;
    }
    return NEVER;
}

static uint64_t next_after(size_t id, uint64_t origin, uint64_t now)
{
    uint64_t next = next_time(id, add_time(now - origin, 1));
    return add_time(origin, next);
}

struct task {
    void (*run)(void);
    const size_t *dependencies;
    size_t count;
};

/* Topological sort of the updates selected for this logical instant. */
static void run_updates(struct task tasks[], size_t count)
{
    bool progress;
    do {
        progress = false;
        bool remaining = false;
        for (size_t i = 0; i < count; ++i) {
            const struct task *task = &tasks[i];
            if (!task->run) continue;
            bool ready = true;
            for (size_t j = 0; j < task->count; ++j) {
                if (tasks[task->dependencies[j]].run) {
                    ready = false;
                    break;
                }
            }
            if (!ready) {
                remaining = true;
                continue;
            }
            task->run();
            tasks[i].run = NULL;
            progress = true;
        }
        if (!remaining) return;
    } while (progress);
    abort(); /* The checked dependency graph should preclude this cycle. */
}
|}
