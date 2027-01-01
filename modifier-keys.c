/* Poll modifiers independently of the last Emacs input event. */
#include <emacs-module.h>
#include <stdbool.h>

int plugin_is_GPL_compatible;

enum modifier { META, CONTROL };

#if defined(__APPLE__)
#include <CoreGraphics/CoreGraphics.h>

static bool modifier_down(enum modifier key)
{
    CGEventFlags flags = CGEventSourceFlagsState(kCGEventSourceStateHIDSystemState);
    /* Both Option and Command are Meta in this configuration. */
    switch (key) {
    case META: return flags & (kCGEventFlagMaskAlternate | kCGEventFlagMaskCommand);
    case CONTROL: return flags & kCGEventFlagMaskControl;
    }
    return false;
}
#else
#error "No modifier_down implementation for this platform"
#endif

static emacs_value down_p(emacs_env *env, ptrdiff_t nargs,
                          emacs_value *args, void *data)
{
    return env->intern(env, modifier_down(*(enum modifier *)data) ? "t" : "nil");
}

int emacs_module_init(struct emacs_runtime *runtime)
{
    emacs_env *env = runtime->get_environment(runtime);
    static struct {
        enum modifier key;
        const char *name, *doc;
    } bindings[] = {
        {META, "meta-down-p", "Return t if a Meta key is currently held down."},
        {CONTROL, "ctrl-down-p", "Return t if Control is currently held down."},
    };

    for (size_t i = 0; i < sizeof bindings / sizeof bindings[0]; ++i) {
        emacs_value args[] = {
            env->intern(env, bindings[i].name),
            env->make_function(env, 0, 0, down_p, bindings[i].doc, &bindings[i].key)
        };
        env->funcall(env, env->intern(env, "fset"), 2, args);
        if (env->non_local_exit_check(env) != emacs_funcall_exit_return)
            return 1;
    }
    return 0;
}
