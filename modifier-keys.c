/* Poll platform modifiers independently of the last Emacs input event. */
#include <emacs-module.h>

int plugin_is_GPL_compatible;

#if defined(__APPLE__)
#include <CoreGraphics/CoreGraphics.h>
#elif defined(__linux__)
#include <gdk/gdk.h>
#else
#error "Unsupported modifier-key platform"
#endif

static emacs_value pressed(emacs_env *env, ptrdiff_t nargs,
                           emacs_value *args, void *data)
{
    emacs_value keys[6];
    ptrdiff_t count = 0;
#if defined(__APPLE__)
    CGEventFlags flags = CGEventSourceFlagsState(kCGEventSourceStateHIDSystemState);
    if (flags & kCGEventFlagMaskAlternate) keys[count++] = env->intern(env, "option");
    if (flags & kCGEventFlagMaskCommand) keys[count++] = env->intern(env, "command");
    if (flags & kCGEventFlagMaskControl) keys[count++] = env->intern(env, "control");
    if (flags & kCGEventFlagMaskShift) keys[count++] = env->intern(env, "shift");
#elif defined(__linux__)
    /* On Wayland, keyboard state follows focus on Emacs's display. */
    GdkDisplay *display = gdk_display_get_default();
    if (!display)
        return env->intern(env, "nil");

    GdkKeymap *keymap = gdk_keymap_get_for_display(display);
    guint flags = gdk_keymap_get_modifier_state(keymap);
    if (flags & GDK_MOD1_MASK) keys[count++] = env->intern(env, "alt");
    if (flags & (GDK_MOD4_MASK | GDK_SUPER_MASK)) keys[count++] = env->intern(env, "super");
    if (flags & GDK_META_MASK) keys[count++] = env->intern(env, "meta");
    if (flags & GDK_HYPER_MASK) keys[count++] = env->intern(env, "hyper");
    if (flags & GDK_CONTROL_MASK) keys[count++] = env->intern(env, "control");
    if (flags & GDK_SHIFT_MASK) keys[count++] = env->intern(env, "shift");
#endif
    return env->funcall(env, env->intern(env, "list"), count, keys);
}

int emacs_module_init(struct emacs_runtime *runtime)
{
    emacs_env *env = runtime->get_environment(runtime);
    emacs_value args[] = {
        env->intern(env, "modifier-keys-pressed"),
        env->make_function(env, 0, 0, pressed,
                           "Return the active platform modifiers before Emacs remapping.",
                           NULL)
    };
    env->funcall(env, env->intern(env, "fset"), 2, args);
    return env->non_local_exit_check(env) != emacs_funcall_exit_return;
}
