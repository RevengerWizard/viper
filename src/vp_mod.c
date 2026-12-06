/*
** vp_mod.c
** Module handling
*/

#include <string.h>
#include <stdlib.h>

#if defined(_WIN32)
#define WIN32_LEAN_AND_MEAN
#include <windows.h>
#elif defined(__APPLE__)
#include <mach-o/dyld.h>
#include <limits.h>
#elif defined(__wasm__)
/* nothing */
#else
#include <unistd.h>
#include <limits.h>
#endif

#include "vp_mod.h"
#include "vp_str.h"
#include "vp_err.h"
#include "vp_sema.h"

static Module* mod_new(Str* path)
{
    Module* mod = vp_mem_calloc(1, sizeof(*mod));
    mod->path = path;
    mod->syms = vec_init(Sym*);
    mod->decls = vec_init(Decl*);
    mod->sorted = vec_init(Decl*);
    vp_tab_set(&V->modules, path, mod);
    vec_push(V->mods, mod);
    return mod;
}

static Str* mod_abspath(const char* path)
{
    char buf[4096];
#ifdef _WIN32
    if(!_fullpath(buf, path, sizeof(buf)))
        return NULL;
#else
    if(!realpath(path, buf))
        return NULL;
#endif
    return vp_str_new(buf, strlen(buf));
}

static Str* mod_addext(Str* path, const char* ext)
{
    size_t len = path->len + strlen(ext);
    char* buf = vp_mem_alloc(len + 1);
    memcpy(buf, str_data(path), path->len);
    strcpy(buf + path->len, ext);
    return vp_str_new(buf, len);
}

static bool readable(const char* filename)
{
    FILE* file = fopen(filename, "r");
    if(file)
    {
        fclose(file);
        return true;
    }
    return false;
}

static const char* mod_execdir(char* buf, size_t buflen)
{
    char* sep;

#if defined(_WIN32)
    DWORD n = GetModuleFileNameA(NULL, buf, (DWORD)buflen);
    if(n == 0 || n >= (DWORD)buflen)
        return NULL;
    sep = strrchr(buf, '\\');
    {
        /* Also handle forward slashes in the path */
        char* fwd = strrchr(buf, '/');
        if(fwd > sep) sep = fwd;
    }
#elif defined(__APPLE__)
    char raw[PATH_MAX];
    uint32_t size = (uint32_t)sizeof(raw);
    if(_NSGetExecutablePath(raw, &size) != 0)
        return NULL;
    if(!realpath(raw, buf))   /* resolve symlinks and "../" segments */
        return NULL;
    sep = strrchr(buf, '/');
#elif defined(__linux__)
    ssize_t n = readlink("/proc/self/exe", buf, buflen - 1);
    if(n <= 0)
        return NULL;
    buf[n] = '\0';
    sep = strrchr(buf, '/');
#else
    /* Unsupported platform: caller falls back to cwd-only resolution */
    (void)buf; (void)buflen;
    return NULL;
#endif

#if !defined(__APPLE__) || defined(_WIN32) || 1
    if(sep)
        *sep = '\0';
    return buf;
#endif
}

Module* vp_mod_enter(Module* mod)
{
    Module* old = V->mod;
    V->mod = mod;
    return old;
}

void vp_mod_leave(Module* mod)
{
    V->mod = mod;
}

static Str* mod_resolve(SrcLoc loc, Str* relpath)
{
    /* Ensure .vp extension */
    Str* withext = relpath;
    if(!strstr(str_data(relpath), ".vp"))
        withext = mod_addext(relpath, ".vp");

    /* 1. Try as-is (absolute or cwd-relative) */
    if(readable(str_data(withext)))
    {
        Str* abs = mod_abspath(str_data(withext));
        if(abs) return abs;
    }

    /* 2. Search relative to compiler executable directory */
    char execbuf[4096];
    const char* execdir = mod_execdir(execbuf, sizeof(execbuf));
    /*printf("EXECDIR %s\n", execdir);*/
    if(execdir)
    {
        char trybuf[4096];
        int n = snprintf(trybuf, sizeof(trybuf), "%s/%s", execdir, str_data(withext));
        if(n > 0 && n < (int)sizeof(trybuf) && readable(trybuf))
        {
            Str* abs = mod_abspath(trybuf);
            if(abs) return abs;
        }
    }

    vp_err_error(loc, "cannot resolve module '%s'", str_data(relpath));
    return NULL; /* unreachable */
}

/* Get cached module or create new */
Module* vp_mod_get(SrcLoc loc, Str* name)
{
    Str* path = mod_resolve(loc, name);
    Module* mod = vp_tab_get(&V->modules, path);
    if(!mod)
    {
        mod = mod_new(path);
        Module* old = vp_mod_enter(mod);
        vec_t(Decl*) decls = vp_load_file(V, str_data(mod->path));
        mod->decls = decls;
        {
            vp_sema_decls(decls);
            vp_sema_imports(decls);
        }
        vp_mod_leave(old);
    }
    return mod;
}