// Start of backends/ascend.h.

#include <acl/acl.h>
#include <pthread.h>

#define FUTHARK_ASCEND_FAILURE_ARGS 256

extern int futhark_ascend_copy_lmad(void* stream, int32_t elem_size, void* dst, int64_t doff, void* src, int64_t soff, int32_t rank, const int64_t* shape, const int64_t* dststrides, const int64_t* srcstrides);

// AscendCL runtime initialisation is process-wide, while devices,
// contexts, and streams belong to individual Futhark contexts.
static pthread_mutex_t ascend_runtime_mutex = PTHREAD_MUTEX_INITIALIZER;
static int ascend_runtime_users = 0;
static int ascend_runtime_owned = 0;

static const int bad = 1;

#define ASCEND_SUCCEED_FATAL(e) ascend_succeed_fatal(e, #e, __FILE__, __LINE__)
#define ASCEND_SUCCEED_NONFATAL(e) ascend_succeed_nonfatal(e, #e, __FILE__, __LINE__)
#define ASCEND_SUCCEED_OR_RETURN(e)             \
  {                                             \
    char *serror = ASCEND_SUCCEED_NONFATAL(e);  \
    if (serror) {                               \
      set_error(ctx, serror);                   \
      return bad;                               \
    }                                           \
  }

static inline void ascend_succeed_fatal(aclError res, const char *call,
                                        const char *file, int line) {
  if (res != ACL_SUCCESS) {
    const char *recent = aclGetRecentErrMsg();
    if (recent == NULL) {
      recent = "Unknown";
    }
    futhark_panic(-1, "%s:%d: AscendCL call\n  %s\nfailed with error code %d (%s)\n",
                  file, line, call, (int)res, recent);
  }
}

static char *ascend_succeed_nonfatal(aclError res, const char *call,
                                     const char *file, int line) {
  if (res != ACL_SUCCESS) {
    const char *recent = aclGetRecentErrMsg();
    if (recent == NULL) {
      recent = "Unknown";
    }
    return msgprintf("%s:%d: AscendCL call\n  %s\nfailed with error code %d (%s)\n",
                     file, line, call, (int)res, recent);
  }
  return NULL;
}

struct futhark_context_config {
  int in_use;
  int debugging;
  int profiling;
  int logging;
  char *cache_fname;
  struct tuning_param tuning_params[NUM_TUNING_PARAMS];
  // Uniform fields above.

  char *preferred_device;
  int preferred_device_num;
};

static void backend_context_config_setup(struct futhark_context_config *cfg) {
  cfg->preferred_device = strdup("");
  cfg->preferred_device_num = 0;
}

static void backend_context_config_teardown(struct futhark_context_config *cfg) {
  free(cfg->preferred_device);
}

int futhark_context_config_set_tuning_param(struct futhark_context_config *cfg,
                                            const char *param_name,
                                            size_t new_value) {
  for (int i = 0; i < NUM_TUNING_PARAMS; i++) {
    if (strcmp(param_name, cfg->tuning_params[i].name) == 0) {
      cfg->tuning_params[i].val = (int64_t)new_value;
      cfg->tuning_params[i].set = true;
      return 0;
    }
  }
  return 1;
}

void futhark_context_config_set_device(struct futhark_context_config *cfg, const char *s) {
  int x = 0;
  if (*s == '#') {
    s++;
    while (*s >= '0' && *s <= '9') {
      x = x * 10 + (*s++) - '0';
    }
    while (*s == ' ' || *s == '\t') {
      s++;
    }
  }
  free(cfg->preferred_device);
  cfg->preferred_device = strdup(s);
  cfg->preferred_device_num = x;
}

struct futhark_context {
  struct futhark_context_config *cfg;
  int detail_memory;
  int debugging;
  int profiling;
  int profiling_paused;
  int logging;
  lock_t lock;
  char *error;
  lock_t error_lock;
  lock_t mem_lock;
  lock_t log_lock;
  FILE *log;
  struct constants *constants;
  struct free_list free_list;
  struct event_list event_list;
  int64_t peak_mem_usage_default;
  int64_t cur_mem_usage_default;
  struct program *program;
  bool program_initialised;
  // Uniform fields above.

  int ascend_runtime_held;
  aclrtContext ascend_ctx;
  aclrtStream stream;
  void *failure_flag_dev;
  void *failure_args_dev;
  int32_t dev_id;
  size_t max_vector_cores;
  size_t max_ub_bytes;
  size_t max_thread_block_size;
  size_t max_grid_size;
  size_t max_tile_size;
  size_t max_threshold;
  size_t max_shared_memory;
  size_t max_bespoke;
  size_t max_registers;
  size_t max_cache;
  size_t lockstep_width;
  int64_t peak_mem_usage_device;
  int64_t cur_mem_usage_device;
};

static int ascend_acquire_runtime(struct futhark_context *ctx) {
  pthread_mutex_lock(&ascend_runtime_mutex);
  if (ascend_runtime_users == 0) {
    aclError err = aclInit(NULL);
    if (err != ACL_SUCCESS) {
      pthread_mutex_unlock(&ascend_runtime_mutex);
      set_error(ctx, msgprintf("aclInit failed with error code %d (%s).\n",
                               (int)err, aclGetRecentErrMsg() ? aclGetRecentErrMsg() : "Unknown"));
      return 1;
    }
    ascend_runtime_owned = 1;
  }
  ascend_runtime_users++;
  pthread_mutex_unlock(&ascend_runtime_mutex);
  ctx->ascend_runtime_held = 1;
  return 0;
}

static void ascend_release_runtime(struct futhark_context *ctx) {
  if (!ctx->ascend_runtime_held) {
    return;
  }
  ctx->ascend_runtime_held = 0;
  pthread_mutex_lock(&ascend_runtime_mutex);
  ascend_runtime_users--;
  if (ascend_runtime_users == 0 && ascend_runtime_owned) {
    (void)aclFinalize();
    ascend_runtime_owned = 0;
  }
  pthread_mutex_unlock(&ascend_runtime_mutex);
}

static aclError ascend_set_context(struct futhark_context *ctx) {
  if (ctx->ascend_ctx == NULL) {
    return ACL_ERROR_INVALID_PARAM;
  }
  return aclrtSetCurrentContext(ctx->ascend_ctx);
}

static int ascend_sync(struct futhark_context *ctx) {
  ASCEND_SUCCEED_OR_RETURN(ascend_set_context(ctx));
  if (ctx->stream != NULL) {
    ASCEND_SUCCEED_OR_RETURN(aclrtSynchronizeStream(ctx->stream));
  }
  return FUTHARK_SUCCESS;
}

static int ascend_failure_read(struct futhark_context *ctx,
                               int32_t *failure_idx, int64_t args[]) {
  *failure_idx = -1;
  if (ctx->failure_flag_dev == NULL) {
    return FUTHARK_SUCCESS;
  }
  ASCEND_SUCCEED_OR_RETURN(ascend_set_context(ctx));
  int32_t idx = -1;
  ASCEND_SUCCEED_OR_RETURN(
      aclrtMemcpy(&idx, sizeof(idx), ctx->failure_flag_dev, sizeof(idx),
                  ACL_MEMCPY_DEVICE_TO_HOST));
  if (idx >= 0) {
    ASCEND_SUCCEED_OR_RETURN(
        aclrtMemcpy(args,
                    sizeof(int64_t) * FUTHARK_ASCEND_FAILURE_ARGS,
                    ctx->failure_args_dev,
                    sizeof(int64_t) * FUTHARK_ASCEND_FAILURE_ARGS,
                    ACL_MEMCPY_DEVICE_TO_HOST));
    int32_t none = -1;
    ASCEND_SUCCEED_OR_RETURN(
        aclrtMemcpy(ctx->failure_flag_dev, sizeof(none), &none, sizeof(none),
                    ACL_MEMCPY_HOST_TO_DEVICE));
  }
  *failure_idx = idx;
  return FUTHARK_SUCCESS;
}

int futhark_context_sync(struct futhark_context *ctx) {
  if (ascend_sync(ctx) != FUTHARK_SUCCESS) {
    return 1;
  }
  return 0;
}

static int ascend_alloc(struct futhark_context *ctx, FILE *log,
                        size_t size, const char *tag,
                        void **mem_out, size_t *size_out) {
  (void)log;
  (void)tag;
  if (size == 0) {
    *mem_out = NULL;
    *size_out = 0;
    return FUTHARK_SUCCESS;
  }
  aclError e = ascend_set_context(ctx);
  if (e != ACL_SUCCESS) {
    set_error(ctx, msgprintf("ascend_alloc: %s\n",
                             aclGetRecentErrMsg() ? aclGetRecentErrMsg() : "AscendCL error"));
    return FUTHARK_OUT_OF_MEMORY;
  }
  void *p = NULL;
  e = aclrtMalloc(&p, size, ACL_MEM_MALLOC_HUGE_FIRST);
  if (e != ACL_SUCCESS) {
    set_error(ctx, msgprintf("Failed to allocate %lld bytes of device memory (%s).\n",
                             (long long)size,
                             aclGetRecentErrMsg() ? aclGetRecentErrMsg() : "AscendCL error"));
    return FUTHARK_OUT_OF_MEMORY;
  }
  *mem_out = p;
  *size_out = size;
  return FUTHARK_SUCCESS;
}

static void ascend_free(struct futhark_context *ctx, void *mem,
                        size_t size, const char *tag) {
  (void)size;
  (void)tag;
  if (mem == NULL) {
    return;
  }
  if (ascend_set_context(ctx) == ACL_SUCCESS) {
    (void)ascend_sync(ctx);
    (void)aclrtFree(mem);
  }
}

static int ascend_memcpy_d2d(struct futhark_context *ctx,
                             const char *provenance,
                             void *dst, int64_t dst_off,
                             void *src, int64_t src_off,
                             int64_t nbytes) {
  (void)provenance;
  if (nbytes <= 0) {
    return FUTHARK_SUCCESS;
  }
  ASCEND_SUCCEED_OR_RETURN(ascend_set_context(ctx));
  ASCEND_SUCCEED_OR_RETURN(
      aclrtMemcpyAsync((unsigned char *)dst + dst_off, (size_t)nbytes,
                       (const unsigned char *)src + src_off, (size_t)nbytes,
                       ACL_MEMCPY_DEVICE_TO_DEVICE, ctx->stream));
  return FUTHARK_SUCCESS;
}

static int ascend_memcpy_h2d(struct futhark_context *ctx,
                             const char *provenance,
                             void *dst, int64_t dst_off,
                             const unsigned char *src, int64_t src_off,
                             int64_t nbytes) {
  (void)provenance;
  if (nbytes <= 0) {
    return FUTHARK_SUCCESS;
  }
  ASCEND_SUCCEED_OR_RETURN(ascend_set_context(ctx));
  ASCEND_SUCCEED_OR_RETURN(
      aclrtMemcpyAsync((unsigned char *)dst + dst_off, (size_t)nbytes,
                       src + src_off, (size_t)nbytes,
                       ACL_MEMCPY_HOST_TO_DEVICE, ctx->stream));
  ASCEND_SUCCEED_OR_RETURN(aclrtSynchronizeStream(ctx->stream));
  return FUTHARK_SUCCESS;
}

static int ascend_memcpy_d2h(struct futhark_context *ctx,
                             const char *provenance,
                             unsigned char *dst, int64_t dst_off,
                             void *src, int64_t src_off,
                             int64_t nbytes) {
  (void)provenance;
  if (nbytes <= 0) {
    return FUTHARK_SUCCESS;
  }
  ASCEND_SUCCEED_OR_RETURN(ascend_set_context(ctx));
  ASCEND_SUCCEED_OR_RETURN(
      aclrtMemcpyAsync(dst + dst_off, (size_t)nbytes,
                       (const unsigned char *)src + src_off, (size_t)nbytes,
                       ACL_MEMCPY_DEVICE_TO_HOST, ctx->stream));
  ASCEND_SUCCEED_OR_RETURN(aclrtSynchronizeStream(ctx->stream));
  return FUTHARK_SUCCESS;
}

static int ascend_copy_lmad_host(struct futhark_context *ctx,
                                 int to_device,
                                 int32_t elem_size,
                                 void *host, int64_t hoff,
                                 void *dev, int64_t doff,
                                 int32_t rank,
                                 const int64_t *shape,
                                 const int64_t *devstrides,
                                 const int64_t *hoststrides) {
  if (rank <= 0 || elem_size <= 0) {
    return FUTHARK_SUCCESS;
  }
  int64_t total = 1;
  for (int32_t i = 0; i < rank; i++) {
    total *= shape[i];
  }
  if (total <= 0) {
    return FUTHARK_SUCCESS;
  }
  ASCEND_SUCCEED_OR_RETURN(ascend_set_context(ctx));
  for (int64_t idx = 0; idx < total; idx++) {
    int64_t rem = idx;
    int64_t hi = hoff;
    int64_t di = doff;
    for (int32_t k = rank - 1; k >= 0; k--) {
      int64_t c = rem % shape[k];
      rem /= shape[k];
      hi += c * hoststrides[k];
      di += c * devstrides[k];
    }
    if (to_device) {
      ASCEND_SUCCEED_OR_RETURN(
          aclrtMemcpyAsync((unsigned char *)dev + di * elem_size,
                           (size_t)elem_size,
                           (const unsigned char *)host + hi * elem_size,
                           (size_t)elem_size, ACL_MEMCPY_HOST_TO_DEVICE,
                           ctx->stream));
    } else {
      ASCEND_SUCCEED_OR_RETURN(
          aclrtMemcpyAsync((unsigned char *)host + hi * elem_size,
                           (size_t)elem_size,
                           (const unsigned char *)dev + di * elem_size,
                           (size_t)elem_size, ACL_MEMCPY_DEVICE_TO_HOST,
                           ctx->stream));
    }
  }
  ASCEND_SUCCEED_OR_RETURN(aclrtSynchronizeStream(ctx->stream));
  return FUTHARK_SUCCESS;
}

static int ascend_scalar_to_device(struct futhark_context *ctx,
                                   const char *provenance,
                                   void *dst, size_t offset,
                                   size_t size, void *src) {
  return ascend_memcpy_h2d(ctx, provenance, dst, (int64_t)offset,
                           (const unsigned char *)src, 0, (int64_t)size);
}

static int ascend_scalar_from_device(struct futhark_context *ctx,
                                     const char *provenance,
                                     void *dst, void *src,
                                     size_t offset, size_t size) {
  return ascend_memcpy_d2h(ctx, provenance, (unsigned char *)dst, 0,
                           src, (int64_t)offset, (int64_t)size);
}

static int ascend_device_setup(struct futhark_context *ctx) {
  struct futhark_context_config *cfg = ctx->cfg;
  uint32_t count = 0;
  ASCEND_SUCCEED_FATAL(aclrtGetDeviceCount(&count));
  if (count == 0) {
    set_error(ctx, strdup("No Ascend devices found.\n"));
    return 1;
  }

  const char *soc = aclrtGetSocName();
  if (soc == NULL) {
    soc = "unknown";
  }
  if (strstr(soc, "Ascend910") == NULL) {
    set_error(ctx, msgprintf("Unsupported Ascend SoC '%s'; this backend targets Atlas A2/A3 (dav-2201).\n", soc));
    return 1;
  }
  if (cfg->preferred_device[0] != '\0' && strstr(soc, cfg->preferred_device) == NULL) {
    set_error(ctx, msgprintf("No Ascend device matching '%s' (found SoC '%s').\n",
                             cfg->preferred_device, soc));
    return 1;
  }
  if (cfg->preferred_device_num < 0 || (uint32_t)cfg->preferred_device_num >= count) {
    set_error(ctx, msgprintf("Requested Ascend device #%d, but only %u device(s) are available.\n",
                             cfg->preferred_device_num, count));
    return 1;
  }
  ctx->dev_id = cfg->preferred_device_num;
  ASCEND_SUCCEED_FATAL(aclrtSetDevice(ctx->dev_id));

  int64_t arch = 0;
  aclError ae = aclrtGetDeviceInfo((uint32_t)ctx->dev_id,
                                   ACL_DEV_ATTR_NPU_ARCH, &arch);
  if (ae == ACL_SUCCESS && arch != 2201) {
    set_error(ctx, msgprintf("Unsupported Ascend NPU architecture %lld on device %d (%s); this backend targets dav-2201 (Atlas A2/A3).\n",
                             (long long)arch, (int)ctx->dev_id, soc));
    return 1;
  }

  int64_t cores = 0, ub = 0;
  aclError e = aclrtGetDeviceInfo((uint32_t)ctx->dev_id,
                                  ACL_DEV_ATTR_VECTOR_CORE_NUM, &cores);
  if (e != ACL_SUCCESS || cores <= 0) {
    set_error(ctx, msgprintf("Could not query Vector core count for device %d (%s).\n",
                             (int)ctx->dev_id,
                             aclGetRecentErrMsg() ? aclGetRecentErrMsg() : "AscendCL error"));
    return 1;
  }
  e = aclrtGetDeviceInfo((uint32_t)ctx->dev_id,
                         ACL_DEV_ATTR_UBUF_PER_VECTOR_CORE, &ub);
  if (e != ACL_SUCCESS || ub <= 4096) {
    // Some virtualised devices report zero for this attribute even
    // though A2/A3 provides 192 KiB per Vector core.
    ub = 192 * 1024;
  }
  ub -= 4096;

  ctx->max_vector_cores = (size_t)cores;
  ctx->max_ub_bytes = (size_t)ub;
  ctx->max_thread_block_size = 1;
  ctx->max_grid_size = (size_t)cores;
  ctx->max_tile_size = 1;
  ctx->max_threshold = 1U << 31;
  ctx->max_bespoke = 0;
  ctx->max_registers = 1U << 16;
  ctx->max_cache = 0;
  ctx->max_shared_memory = (size_t)ub;
  ctx->lockstep_width = 1;
  ctx->peak_mem_usage_device = 0;
  ctx->cur_mem_usage_device = 0;

  if (cfg->logging) {
    fprintf(ctx->log, "Using Ascend device #%d (%s), %lld Vector cores, %lld bytes UB.\n",
            (int)ctx->dev_id, soc, (long long)cores, (long long)ub);
  }

  aclError ce = aclrtCreateContext(&ctx->ascend_ctx, ctx->dev_id);
  if (ce != ACL_SUCCESS) {
    set_error(ctx, msgprintf("aclrtCreateContext failed with error code %d (%s).\n",
                             (int)ce,
                             aclGetRecentErrMsg() ? aclGetRecentErrMsg() : "AscendCL error"));
    return 1;
  }
  ASCEND_SUCCEED_FATAL(ascend_set_context(ctx));
  aclError se = aclrtCreateStream(&ctx->stream);
  if (se != ACL_SUCCESS) {
    set_error(ctx, msgprintf("aclrtCreateStream failed with error code %d (%s).\n",
                             (int)se,
                             aclGetRecentErrMsg() ? aclGetRecentErrMsg() : "AscendCL error"));
    return 1;
  }

  aclError fe = aclrtMalloc(&ctx->failure_flag_dev, sizeof(int32_t),
                            ACL_MEM_MALLOC_HUGE_FIRST);
  if (fe != ACL_SUCCESS) {
    set_error(ctx, strdup("Failed to allocate Ascend failure flag buffer.\n"));
    return 1;
  }
  fe = aclrtMalloc(&ctx->failure_args_dev,
                   sizeof(int64_t) * FUTHARK_ASCEND_FAILURE_ARGS,
                   ACL_MEM_MALLOC_HUGE_FIRST);
  if (fe != ACL_SUCCESS) {
    set_error(ctx, strdup("Failed to allocate Ascend failure arguments buffer.\n"));
    return 1;
  }
  int32_t no_failure = -1;
  fe = aclrtMemcpy(ctx->failure_flag_dev, sizeof(no_failure), &no_failure,
                   sizeof(no_failure), ACL_MEMCPY_HOST_TO_DEVICE);
  if (fe != ACL_SUCCESS) {
    set_error(ctx, strdup("Failed to initialise Ascend failure flag buffer.\n"));
    return 1;
  }

  for (int i = 0; i < NUM_TUNING_PARAMS; i++) {
    const char *size_class = cfg->tuning_params[i].class;
    int64_t *size_value = &cfg->tuning_params[i].val;
    int64_t max_value = 0, default_value = 0;
    if (strcmp(size_class, "thread_block_size") == 0) {
      max_value = 1;
      default_value = 1;
    } else if (strcmp(size_class, "grid_size") == 0) {
      max_value = (int64_t)ctx->max_grid_size;
      default_value = (int64_t)ctx->max_grid_size;
    } else if (strcmp(size_class, "shared_memory") == 0) {
      max_value = (int64_t)ctx->max_shared_memory;
      default_value = (int64_t)ctx->max_shared_memory;
    } else if (strcmp(size_class, "tile_size") == 0) {
      max_value = 1;
      default_value = 1;
    } else if (strcmp(size_class, "reg_tile_size") == 0) {
      max_value = 0;
      default_value = 0;
    } else if (strcmp(size_class, "threshold") == 0) {
      max_value = 0;
      default_value = 0;
    }
    if (!cfg->tuning_params[i].set || *size_value == 0) {
      *size_value = default_value;
    }
    if (max_value > 0 && *size_value > max_value) {
      *size_value = max_value;
    }
    if (strcmp(size_class, "thread_block_size") == 0) {
      *size_value = 1;
    }
  }
  return 0;
}

int backend_context_setup(struct futhark_context *ctx) {
  ctx->ascend_runtime_held = 0;
  ctx->ascend_ctx = NULL;
  ctx->stream = NULL;
  ctx->failure_flag_dev = NULL;
  ctx->failure_args_dev = NULL;
  ctx->dev_id = 0;

  if (ascend_acquire_runtime(ctx) != 0) {
    return 1;
  }
  if (ascend_device_setup(ctx) != 0) {
    return 1;
  }
  return 0;
}

void backend_context_teardown(struct futhark_context *ctx) {
  if (ctx->stream != NULL) {
    if (ascend_set_context(ctx) == ACL_SUCCESS) {
      (void)aclrtSynchronizeStream(ctx->stream);
    }
  }
  if (ctx->failure_flag_dev != NULL) {
    if (ascend_set_context(ctx) == ACL_SUCCESS) {
      (void)aclrtFree(ctx->failure_flag_dev);
    }
    ctx->failure_flag_dev = NULL;
  }
  if (ctx->failure_args_dev != NULL) {
    if (ascend_set_context(ctx) == ACL_SUCCESS) {
      (void)aclrtFree(ctx->failure_args_dev);
    }
    ctx->failure_args_dev = NULL;
  }
  if (ctx->stream != NULL) {
    if (ascend_set_context(ctx) == ACL_SUCCESS) {
      (void)aclrtDestroyStream(ctx->stream);
    }
    ctx->stream = NULL;
  }
  if (ctx->ascend_ctx != NULL) {
    (void)aclrtSetCurrentContext(ctx->ascend_ctx);
    (void)aclrtDestroyContext(ctx->ascend_ctx);
    ctx->ascend_ctx = NULL;
  }
  ascend_release_runtime(ctx);
}
