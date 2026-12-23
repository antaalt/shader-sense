#pragma once

#ifdef __cplusplus
#define SHADER_STRUCT struct alignas(16)
#define SHADER_CONST static constexpr
#else
#define SHADER_STRUCT struct
#define SHADER_CONST static const
#endif
