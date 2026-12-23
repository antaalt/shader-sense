#include "macro-partial-struct.hlsli"
#define ST SHADER_STRUCT
#define ALIGNED_STRUCT struct alignas(16)
#define NOT_STRUCT structure

SHADER_STRUCT Foo
{
	uint x;
	float4 y[4];
	uint getX(uint offset) { uint local = offset; return local; }
};

namespace Test {
  ST Short { float a; };
}

ALIGNED_STRUCT Aligned { float b; };

NOT_STRUCT Ignored { float c; };

float3 Shade()
{
	Foo fo;
	fo.x = 4;
	fo.y[0] = 5;
	fo.getX(0);
	Aligned al;
	al.b = 1;
	return 0.xxx;
}
