struct Material {
  float roughness;
  float metallic;
};

ConstantBuffer<Material> gMaterial : register(b0, space0);
TextureBuffer<Material> gTextureBuffer : register(t0, space0);
Texture2D<float4> gTexture : register(t1, space0);
SamplerState gSampler : register(s0, space0);

float4 PSMain() : SV_TARGET {
  float x = gMaterial.roughness;
  float y = gTextureBuffer.metallic;
  return gTexture.Sample(gSampler, float2(x, y));
}
