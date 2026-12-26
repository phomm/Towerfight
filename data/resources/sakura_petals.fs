#ifdef GL_ES
  #ifdef GL_FRAGMENT_PRECISION_HIGH
    precision highp float;
  #else
    precision mediump float;
  #endif
#endif

uniform float time;

const float strength = 5.0;
const int maxPetals = 256;
const float fallDuration = 40.0; // Must match the X3D TimeSensor cycleInterval.
const float fallSpeedVariation = 0.25; // Maximum speed deviation from average.
const float windStrength = 0.03; // Horizontal sway as a fraction of screen width.
const float windFrequency = 0.1; // Sway cycles per second, rounded to loop smoothly.
const float petalColorVariation = 0.15; // Maximum green-channel variation.
const float petalBlur = 0.004; // Edge feather width as a fraction of screen height.
const float petalSize = 0.005; // Minimum petal radius as a fraction of screen height.
const float petalCullExtent = petalSize * 6.0 + petalBlur * 2.0;

float hash(float n)
{
  return fract(sin(n * 127.1) * 43758.5453);
}

void main(void)
{
  vec4 color = screenf_get_original_color();
  vec2 uv = screenf_01_position;
  float aspect = float(screen_width) / float(screen_height);
  float alpha = 0.0;
  vec3 colorSum = vec3(0.0);

  for (int i = 0; i < maxPetals; ++i)
  {
    if (float(i) >= strength * 10.0) break;
    float seed = float(i);
    float speedPhase = hash(seed + 23.0);
    float speedOffset = fallSpeedVariation *
                        sin((time + speedPhase) * 6.2831853) / 6.2831853;
    float phase = fract(time + speedOffset + seed * 0.137);
    float travel = phase * 1.24 - 0.12;
    vec2 scatter = (vec2(hash(seed + 2.0), hash(seed + 5.0)) - 0.5) * 2.0;
    float windCyclesPerFall = floor(windFrequency * fallDuration + 0.5);
    float windPhase = hash(seed + 31.0);
    float wind = sin((time * windCyclesPerFall + windPhase) * 6.2831853) *
                 windStrength;
    vec2 center = vec2(travel + scatter.x + wind, 0.8 - travel + scatter.y);
    float cullExtentX = petalCullExtent / aspect;
    if (center.x < -cullExtentX || center.x > 1.0 + cullExtentX ||
        center.y < -petalCullExtent || center.y > 1.0 + petalCullExtent)
      continue;

    vec2 delta = uv - center;
    delta.x *= aspect;
    float angle = hash(seed + 11.0) * 6.2831853;
    float c = cos(angle);
    float s = sin(angle);
    vec2 local = vec2(c * delta.x + s * delta.y,
                      -s * delta.x + c * delta.y);
    float size = petalSize * (1.0 + 2.0 * hash(seed + 17.0));
    vec2 normalizedLocal = local / vec2(size * 1.5, size * 0.8);
    float edgeDistance = (1.0 - length(normalizedLocal)) * size * 0.8;
    float petal = smoothstep(-petalBlur, petalBlur, edgeDistance) *
                  clamp(1.0 - 0.25 * normalizedLocal.x, 0.0, 1.0);
    float petalAlpha = 0.4 * petal;
    float colorShift = (hash(seed + 37.0) * 2.0 - 1.0) * petalColorVariation;
    vec3 petalColor = clamp(vec3(1.0, 0.63 + colorShift, 0.78 - colorShift * 0.5),
                            0.0, 1.0);
    alpha += petalAlpha;
    colorSum += petalColor * petalAlpha;
  }

  float colorWeight = alpha;
  alpha = min(alpha, 0.64);
  vec3 pink = colorSum / max(colorWeight, 0.0001);
  gl_FragColor = vec4(mix(color.rgb, pink, alpha), color.a);
}
