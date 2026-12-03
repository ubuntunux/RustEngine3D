const int OCEAN_QUALITY_LOW = 0;
const int OCEAN_QUALITY_MEDIUM = 1;
const int OCEAN_QUALITY_HIGH = 2;
const int OCEAN_QUALITY_ULTRA = 3;

const uint OCEAN_SPEC_QUALITY_SHIFT = 28u;
const uint OCEAN_SPEC_QUALITY_MASK = 3u;
const uint OCEAN_SPEC_HAS_RIPPLES_BIT = 1u << 30u;

layout( push_constant ) uniform PushConstant_FFT_Ocean
{
    vec4 _grid_sizes;
    vec4 _inverse_grid_sizes;
    vec4 _simulation_size;
    vec2 _cell_size;
    float _simulation_wind;
    float _simulation_amplitude;
    float _t;
    int _fft_size;
    float _pass;
    float _n_slope_variance;
    float _slope_variance_delta;
    float _c;
    int _ocean_quality;
    int _reserved1;
    vec2 _inv_viewport_size;
} pushConstant;
