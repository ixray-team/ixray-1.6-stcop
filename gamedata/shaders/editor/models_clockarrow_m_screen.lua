function normal(shader, t_base, t_second, t_detail)
    shader:begin("model_screen", "model_clockarrow_m")
        :fog(true)
        :zb(true, false)
        :blend(true, blend.srcalpha, blend.invsrcalpha)
        :sorting(2, true)
    shader:sampler("s_base"):texture(t_base)
    shader:sampler("s_lmap"):texture("ui\\ui_mono_noise")
end
