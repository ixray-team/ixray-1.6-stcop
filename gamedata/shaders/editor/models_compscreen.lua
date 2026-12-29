function normal(shader, t_base, t_second, t_detail)
    shader:begin("model_screen", "model_compscreen")
        :fog(true)
        :zb(true, true)
    shader:sampler("s_base"):texture(t_base)
    shader:sampler("s_lmap"):texture("ui\\ui_mono_noise")
end
