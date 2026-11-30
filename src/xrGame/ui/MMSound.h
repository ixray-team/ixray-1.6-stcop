#pragma once

class CUIXml;

class CMMSound final
{
public:
					CMMSound	();
					~CMMSound	();
	void 			Init		(CUIXml& xml_doc, const char* path);
	void 			whell_Play	();
	void 			whell_Stop	();
	void 			whell_Click	();
	void 			whell_UpdateMoving(float frequency);

	void 			music_Play	();
	void 			music_Stop	();
	void 			music_Update();

	void 			all_Stop	();
protected:

	IC	bool		check_file			(const char* fname);

	ref_sound		m_music_l;
	ref_sound		m_music_r;
	ref_sound		m_music_stereo;

	ref_sound		m_whell;
	ref_sound		m_whell_click;
	bool			m_bRandom = false;
	u32 NextTrack = 0;
	xr_vector<xr_string>m_play_list;
};
