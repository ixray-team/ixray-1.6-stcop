#include "stdafx.h"


#include "EThumbnail.h"
//#include "ImageManager.h"


//------------------------------------------------------------------------------
#define THM_GROUP_VERSION				0x0001
//------------------------------------------------------------------------------
#define THM_CHUNK_GROUPPARAM			0x0001
//------------------------------------------------------------------------------
EGroupThumbnail::EGroupThumbnail(const char* src_name, bool bLoad):EImageThumbnail(src_name,ETObject)
{
    if (bLoad) 	Load();
}
//------------------------------------------------------------------------------

EGroupThumbnail::~EGroupThumbnail()
{
	m_Pixels.clear();
}
//------------------------------------------------------------------------------

void EGroupThumbnail::CreateFromData(u32* p, u32 w, u32 h, const SStringVec& lst)
{
	EImageThumbnail::CreatePixels(p, w, h);
    objects			= lst;
}
//------------------------------------------------------------------------------

bool EGroupThumbnail::IsGroupFile(IReader& Reader)
{
	// Legacy group thumbnails share the object type tag.
	return Reader.find_chunk(THM_CHUNK_VERSION) == sizeof(u16) && Reader.r_u16() == THM_GROUP_VERSION
		&& Reader.find_chunk(THM_CHUNK_GROUPPARAM) >= sizeof(u32);
}

bool EGroupThumbnail::Load(const char* src_name, const char* path)
{
	string_path fn;
    strcpy(fn,EFS.ChangeFileExt(src_name?src_name:m_Name.c_str(),".thm").c_str());

    if (path && xr_strlen(path))
        FS.update_path(fn, path, fn);
    else if (path == nullptr)
        FS.update_path(fn, _groups_, fn);

    if (!FS.TryLoad(fn))
        return false;

	auto Reader = FS.rg_open(fn);
	if (!Reader || !IsGroupFile(*Reader) || Reader->find_chunk(THM_CHUNK_TYPE) != sizeof(u32))
	{
		return false;
	}

	const auto Type = static_cast<THMType>(Reader->r_u32());
	if (Type != ETObject && Type != ETGroup)
	{
		return false;
	}

	CReaderGuarded Pixels(Reader->open_chunk(THM_CHUNK_DATA));
	CReaderGuarded Group(Reader->open_chunk(THM_CHUNK_GROUPPARAM));
	if (!Pixels || Pixels->length() != THUMB_SIZE * sizeof(u32) || !Group || Group->length() < sizeof(u32))
	{
		return false;
	}

	const u32 Count = Group->r_u32();
	if (Count > Group->elapsed())
	{
		return false;
	}

	m_Type = Type;
	m_Pixels.resize(THUMB_SIZE);
	Pixels->r(m_Pixels.data(), THUMB_SIZE * sizeof(u32));
	objects.resize(Count);
	for (auto& Object : objects)
	{
		if (!memchr(Group->pointer(), 0, Group->elapsed()))
		{
			return false;
		}
		Group->r_stringZ(Object);
	}
	m_Age = FS.get_file_age(fn);

	return true;
}
//------------------------------------------------------------------------------

void EGroupThumbnail::Save(int age, const char* path)
{
	if (!Valid()) 	return;

    CMemoryWriter F;
	F.open_chunk	(THM_CHUNK_VERSION);
	F.w_u16			(THM_GROUP_VERSION);
	F.close_chunk	();

	F.w_chunk		(THM_CHUNK_DATA | CFS_CompressMark,m_Pixels.data(),m_Pixels.size()*sizeof(u32));

    F.open_chunk	(THM_CHUNK_TYPE);
    F.w_u32			(m_Type);
	F.close_chunk	();

    F.open_chunk	(THM_CHUNK_GROUPPARAM);
    F.w_u32			(objects.size());
    for (SStringVecIt it=objects.begin(); it!=objects.end(); it++)
    	F.w_stringZ	(*it);
    F.close_chunk	();

	string_path fn;
    if (path && xr_strlen(path))
        FS.update_path(fn, path, m_Name.c_str());
    else if (path == nullptr)
        FS.update_path(fn, _groups_, m_Name.c_str());
    else
        xr_strcpy(fn, m_Name.c_str());


    if (F.save_to(fn))
    {
	    FS.set_file_age	(fn,age?age:m_Age);
    }else{
        Log			("!Can't save thumbnail:",fn);
    }
}
//------------------------------------------------------------------------------

void EGroupThumbnail::FillProp(PropItemVec& items)
{
    PHelper().CreateCaption	(items, "Objects\\Count", std::to_string(objects.size()).c_str());
    for (SStringVecIt it = objects.begin(); it != objects.end(); it++)
    {
        string256 Buffer;
        sprintf(Buffer, "Objects\\#%d", int(it - objects.begin()));
        PHelper().CreateCaption(items, Buffer, it->c_str());
    }
}
//------------------------------------------------------------------------------

void EGroupThumbnail::FillInfo(PropItemVec& items)
{
	FillProp		(items);
}
//------------------------------------------------------------------------------
