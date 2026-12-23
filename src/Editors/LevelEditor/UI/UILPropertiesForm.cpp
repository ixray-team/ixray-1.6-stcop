#include "stdafx.h"

UILPropertiesForm::UILPropertiesForm()
{
}

UILPropertiesForm::~UILPropertiesForm()
{
}

void UILPropertiesForm::Draw()
{
	if (bOpen)
	{
		if (ImGui::Begin("Properties", &bOpen))
		{
			if (XRay::ImGui::BeginDarkChild("WorldPropertiesBorder"))
			{
				LTools->GetProperties()->Draw();
				XRay::ImGui::EndDarkChild();
			}
		}
		ImGui::End();
	}
}
