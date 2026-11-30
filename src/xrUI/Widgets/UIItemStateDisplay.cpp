#include "stdafx.h"
#include "UIItemStateDisplay.h"
#include "UIProgressBar.h"
#include "UIStatic.h"

CUIItemStateDisplay::CUIItemStateDisplay()
	: _mode(EDisplayMode::Bar),
	  _value(0.0f),
	  _progressBar(nullptr),
	  _showBackground(true),
	  _percentFormat(EPercentFormat::Percent),
	  _fractionMax(100),
	  _portionCurrent(0),
	  _portionMax(1),
	  _hasPortionData(false),
	  _percentBackground(nullptr),
	  _percentText(nullptr),
	  _useTextColor(false),
	  _useMiddleTextColor(false),
	  _useTextGradient(true)
{
	Enable(false);
	m_bUseGradient = true;
	_minTextColor.set(1.0f, 1.0f, 1.0f, 1.0f);
	_middleTextColor.set(1.0f, 1.0f, 1.0f, 1.0f);
	_maxTextColor.set(1.0f, 1.0f, 1.0f, 1.0f);
}

CUIItemStateDisplay::~CUIItemStateDisplay()
{
	_progressBar = nullptr;
	_percentBackground = nullptr;
	_percentText = nullptr;
	Indicator = nullptr;
}

void CUIItemStateDisplay::SetState(float state)
{
	_value = state;
	_hasPortionData = false;
	if (_mode != EDisplayMode::Bar)
	{
		clamp(_value, 0.0f, 1.0f);
	}

	if (_mode == EDisplayMode::Bar && _progressBar)
	{
		_progressBar->SetProgressPos(_value);
	}
	else if (_mode == EDisplayMode::Percent && _percentText)
	{
		updatePercentText();
	}
	else if (_mode == EDisplayMode::Indicator)
	{
		updateIndicator();
	}
}

void CUIItemStateDisplay::SetGradientPosition(float Position)
{
	PortionGradientPosition = Position;
	if (_progressBar)
	{
		_progressBar->SetGradientPosition(Position);
	}
}

void CUIItemStateDisplay::SetPortion(int current, int max)
{
	_portionCurrent = current;
	_portionMax = max;
	clamp(_portionCurrent, 0, _portionMax);
	clamp(_portionMax, 1, 255);
	_hasPortionData = true;

	if (_mode == EDisplayMode::Percent && _percentText)
	{
		updatePercentText();
	}
}

void CUIItemStateDisplay::ShowBackground(bool status)
{
	_showBackground = status;
	if (_mode == EDisplayMode::Bar && _progressBar)
	{
		_progressBar->ShowBackground(status);
	}
}

void CUIItemStateDisplay::updatePercentText()
{
	if (!_percentText)
	{
		return;
	}

	string32 buf;
	int displayVal = 0;
	switch (_percentFormat)
	{
		case EPercentFormat::Percent:
		{
			displayVal = (int)(_value * _fractionMax + 0.5f);
			clamp(displayVal, 0, _fractionMax);
			xr_sprintf(buf, "%d%%", displayVal);
			break;
		}
		case EPercentFormat::Number:
		{
			displayVal = (int)(_value * _fractionMax + 0.5f);
			clamp(displayVal, 0, _fractionMax);
			xr_sprintf(buf, "%d", displayVal);
			break;
		}
		case EPercentFormat::Fraction:
		{
			displayVal = (int)(_value * _fractionMax + 0.5f);
			clamp(displayVal, 0, _fractionMax);
			xr_sprintf(buf, "%d/%d", displayVal, _fractionMax);
			break;
		}
		case EPercentFormat::Portion:
		{
			if (!_hasPortionData || _portionMax <= 1)
			{
				displayVal = (int)(_value * _fractionMax + 0.5f);
				clamp(displayVal, 0, _fractionMax);
				xr_sprintf(buf, "%d%%", displayVal);
			}
			else
			{
				xr_sprintf(buf, "%d/%d", _portionCurrent, _portionMax);
			}
			break;
		}
		default:
		{
			displayVal = (int)(_value * _fractionMax + 0.5f);
			clamp(displayVal, 0, _fractionMax);
			xr_sprintf(buf, "%d%%", displayVal);
			break;
		}
	}
	_percentText->SetText(buf);

	if (_useTextColor)
	{
		Fcolor currentColor;
		const bool ShowsPortions = _hasPortionData && _percentFormat == EPercentFormat::Portion && _portionMax > 1;
		if (ShowsPortions && !UsePortionGradient)
		{
			currentColor.set(1.0f, 1.0f, 1.0f, 1.0f);
		}
		else
		{
			currentColor = evaluateStateColor(ShowsPortions ? PortionGradientPosition : _value);
		}

		CUILines* lines = _percentText->TextItemControl();
		if (lines)
		{
			lines->SetTextColor(currentColor.get());
		}
	}
}

Fcolor CUIItemStateDisplay::evaluateStateColor(float Position) const
{
	Fcolor Result = _maxTextColor;
	if (_useTextGradient)
	{
		if (_useMiddleTextColor)
		{
			Result.lerp(_minTextColor, _middleTextColor, _maxTextColor, Position);
		}
		else
		{
			Result.lerp(_minTextColor, _maxTextColor, Position);
		}
	}
	return Result;
}

void CUIItemStateDisplay::updateIndicator()
{
	if (!Indicator)
	{
		return;
	}

	float Position = PortionGradientPosition >= 0.0f ? PortionGradientPosition : _value;
	clamp(Position, 0.0f, 1.0f);

	IndicatorVisible = Position < IndicatorShowBelow;
	if (_useTextColor)
	{
		Indicator->SetTextureColor(evaluateStateColor(Position).get());
	}
}

void CUIItemStateDisplay::Draw()
{
	Frect rect;
	GetAbsoluteRect(rect);

	if (_mode == EDisplayMode::Bar && _progressBar)
	{
		_progressBar->ShowBackground(_showBackground);
		_progressBar->m_bUseGradient = m_bUseGradient;
		UI().PushScissor(rect);
		_progressBar->Draw();
		UI().PopScissor();
		return;
	}

	if (_mode == EDisplayMode::Percent)
	{
		if (_percentBackground)
		{
			UI().PushScissor(rect);
			_percentBackground->Draw();
			UI().PopScissor();
		}
		return;
	}

	if (_mode == EDisplayMode::Indicator && Indicator && IndicatorVisible)
	{
		UI().PushScissor(rect);
		Indicator->Draw();
		UI().PopScissor();
	}
}

void CUIItemStateDisplay::Update()
{
	inherited::Update();
	if (_mode == EDisplayMode::Bar && _progressBar)
	{
		_progressBar->Update();
	}
	else if (_mode == EDisplayMode::Indicator && Indicator)
	{
		Indicator->Update();
	}
}
