#include "StdAfx.h"
#include "Vehicles/Car/Car.h"

bool rs_car_unlimitedfuel = false;

void CCar::LoadFuelDefinitions(const char* section)
{
	m_fuel_tank = pSettings->read_if_exists<float>(section, "fuel_tank", 10.f);
	RefuelItem = pSettings->read_if_exists<str_c>(section, "refuel_item", "");
	RefuelAmount = pSettings->read_if_exists<float>(section, "refuel_amount", -1.f);
	m_fuel_consumption = pSettings->read_if_exists<float>(section, "fuel_consumption", 0.0005f);
	m_fuel_speed_factor = pSettings->read_if_exists<float>(section, "fuel_speed_factor", 2.f);
	m_fuel_speed_optimal = pSettings->read_if_exists<float>(section, "fuel_speed_optimal", 50.f);
	clamp(m_fuel_speed_optimal, 1.f, m_fuel_speed_optimal);
	m_fuel_rpm_factor = pSettings->read_if_exists<float>(section, "fuel_rpm_factor", 1.f);
	m_fuel_gas_factor = pSettings->read_if_exists<float>(section, "fuel_gas_factor", 1.f);
}

void CCar::UpdateFuel(float time_delta)
{
	if(!b_engine_on || rs_car_unlimitedfuel) return;
	float rpm = 1.f + (m_fuel_rpm_factor * m_engine_rpm_scale);
	float speed = 1.f + powf((GetSpeedKmH() / m_fuel_speed_optimal), m_fuel_speed_factor);
	float gas = 1.f;
	if (e_state_drive == drive)
		gas = 1.f + 1.f * m_fuel_gas_factor;
	if (m_nitro_engage)
		gas *= m_nitro_fuel_factor;
	m_fuel_consumption_current = 50.f * m_fuel_consumption * gas * speed * rpm;

	m_fuel -= time_delta * m_fuel_consumption_current;

	if(m_fuel<EPS) StopEngine();
}

float CCar::AddFuel(float ammount)
{
	float free_space=m_fuel_tank-m_fuel;
	if(ammount < free_space)
	{
		m_fuel+=ammount;
		return ammount;
	}
	else
	{
		m_fuel=m_fuel_tank;
		return free_space;
	}
}

void CCar::Refuel()
{
	m_fuel = m_fuel_tank;
}
