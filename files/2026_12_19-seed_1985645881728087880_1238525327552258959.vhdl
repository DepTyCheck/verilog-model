-- Seed: 1985645881728087880,1238525327552258959

library ieee;
use ieee.std_logic_1164.all;

entity pr is
  port (uxkqx : out std_logic; wc : inout time);
end pr;

architecture wzs of pr is
  
begin
  -- Single-driven assignments
  wc <= wc;
  
  -- Multi-driven assignments
  uxkqx <= 'L';
  uxkqx <= uxkqx;
  uxkqx <= 'L';
end wzs;



-- Seed after: 11412896034272242555,1238525327552258959
