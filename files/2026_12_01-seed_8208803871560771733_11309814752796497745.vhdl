-- Seed: 8208803871560771733,11309814752796497745

entity y is
  port (bbzr : in severity_level; nmyfdlzre : inout time; yckj : in integer);
end y;

architecture hoclgk of y is
  
begin
  -- Single-driven assignments
  nmyfdlzre <= 16#2C6E.4# ms;
end hoclgk;

entity f is
  port (ddmq : inout string(4 downto 4));
end f;

architecture tmcjpjjo of f is
  
begin
  -- Single-driven assignments
  ddmq <= "p";
end tmcjpjjo;

library ieee;
use ieee.std_logic_1164.all;

entity jl is
  port (lawxpiz : buffer std_logic; vflvae : buffer time; mwdpcv : buffer string(5 downto 4));
end jl;

architecture eumyaffqel of jl is
  signal fdpx : integer;
  signal jul : time;
  signal he : severity_level;
  signal w : string(4 downto 4);
begin
  fgahgbpaw : entity work.f
    port map (ddmq => w);
  fwpaab : entity work.y
    port map (bbzr => he, nmyfdlzre => jul, yckj => fdpx);
  
  -- Single-driven assignments
  mwdpcv <= "ik";
  fdpx <= 343;
  he <= he;
  vflvae <= 2#0# ns;
  
  -- Multi-driven assignments
  lawxpiz <= '-';
  lawxpiz <= lawxpiz;
end eumyaffqel;



-- Seed after: 18073027418054668915,11309814752796497745
