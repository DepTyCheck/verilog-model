-- Seed: 2459744401562960604,2259663154338362583

library ieee;
use ieee.std_logic_1164.all;

entity pyvzpgtmz is
  port (dbaklcqz : inout std_logic_vector(4 to 2); u : in time);
end pyvzpgtmz;

architecture je of pyvzpgtmz is
  
begin
  -- Multi-driven assignments
  dbaklcqz <= (others => '0');
  dbaklcqz <= dbaklcqz;
  dbaklcqz <= "";
end je;

entity lfvinocu is
  port (lblf : inout integer_vector(4 downto 3));
end lfvinocu;

library ieee;
use ieee.std_logic_1164.all;

architecture p of lfvinocu is
  signal h : time;
  signal mvo : std_logic_vector(4 to 2);
begin
  agr : entity work.pyvzpgtmz
    port map (dbaklcqz => mvo, u => h);
  
  -- Single-driven assignments
  lblf <= (1, 1_2_2_1);
  h <= h;
  
  -- Multi-driven assignments
  mvo <= mvo;
  mvo <= (others => '0');
  mvo <= mvo;
  mvo <= "";
end p;



-- Seed after: 10767658602649527400,2259663154338362583
