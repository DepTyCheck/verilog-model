-- Seed: 14923326215911378641,17697310114287463407

library ieee;
use ieee.std_logic_1164.all;

entity vwhu is
  port (vqq : in boolean_vector(0 to 1); xop : buffer std_logic_vector(1 downto 1); koyatk : inout integer_vector(1 to 1));
end vwhu;

architecture o of vwhu is
  
begin
  -- Single-driven assignments
  koyatk <= (others => 322);
  
  -- Multi-driven assignments
  xop <= "1";
  xop <= xop;
  xop <= (others => '-');
end o;

entity hixtjmerz is
  port (rkwnpijy : in integer; byswcs : inout integer; njjrnfb : in real; s : inout integer);
end hixtjmerz;

library ieee;
use ieee.std_logic_1164.all;

architecture iwghmz of hixtjmerz is
  signal m : integer_vector(1 to 1);
  signal gnkwexk : std_logic_vector(1 downto 1);
  signal uikkdijkl : boolean_vector(0 to 1);
begin
  ezfdn : entity work.vwhu
    port map (vqq => uikkdijkl, xop => gnkwexk, koyatk => m);
  
  -- Multi-driven assignments
  gnkwexk <= (others => '1');
  gnkwexk <= (others => 'Z');
  gnkwexk <= (others => '0');
  gnkwexk <= gnkwexk;
end iwghmz;



-- Seed after: 9972333619464728685,17697310114287463407
