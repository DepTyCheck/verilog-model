-- Seed: 6370835082435450178,5146137579538277371

library ieee;
use ieee.std_logic_1164.all;

entity mks is
  port (vgdtkn : in std_logic_vector(3 downto 2); deshnlhz : buffer bit_vector(3 downto 1));
end mks;

architecture qofsint of mks is
  
begin
  -- Single-driven assignments
  deshnlhz <= deshnlhz;
end qofsint;

entity dqc is
  port (ecebvlhrt : in real; zyjg : inout integer; uzlhdp : out real);
end dqc;

library ieee;
use ieee.std_logic_1164.all;

architecture nlceud of dqc is
  signal vghpoivytg : bit_vector(3 downto 1);
  signal lbfvf : std_logic_vector(3 downto 2);
  signal wqe : bit_vector(3 downto 1);
  signal tfhp : std_logic_vector(3 downto 2);
  signal frcpmwsko : bit_vector(3 downto 1);
  signal smfjo : std_logic_vector(3 downto 2);
begin
  pook : entity work.mks
    port map (vgdtkn => smfjo, deshnlhz => frcpmwsko);
  cvlctajwhy : entity work.mks
    port map (vgdtkn => tfhp, deshnlhz => wqe);
  gyugrtmj : entity work.mks
    port map (vgdtkn => lbfvf, deshnlhz => vghpoivytg);
  
  -- Single-driven assignments
  uzlhdp <= 2#1101.0#;
  zyjg <= zyjg;
end nlceud;



-- Seed after: 15902632047256509294,5146137579538277371
