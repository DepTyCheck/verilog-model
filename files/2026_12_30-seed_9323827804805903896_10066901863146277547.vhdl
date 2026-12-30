-- Seed: 9323827804805903896,10066901863146277547

library ieee;
use ieee.std_logic_1164.all;

entity iihdcwx is
  port (tawpcheno : out std_logic_vector(1 downto 3); foayx : buffer integer);
end iihdcwx;

architecture nhbp of iihdcwx is
  
begin
  -- Single-driven assignments
  foayx <= 8#7_0_5_2#;
  
  -- Multi-driven assignments
  tawpcheno <= tawpcheno;
end nhbp;

entity q is
  port (yzgjzyh : linkage time);
end q;

architecture mx of q is
  
begin
  
end mx;

entity ijjc is
  port (gpvoqigk : inout real);
end ijjc;

library ieee;
use ieee.std_logic_1164.all;

architecture bncr of ijjc is
  signal hbspuylzwf : integer;
  signal uwd : std_logic_vector(1 downto 3);
  signal xiiz : time;
  signal sbjf : integer;
  signal sjavpwtn : integer;
  signal loiywpxa : std_logic_vector(1 downto 3);
begin
  jfxykqe : entity work.iihdcwx
    port map (tawpcheno => loiywpxa, foayx => sjavpwtn);
  hw : entity work.iihdcwx
    port map (tawpcheno => loiywpxa, foayx => sbjf);
  ge : entity work.q
    port map (yzgjzyh => xiiz);
  mylfd : entity work.iihdcwx
    port map (tawpcheno => uwd, foayx => hbspuylzwf);
  
  -- Single-driven assignments
  gpvoqigk <= gpvoqigk;
  
  -- Multi-driven assignments
  loiywpxa <= loiywpxa;
  loiywpxa <= (others => '0');
end bncr;



-- Seed after: 12504944148276247470,10066901863146277547
