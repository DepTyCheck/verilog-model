-- Seed: 3019147648752119485,5055548114047852695

entity rfmeouf is
  port (uofxi : out integer_vector(1 to 0); sxagn : in severity_level; cridlunv : linkage real_vector(1 downto 3));
end rfmeouf;

architecture dd of rfmeouf is
  
begin
  -- Single-driven assignments
  uofxi <= (others => 0);
end dd;

entity azuhbkj is
  port (fjfevovnsn : in integer_vector(1 downto 3));
end azuhbkj;

architecture ykci of azuhbkj is
  signal d : real_vector(1 downto 3);
  signal sadxa : severity_level;
  signal ewtknozg : integer_vector(1 to 0);
  signal dkm : real_vector(1 downto 3);
  signal b : severity_level;
  signal geuwdyse : integer_vector(1 to 0);
  signal sobbgrfxix : real_vector(1 downto 3);
  signal s : severity_level;
  signal eatgpjpfi : integer_vector(1 to 0);
begin
  dgisonqwe : entity work.rfmeouf
    port map (uofxi => eatgpjpfi, sxagn => s, cridlunv => sobbgrfxix);
  dfudz : entity work.rfmeouf
    port map (uofxi => geuwdyse, sxagn => b, cridlunv => dkm);
  lp : entity work.rfmeouf
    port map (uofxi => ewtknozg, sxagn => sadxa, cridlunv => d);
  
  -- Single-driven assignments
  s <= FAILURE;
  sadxa <= sadxa;
  b <= s;
end ykci;

library ieee;
use ieee.std_logic_1164.all;

entity q is
  port (tgtpvyds : buffer std_logic_vector(4 downto 4));
end q;

architecture qxv of q is
  
begin
  -- Multi-driven assignments
  tgtpvyds <= (others => 'U');
  tgtpvyds <= tgtpvyds;
  tgtpvyds <= "Z";
  tgtpvyds <= "1";
end qxv;



-- Seed after: 13977569504304988311,5055548114047852695
