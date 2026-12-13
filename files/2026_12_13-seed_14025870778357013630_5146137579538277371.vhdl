-- Seed: 14025870778357013630,5146137579538277371

entity hxzld is
  port (cc : in severity_level; ggwivu : out character);
end hxzld;

architecture i of hxzld is
  
begin
  -- Single-driven assignments
  ggwivu <= 'f';
end i;

entity hdrtaff is
  port (yjhl : inout real; swrffvxjbi : in real; fklfvrk : out integer_vector(4 downto 2); zdwfjlw : in real);
end hdrtaff;

architecture oohynjgq of hdrtaff is
  signal zc : character;
  signal fltdn : severity_level;
begin
  hxwjwdfbsy : entity work.hxzld
    port map (cc => fltdn, ggwivu => zc);
  
  -- Single-driven assignments
  fltdn <= ERROR;
  yjhl <= zdwfjlw;
  fklfvrk <= (4, 32, 3_4_2_3);
end oohynjgq;

library ieee;
use ieee.std_logic_1164.all;

entity vevt is
  port (pcde : out std_logic_vector(2 to 1); bzltvle : in time);
end vevt;

architecture nzv of vevt is
  signal xrmr : character;
  signal vk : real;
  signal qjstqg : integer_vector(4 downto 2);
  signal nrfwvzkdp : real;
  signal r : character;
  signal nbobcrakgp : severity_level;
begin
  vsoagnyzp : entity work.hxzld
    port map (cc => nbobcrakgp, ggwivu => r);
  c : entity work.hdrtaff
    port map (yjhl => nrfwvzkdp, swrffvxjbi => nrfwvzkdp, fklfvrk => qjstqg, zdwfjlw => vk);
  moxlfyqcr : entity work.hxzld
    port map (cc => nbobcrakgp, ggwivu => xrmr);
  
  -- Multi-driven assignments
  pcde <= pcde;
  pcde <= "";
  pcde <= pcde;
end nzv;



-- Seed after: 15420461935541589761,5146137579538277371
