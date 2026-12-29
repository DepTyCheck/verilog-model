-- Seed: 8599557274439921781,12666732293717370003

entity czhiupzen is
  port (pbxj : buffer time_vector(3 downto 3); z : in severity_level);
end czhiupzen;

architecture zglgnf of czhiupzen is
  
begin
  -- Single-driven assignments
  pbxj <= (others => 16#C4# ps);
end zglgnf;

entity lc is
  port (xkwruwv : inout real);
end lc;

architecture twqkeffmn of lc is
  signal qt : severity_level;
  signal znuzmkb : time_vector(3 downto 3);
begin
  zudgzfwr : entity work.czhiupzen
    port map (pbxj => znuzmkb, z => qt);
  
  -- Single-driven assignments
  xkwruwv <= 1_1_0_0.2_0_3;
  qt <= qt;
end twqkeffmn;

library ieee;
use ieee.std_logic_1164.all;

entity mhuvfaozwg is
  port (tlbrj : linkage std_logic);
end mhuvfaozwg;

architecture u of mhuvfaozwg is
  signal vi : severity_level;
  signal jdq : time_vector(3 downto 3);
  signal r : severity_level;
  signal ksjbzaqirl : time_vector(3 downto 3);
  signal nek : severity_level;
  signal lnzghbq : time_vector(3 downto 3);
begin
  unzekpykx : entity work.czhiupzen
    port map (pbxj => lnzghbq, z => nek);
  ckhdkzrcxa : entity work.czhiupzen
    port map (pbxj => ksjbzaqirl, z => r);
  far : entity work.czhiupzen
    port map (pbxj => jdq, z => vi);
end u;



-- Seed after: 16933413567712816383,12666732293717370003
