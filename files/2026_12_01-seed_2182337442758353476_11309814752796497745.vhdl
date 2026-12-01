-- Seed: 2182337442758353476,11309814752796497745

library ieee;
use ieee.std_logic_1164.all;

entity spimjfhvy is
  port (jclvhmv : in bit; c : linkage std_logic_vector(0 to 4); dqvdmajt : in boolean);
end spimjfhvy;

architecture bucrfdu of spimjfhvy is
  
begin
  
end bucrfdu;

library ieee;
use ieee.std_logic_1164.all;

entity g is
  port (vxx : inout std_logic; d : in boolean);
end g;

library ieee;
use ieee.std_logic_1164.all;

architecture kefmh of g is
  signal zjbac : std_logic_vector(0 to 4);
  signal ws : boolean;
  signal fszywqy : boolean;
  signal iplyfp : bit;
  signal vqk : boolean;
  signal tperxw : std_logic_vector(0 to 4);
  signal lmbgyor : bit;
begin
  ajwqafyxb : entity work.spimjfhvy
    port map (jclvhmv => lmbgyor, c => tperxw, dqvdmajt => vqk);
  bbyq : entity work.spimjfhvy
    port map (jclvhmv => iplyfp, c => tperxw, dqvdmajt => fszywqy);
  npysee : entity work.spimjfhvy
    port map (jclvhmv => lmbgyor, c => tperxw, dqvdmajt => ws);
  blvysdo : entity work.spimjfhvy
    port map (jclvhmv => lmbgyor, c => zjbac, dqvdmajt => d);
  
  -- Single-driven assignments
  lmbgyor <= '1';
  iplyfp <= lmbgyor;
  vqk <= TRUE;
  ws <= fszywqy;
  
  -- Multi-driven assignments
  vxx <= vxx;
  vxx <= 'H';
end kefmh;

library ieee;
use ieee.std_logic_1164.all;

entity auewvgzb is
  port (uu : in std_logic_vector(3 to 4); aqharrxls : linkage std_logic; keigjpb : out integer; nsepjfh : in integer_vector(3 downto 0));
end auewvgzb;

library ieee;
use ieee.std_logic_1164.all;

architecture caqln of auewvgzb is
  signal h : boolean;
  signal txi : std_logic_vector(0 to 4);
  signal cvnrqh : bit;
begin
  ibfcroi : entity work.spimjfhvy
    port map (jclvhmv => cvnrqh, c => txi, dqvdmajt => h);
  
  -- Multi-driven assignments
  txi <= txi;
  txi <= "HUZ-Z";
  txi <= txi;
end caqln;



-- Seed after: 14096509931951733931,11309814752796497745
