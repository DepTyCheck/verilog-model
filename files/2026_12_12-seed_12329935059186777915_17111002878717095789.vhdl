-- Seed: 12329935059186777915,17111002878717095789

library ieee;
use ieee.std_logic_1164.all;

entity ulsivtu is
  port (qqxchgksg : out std_logic; dt : linkage character; teeo : linkage time; vmhaoxarws : inout std_logic);
end ulsivtu;

architecture w of ulsivtu is
  
begin
  -- Multi-driven assignments
  vmhaoxarws <= qqxchgksg;
  qqxchgksg <= 'X';
  vmhaoxarws <= 'U';
  qqxchgksg <= 'H';
end w;

library ieee;
use ieee.std_logic_1164.all;

entity ogzxxgze is
  port (ybofyaqs : buffer bit; r : in std_logic; jnu : inout time; dsshlhrii : out boolean_vector(1 to 0));
end ogzxxgze;

library ieee;
use ieee.std_logic_1164.all;

architecture gqxahzkbx of ogzxxgze is
  signal w : std_logic;
  signal zefl : character;
  signal yzqinskh : std_logic;
  signal vihnllytg : time;
  signal ygqr : character;
  signal ymbrowflv : std_logic;
  signal tjprm : time;
  signal h : character;
  signal y : std_logic;
begin
  ilp : entity work.ulsivtu
    port map (qqxchgksg => y, dt => h, teeo => tjprm, vmhaoxarws => ymbrowflv);
  brpfvt : entity work.ulsivtu
    port map (qqxchgksg => y, dt => ygqr, teeo => vihnllytg, vmhaoxarws => yzqinskh);
  cm : entity work.ulsivtu
    port map (qqxchgksg => y, dt => zefl, teeo => jnu, vmhaoxarws => w);
  
  -- Single-driven assignments
  dsshlhrii <= dsshlhrii;
  ybofyaqs <= '0';
  
  -- Multi-driven assignments
  y <= w;
  yzqinskh <= 'U';
end gqxahzkbx;

entity jwhnwnh is
  port (rdagbk : buffer real; vyppx : inout integer; trxbgdruxk : inout integer);
end jwhnwnh;

library ieee;
use ieee.std_logic_1164.all;

architecture rccxkazl of jwhnwnh is
  signal kmeoxd : boolean_vector(1 to 0);
  signal dwk : time;
  signal tdg : bit;
  signal k : std_logic;
  signal vkhvgup : time;
  signal atpcvmqxr : character;
  signal hgijmmamjr : std_logic;
  signal wmxtbjk : time;
  signal ozpvoedy : character;
  signal hzt : std_logic;
  signal gy : time;
  signal szzehluhr : character;
  signal d : std_logic;
begin
  orq : entity work.ulsivtu
    port map (qqxchgksg => d, dt => szzehluhr, teeo => gy, vmhaoxarws => hzt);
  npjy : entity work.ulsivtu
    port map (qqxchgksg => d, dt => ozpvoedy, teeo => wmxtbjk, vmhaoxarws => hgijmmamjr);
  osgbvbyjq : entity work.ulsivtu
    port map (qqxchgksg => hgijmmamjr, dt => atpcvmqxr, teeo => vkhvgup, vmhaoxarws => k);
  jbgx : entity work.ogzxxgze
    port map (ybofyaqs => tdg, r => d, jnu => dwk, dsshlhrii => kmeoxd);
  
  -- Multi-driven assignments
  d <= '0';
  d <= k;
end rccxkazl;



-- Seed after: 8044642594503620029,17111002878717095789
