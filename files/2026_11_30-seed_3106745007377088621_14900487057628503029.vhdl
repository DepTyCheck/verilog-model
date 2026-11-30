-- Seed: 3106745007377088621,14900487057628503029

entity daqare is
  port (dxtujpcyhm : linkage boolean_vector(1 to 3); umyjabwkn : linkage integer; mbz : buffer bit);
end daqare;

architecture eebztjusqj of daqare is
  
begin
  -- Single-driven assignments
  mbz <= '1';
end eebztjusqj;

library ieee;
use ieee.std_logic_1164.all;

entity tver is
  port (am : buffer bit_vector(2 downto 4); oqhj : in std_logic_vector(1 downto 4); kl : linkage std_logic; qqyn : inout std_logic_vector(1 to 3));
end tver;

architecture wjwy of tver is
  
begin
  -- Single-driven assignments
  am <= am;
  
  -- Multi-driven assignments
  qqyn <= qqyn;
  qqyn <= ('H', '0', 'Z');
  qqyn <= "-00";
  qqyn <= qqyn;
end wjwy;

library ieee;
use ieee.std_logic_1164.all;

entity xnaxd is
  port (bmdjdccw : buffer time; xpiae : inout real; oqlfo : in std_logic_vector(4 downto 0); nqwzpgie : in integer);
end xnaxd;

architecture gzrlceufzj of xnaxd is
  signal y : bit;
  signal wdr : integer;
  signal rfdsuson : boolean_vector(1 to 3);
  signal ciwx : bit;
  signal avtqqimwp : integer;
  signal a : boolean_vector(1 to 3);
  signal ouuuiqjuuh : bit;
  signal oocannzfjr : integer;
  signal vzud : boolean_vector(1 to 3);
begin
  qdesuseeb : entity work.daqare
    port map (dxtujpcyhm => vzud, umyjabwkn => oocannzfjr, mbz => ouuuiqjuuh);
  rfbhfglniq : entity work.daqare
    port map (dxtujpcyhm => a, umyjabwkn => avtqqimwp, mbz => ciwx);
  hsuaplv : entity work.daqare
    port map (dxtujpcyhm => rfdsuson, umyjabwkn => wdr, mbz => y);
  
  -- Single-driven assignments
  xpiae <= xpiae;
end gzrlceufzj;

library ieee;
use ieee.std_logic_1164.all;

entity xoc is
  port (tndwn : in real; svsjjlsojk : buffer integer_vector(4 downto 0); lqljpd : inout boolean; ohzfqpc : out std_logic_vector(3 downto 0));
end xoc;

library ieee;
use ieee.std_logic_1164.all;

architecture vdttiyxpee of xoc is
  signal xuk : std_logic_vector(1 to 3);
  signal ntlksbj : std_logic;
  signal n : std_logic_vector(1 downto 4);
  signal tflhmx : bit_vector(2 downto 4);
  signal uqsdfkxa : bit;
  signal xcuz : boolean_vector(1 to 3);
  signal wpaftwyqo : integer;
  signal vefwony : std_logic_vector(4 downto 0);
  signal eagegnzg : real;
  signal nhutcuy : time;
begin
  qld : entity work.xnaxd
    port map (bmdjdccw => nhutcuy, xpiae => eagegnzg, oqlfo => vefwony, nqwzpgie => wpaftwyqo);
  zwhwxqarp : entity work.daqare
    port map (dxtujpcyhm => xcuz, umyjabwkn => wpaftwyqo, mbz => uqsdfkxa);
  savbnbgx : entity work.tver
    port map (am => tflhmx, oqhj => n, kl => ntlksbj, qqyn => xuk);
  
  -- Single-driven assignments
  lqljpd <= FALSE;
end vdttiyxpee;



-- Seed after: 8150069597448465285,14900487057628503029
