-- Seed: 4679292513516706996,5146137579538277371

entity k is
  port (flxchflll : out time; ldkmbdcyuo : out real; fbzkkcf : linkage real; qilir : inout time_vector(1 downto 2));
end k;

architecture zivm of k is
  
begin
  -- Single-driven assignments
  ldkmbdcyuo <= 233.0;
  qilir <= qilir;
end zivm;

library ieee;
use ieee.std_logic_1164.all;

entity akkzkwecef is
  port (hwqkznwf : buffer std_logic; vbvcg : in std_logic);
end akkzkwecef;

architecture onddvatp of akkzkwecef is
  signal wjkalh : time_vector(1 downto 2);
  signal iglqhqyax : real;
  signal bqwty : real;
  signal jsycqm : time;
  signal ovgfnpl : time_vector(1 downto 2);
  signal poahezx : real;
  signal jjzjxyxwz : real;
  signal dwlhnalml : time;
begin
  ykxw : entity work.k
    port map (flxchflll => dwlhnalml, ldkmbdcyuo => jjzjxyxwz, fbzkkcf => poahezx, qilir => ovgfnpl);
  pr : entity work.k
    port map (flxchflll => jsycqm, ldkmbdcyuo => bqwty, fbzkkcf => iglqhqyax, qilir => wjkalh);
  
  -- Multi-driven assignments
  hwqkznwf <= vbvcg;
end onddvatp;

library ieee;
use ieee.std_logic_1164.all;

entity atr is
  port (yaw : out time; yggxa : inout boolean; lvw : inout real; khjpwg : in std_logic);
end atr;

library ieee;
use ieee.std_logic_1164.all;

architecture blovvyvh of atr is
  signal vxxrp : time_vector(1 downto 2);
  signal kju : real;
  signal pccb : time;
  signal hss : std_logic;
begin
  wmfxtajnjf : entity work.akkzkwecef
    port map (hwqkznwf => hss, vbvcg => khjpwg);
  zvpowhmo : entity work.k
    port map (flxchflll => pccb, ldkmbdcyuo => lvw, fbzkkcf => kju, qilir => vxxrp);
  
  -- Single-driven assignments
  yggxa <= FALSE;
  
  -- Multi-driven assignments
  hss <= hss;
  hss <= khjpwg;
  hss <= khjpwg;
  hss <= hss;
end blovvyvh;



-- Seed after: 2560789167936006656,5146137579538277371
