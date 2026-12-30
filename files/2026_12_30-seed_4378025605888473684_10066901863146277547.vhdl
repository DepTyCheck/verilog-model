-- Seed: 4378025605888473684,10066901863146277547

library ieee;
use ieee.std_logic_1164.all;

entity kctal is
  port (z : in integer; dyss : buffer std_logic_vector(4 to 0); frndorku : buffer bit; vwm : inout std_logic_vector(1 downto 2));
end kctal;

architecture esvck of kctal is
  
begin
  -- Single-driven assignments
  frndorku <= '0';
end esvck;

entity hyaz is
  port (vccozrh : out integer_vector(3 to 3); ebpdhvaf : out time; xkznyzbe : out boolean; ojfvvodxjs : linkage time);
end hyaz;

library ieee;
use ieee.std_logic_1164.all;

architecture dxgjeefa of hyaz is
  signal kxqu : std_logic_vector(1 downto 2);
  signal pugkyj : bit;
  signal nujtnj : std_logic_vector(4 to 0);
  signal gunzfjjjr : integer;
begin
  vvoqmwt : entity work.kctal
    port map (z => gunzfjjjr, dyss => nujtnj, frndorku => pugkyj, vwm => kxqu);
  
  -- Single-driven assignments
  vccozrh <= vccozrh;
  ebpdhvaf <= 1 sec;
  gunzfjjjr <= 8#1_0_7_5#;
  xkznyzbe <= xkznyzbe;
  
  -- Multi-driven assignments
  nujtnj <= nujtnj;
end dxgjeefa;

library ieee;
use ieee.std_logic_1164.all;

entity unx is
  port (manmehz : buffer std_logic_vector(1 downto 2); ybzkqjph : linkage integer; vmpioxqyim : linkage character; aopqws : inout std_logic);
end unx;

library ieee;
use ieee.std_logic_1164.all;

architecture xnjzitepjp of unx is
  signal byhq : std_logic_vector(1 downto 2);
  signal cabywrffx : bit;
  signal hgea : integer;
  signal wtmovgvz : time;
  signal qw : boolean;
  signal ukfnymuz : time;
  signal dxiwa : integer_vector(3 to 3);
  signal xwoobkiucq : std_logic_vector(4 to 0);
  signal ta : bit;
  signal olbjlphiq : integer;
  signal laurh : time;
  signal n : boolean;
  signal zqqq : time;
  signal zk : integer_vector(3 to 3);
begin
  lbjrckhfy : entity work.hyaz
    port map (vccozrh => zk, ebpdhvaf => zqqq, xkznyzbe => n, ojfvvodxjs => laurh);
  pxjtwogg : entity work.kctal
    port map (z => olbjlphiq, dyss => manmehz, frndorku => ta, vwm => xwoobkiucq);
  xfmsgmxvz : entity work.hyaz
    port map (vccozrh => dxiwa, ebpdhvaf => ukfnymuz, xkznyzbe => qw, ojfvvodxjs => wtmovgvz);
  nsfutm : entity work.kctal
    port map (z => hgea, dyss => xwoobkiucq, frndorku => cabywrffx, vwm => byhq);
  
  -- Single-driven assignments
  olbjlphiq <= olbjlphiq;
  hgea <= 16#0#;
  
  -- Multi-driven assignments
  manmehz <= "";
  aopqws <= '0';
end xnjzitepjp;



-- Seed after: 16553908761702447368,10066901863146277547
