-- Seed: 1052765834996870540,11247572906553390835

library ieee;
use ieee.std_logic_1164.all;

entity tjszyasw is
  port (xiekc : out integer; gszt : in real; gucprsfe : buffer time; aeyeovwm : out std_logic_vector(3 downto 1));
end tjszyasw;

architecture eovftoua of tjszyasw is
  
begin
  -- Single-driven assignments
  gucprsfe <= gucprsfe;
  xiekc <= xiekc;
  
  -- Multi-driven assignments
  aeyeovwm <= "XWW";
end eovftoua;

library ieee;
use ieee.std_logic_1164.all;

entity d is
  port (z : out std_logic; pzzvi : out bit_vector(1 to 2); ord : buffer time; rmvuijzae : in integer);
end d;

library ieee;
use ieee.std_logic_1164.all;

architecture asowqcay of d is
  signal ttad : real;
  signal pjnpvpjme : integer;
  signal lhfyh : std_logic_vector(3 downto 1);
  signal nuoe : time;
  signal aiwemwvrn : integer;
  signal p : std_logic_vector(3 downto 1);
  signal odecpppxn : time;
  signal vdoenlqvfo : real;
  signal uvyssoyn : integer;
begin
  eorcvgtmkf : entity work.tjszyasw
    port map (xiekc => uvyssoyn, gszt => vdoenlqvfo, gucprsfe => odecpppxn, aeyeovwm => p);
  kckncxga : entity work.tjszyasw
    port map (xiekc => aiwemwvrn, gszt => vdoenlqvfo, gucprsfe => nuoe, aeyeovwm => lhfyh);
  gvveokgfwx : entity work.tjszyasw
    port map (xiekc => pjnpvpjme, gszt => ttad, gucprsfe => ord, aeyeovwm => lhfyh);
  
  -- Single-driven assignments
  pzzvi <= pzzvi;
  ttad <= 030.4_4_3_1;
  vdoenlqvfo <= 8#7.3437#;
  
  -- Multi-driven assignments
  z <= 'U';
  p <= p;
  p <= ('Z', '0', 'W');
end asowqcay;

entity biriwsw is
  port (foffqw : out real);
end biriwsw;

library ieee;
use ieee.std_logic_1164.all;

architecture drt of biriwsw is
  signal acddifbxq : std_logic_vector(3 downto 1);
  signal ernleyd : time;
  signal z : integer;
  signal oysxqdeegc : time;
  signal dcirkzb : bit_vector(1 to 2);
  signal tyrg : integer;
  signal oxz : time;
  signal yy : bit_vector(1 to 2);
  signal jidsmvx : std_logic;
begin
  rpckb : entity work.d
    port map (z => jidsmvx, pzzvi => yy, ord => oxz, rmvuijzae => tyrg);
  jadn : entity work.d
    port map (z => jidsmvx, pzzvi => dcirkzb, ord => oysxqdeegc, rmvuijzae => z);
  vyjhc : entity work.tjszyasw
    port map (xiekc => tyrg, gszt => foffqw, gucprsfe => ernleyd, aeyeovwm => acddifbxq);
  
  -- Single-driven assignments
  foffqw <= foffqw;
  z <= tyrg;
end drt;



-- Seed after: 699787780300922499,11247572906553390835
