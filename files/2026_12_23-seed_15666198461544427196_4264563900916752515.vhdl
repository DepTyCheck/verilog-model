-- Seed: 15666198461544427196,4264563900916752515

entity szoektjozv is
  port (duijzrdcw : in integer; poptzkuyo : inout time);
end szoektjozv;

architecture ebdp of szoektjozv is
  
begin
  -- Single-driven assignments
  poptzkuyo <= 8#7174.2_5# us;
end ebdp;

library ieee;
use ieee.std_logic_1164.all;

entity gwiick is
  port (tluo : inout std_logic_vector(0 to 1));
end gwiick;

architecture fjxa of gwiick is
  signal sioigi : time;
  signal oaotvpk : time;
  signal ejv : integer;
  signal zbcpdbj : time;
  signal kvsgvd : integer;
begin
  gpjerfco : entity work.szoektjozv
    port map (duijzrdcw => kvsgvd, poptzkuyo => zbcpdbj);
  zmcyngmc : entity work.szoektjozv
    port map (duijzrdcw => ejv, poptzkuyo => oaotvpk);
  zcpbdil : entity work.szoektjozv
    port map (duijzrdcw => kvsgvd, poptzkuyo => sioigi);
  
  -- Single-driven assignments
  ejv <= kvsgvd;
  
  -- Multi-driven assignments
  tluo <= ('X', 'Z');
  tluo <= "U0";
end fjxa;

library ieee;
use ieee.std_logic_1164.all;

entity p is
  port (pjoeafvgbk : out bit_vector(1 to 1); vbyugby : inout severity_level; gobzbqhln : out std_logic_vector(2 downto 4); vwnv : linkage bit);
end p;

library ieee;
use ieee.std_logic_1164.all;

architecture pbgaoox of p is
  signal dopfic : std_logic_vector(0 to 1);
  signal rlvtmsjb : time;
  signal qzsk : integer;
begin
  uzl : entity work.szoektjozv
    port map (duijzrdcw => qzsk, poptzkuyo => rlvtmsjb);
  aujn : entity work.gwiick
    port map (tluo => dopfic);
  
  -- Single-driven assignments
  pjoeafvgbk <= pjoeafvgbk;
  qzsk <= qzsk;
  vbyugby <= vbyugby;
end pbgaoox;



-- Seed after: 9769455550222057813,4264563900916752515
