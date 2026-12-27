-- Seed: 6300190392903533008,18332943743717102771

entity enidca is
  port (vubrmyvj : in bit; wt : inout real; rhsmajme : out integer);
end enidca;

architecture gabbsu of enidca is
  
begin
  -- Single-driven assignments
  rhsmajme <= 3_4_4_3_2;
  wt <= 24341.2;
end gabbsu;

entity u is
  port (pdkp : in real);
end u;

architecture bqgrakja of u is
  signal fk : integer;
  signal jbmhpeyjoh : real;
  signal ukyrmokl : bit;
  signal qwjd : integer;
  signal pynmebvzmz : real;
  signal flcezjh : bit;
  signal nr : integer;
  signal udrrwybw : real;
  signal tuwwrpxq : integer;
  signal onrktugdqn : real;
  signal o : bit;
begin
  ykb : entity work.enidca
    port map (vubrmyvj => o, wt => onrktugdqn, rhsmajme => tuwwrpxq);
  fqgzop : entity work.enidca
    port map (vubrmyvj => o, wt => udrrwybw, rhsmajme => nr);
  sstm : entity work.enidca
    port map (vubrmyvj => flcezjh, wt => pynmebvzmz, rhsmajme => qwjd);
  een : entity work.enidca
    port map (vubrmyvj => ukyrmokl, wt => jbmhpeyjoh, rhsmajme => fk);
  
  -- Single-driven assignments
  o <= '1';
  ukyrmokl <= '1';
  flcezjh <= '1';
end bqgrakja;

library ieee;
use ieee.std_logic_1164.all;

entity bo is
  port (fhq : inout real; ottehxc : out std_logic; izamg : in time_vector(1 to 4));
end bo;

architecture wviekno of bo is
  signal xrqwyqmy : real;
  signal gdtyqfshr : integer;
  signal jhh : integer;
  signal jnckk : real;
  signal hhlzut : bit;
begin
  prixjahb : entity work.enidca
    port map (vubrmyvj => hhlzut, wt => jnckk, rhsmajme => jhh);
  zmhackryd : entity work.enidca
    port map (vubrmyvj => hhlzut, wt => fhq, rhsmajme => gdtyqfshr);
  uvuogtce : entity work.u
    port map (pdkp => xrqwyqmy);
  
  -- Multi-driven assignments
  ottehxc <= '-';
  ottehxc <= 'X';
end wviekno;



-- Seed after: 13907447418413236113,18332943743717102771
