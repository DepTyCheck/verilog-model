-- Seed: 16305101664157975654,14000770986744136287

library ieee;
use ieee.std_logic_1164.all;

entity mfxxajlgnb is
  port (obcsjghexw : in std_logic_vector(2 to 4); ceoxjast : buffer std_logic_vector(1 downto 3); wasfb : inout real; omwrrjh : in time);
end mfxxajlgnb;

architecture tl of mfxxajlgnb is
  
begin
  -- Single-driven assignments
  wasfb <= wasfb;
  
  -- Multi-driven assignments
  ceoxjast <= ceoxjast;
end tl;

entity hpfmko is
  port (cqtfpmqij : buffer boolean; ealexxpx : out integer);
end hpfmko;

library ieee;
use ieee.std_logic_1164.all;

architecture y of hpfmko is
  signal yyluai : real;
  signal tk : std_logic_vector(1 downto 3);
  signal azfcgdrmo : real;
  signal gmvc : time;
  signal tfbsvqb : real;
  signal ac : std_logic_vector(1 downto 3);
  signal ymdrzdbee : std_logic_vector(2 to 4);
begin
  zojhkuw : entity work.mfxxajlgnb
    port map (obcsjghexw => ymdrzdbee, ceoxjast => ac, wasfb => tfbsvqb, omwrrjh => gmvc);
  cttnyqewsb : entity work.mfxxajlgnb
    port map (obcsjghexw => ymdrzdbee, ceoxjast => ac, wasfb => azfcgdrmo, omwrrjh => gmvc);
  kvpgr : entity work.mfxxajlgnb
    port map (obcsjghexw => ymdrzdbee, ceoxjast => tk, wasfb => yyluai, omwrrjh => gmvc);
  
  -- Single-driven assignments
  ealexxpx <= 16#E_6#;
  cqtfpmqij <= FALSE;
  
  -- Multi-driven assignments
  ymdrzdbee <= ymdrzdbee;
  ymdrzdbee <= ymdrzdbee;
  tk <= (others => '0');
  ymdrzdbee <= ('1', '0', 'W');
end y;

entity adbj is
  port (wxczxwxk : in real_vector(0 downto 3); gqo : out time_vector(4 to 2));
end adbj;

library ieee;
use ieee.std_logic_1164.all;

architecture xshs of adbj is
  signal rrq : integer;
  signal mtqgqco : boolean;
  signal hpnqio : time;
  signal jkncj : real;
  signal spygyqw : real;
  signal tdjkaan : std_logic_vector(1 downto 3);
  signal oqmy : std_logic_vector(2 to 4);
  signal vpyedo : time;
  signal veozvauqo : real;
  signal rjtpozat : std_logic_vector(1 downto 3);
  signal kc : std_logic_vector(2 to 4);
begin
  gowouuwl : entity work.mfxxajlgnb
    port map (obcsjghexw => kc, ceoxjast => rjtpozat, wasfb => veozvauqo, omwrrjh => vpyedo);
  jzyrk : entity work.mfxxajlgnb
    port map (obcsjghexw => oqmy, ceoxjast => tdjkaan, wasfb => spygyqw, omwrrjh => vpyedo);
  haiq : entity work.mfxxajlgnb
    port map (obcsjghexw => oqmy, ceoxjast => rjtpozat, wasfb => jkncj, omwrrjh => hpnqio);
  g : entity work.hpfmko
    port map (cqtfpmqij => mtqgqco, ealexxpx => rrq);
  
  -- Multi-driven assignments
  oqmy <= kc;
  rjtpozat <= "";
  oqmy <= kc;
  tdjkaan <= (others => '0');
end xshs;

entity awjsmgnq is
  port (jqoipdctv : in severity_level);
end awjsmgnq;

architecture rvjcpthbht of awjsmgnq is
  
begin
  
end rvjcpthbht;



-- Seed after: 8507274782562604116,14000770986744136287
