-- Seed: 17818576230751472142,18332943743717102771

entity xxnm is
  port (mdlqbqh : linkage integer_vector(0 downto 2); tiazfvcy : linkage time; oashf : buffer real);
end xxnm;

architecture zvghexfwx of xxnm is
  
begin
  -- Single-driven assignments
  oashf <= 2#001.00010#;
end zvghexfwx;

entity f is
  port (zwmjcyaoqd : linkage bit; wyp : out boolean);
end f;

architecture nphj of f is
  signal dsvfnlso : real;
  signal tqgevmbohx : time;
  signal zffwf : integer_vector(0 downto 2);
  signal pwdcwxgdqk : real;
  signal jvefde : time;
  signal hmrfgoojjw : integer_vector(0 downto 2);
  signal cn : real;
  signal re : time;
  signal lujq : integer_vector(0 downto 2);
begin
  mqucipmkwc : entity work.xxnm
    port map (mdlqbqh => lujq, tiazfvcy => re, oashf => cn);
  nm : entity work.xxnm
    port map (mdlqbqh => hmrfgoojjw, tiazfvcy => jvefde, oashf => pwdcwxgdqk);
  oqms : entity work.xxnm
    port map (mdlqbqh => zffwf, tiazfvcy => tqgevmbohx, oashf => dsvfnlso);
  
  -- Single-driven assignments
  wyp <= TRUE;
end nphj;

entity fjwplpzuwr is
  port (zjbdzyy : linkage integer; lnaekvnxyw : buffer time; czdnmnaq : inout severity_level);
end fjwplpzuwr;

architecture zjf of fjwplpzuwr is
  signal xoudq : real;
  signal c : integer_vector(0 downto 2);
  signal vrateyw : real;
  signal ghsmj : time;
  signal rl : integer_vector(0 downto 2);
  signal up : boolean;
  signal hfy : bit;
  signal wyofuuoc : real;
  signal ddmytmt : time;
  signal ju : integer_vector(0 downto 2);
begin
  yoqcqpdugb : entity work.xxnm
    port map (mdlqbqh => ju, tiazfvcy => ddmytmt, oashf => wyofuuoc);
  ll : entity work.f
    port map (zwmjcyaoqd => hfy, wyp => up);
  csfhb : entity work.xxnm
    port map (mdlqbqh => rl, tiazfvcy => ghsmj, oashf => vrateyw);
  h : entity work.xxnm
    port map (mdlqbqh => c, tiazfvcy => lnaekvnxyw, oashf => xoudq);
  
  -- Single-driven assignments
  czdnmnaq <= FAILURE;
end zjf;

library ieee;
use ieee.std_logic_1164.all;

entity jsbjcw is
  port (qggsgnp : inout std_logic);
end jsbjcw;

architecture vzh of jsbjcw is
  signal xbgehmfl : real;
  signal texxx : time;
  signal dmhc : integer_vector(0 downto 2);
  signal fmuchd : real;
  signal flyz : time;
  signal typy : integer_vector(0 downto 2);
  signal u : real;
  signal ibjejq : time;
  signal aioctw : integer_vector(0 downto 2);
begin
  t : entity work.xxnm
    port map (mdlqbqh => aioctw, tiazfvcy => ibjejq, oashf => u);
  emff : entity work.xxnm
    port map (mdlqbqh => typy, tiazfvcy => flyz, oashf => fmuchd);
  qtmtvtcud : entity work.xxnm
    port map (mdlqbqh => dmhc, tiazfvcy => texxx, oashf => xbgehmfl);
  
  -- Multi-driven assignments
  qggsgnp <= 'W';
end vzh;



-- Seed after: 1286178502265119796,18332943743717102771
