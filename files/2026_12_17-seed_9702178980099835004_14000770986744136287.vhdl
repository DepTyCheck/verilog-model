-- Seed: 9702178980099835004,14000770986744136287

entity tphqczem is
  port (tz : inout integer; dn : out integer; wvdhsjt : out time_vector(2 downto 1));
end tphqczem;

architecture ljm of tphqczem is
  
begin
  -- Single-driven assignments
  wvdhsjt <= (20431.4_1_4_0_1 fs, 2#0.1011# us);
  dn <= 2#01001#;
end ljm;

library ieee;
use ieee.std_logic_1164.all;

entity jtxef is
  port (afvyrwvs : in std_logic);
end jtxef;

architecture i of jtxef is
  signal uanemeltf : time_vector(2 downto 1);
  signal kvcwlkwtq : integer;
  signal vrq : integer;
  signal fac : time_vector(2 downto 1);
  signal slvhoba : integer;
  signal wcgxl : integer;
begin
  enkmorfv : entity work.tphqczem
    port map (tz => wcgxl, dn => slvhoba, wvdhsjt => fac);
  qwdxec : entity work.tphqczem
    port map (tz => vrq, dn => kvcwlkwtq, wvdhsjt => uanemeltf);
end i;

entity vdnvirc is
  port (qtgofeagqb : in character);
end vdnvirc;

architecture rqvjid of vdnvirc is
  signal gcufepeboh : time_vector(2 downto 1);
  signal iqmfotyw : integer;
  signal dnokghy : integer;
  signal cm : time_vector(2 downto 1);
  signal zolpzl : integer;
  signal mzjlv : integer;
  signal jtcwup : time_vector(2 downto 1);
  signal kulczlmh : integer;
  signal ngdtbueq : integer;
begin
  hfugo : entity work.tphqczem
    port map (tz => ngdtbueq, dn => kulczlmh, wvdhsjt => jtcwup);
  ersece : entity work.tphqczem
    port map (tz => mzjlv, dn => zolpzl, wvdhsjt => cm);
  okgqaxm : entity work.tphqczem
    port map (tz => dnokghy, dn => iqmfotyw, wvdhsjt => gcufepeboh);
end rqvjid;

entity bkqxxywp is
  port (kagpemtvi : out real);
end bkqxxywp;

library ieee;
use ieee.std_logic_1164.all;

architecture k of bkqxxywp is
  signal wqozhiokry : time_vector(2 downto 1);
  signal yaeahympp : integer;
  signal wackruxf : integer;
  signal at : std_logic;
begin
  elblgbu : entity work.jtxef
    port map (afvyrwvs => at);
  trsp : entity work.tphqczem
    port map (tz => wackruxf, dn => yaeahympp, wvdhsjt => wqozhiokry);
  
  -- Single-driven assignments
  kagpemtvi <= kagpemtvi;
  
  -- Multi-driven assignments
  at <= '1';
end k;



-- Seed after: 10780524498094923720,14000770986744136287
