-- Seed: 8539333106639039743,1238525327552258959

entity vsioe is
  port (h : out time; ta : in integer);
end vsioe;

architecture dmgtyik of vsioe is
  
begin
  -- Single-driven assignments
  h <= h;
end dmgtyik;

entity ljdrhfqam is
  port (c : in time_vector(3 downto 0); bz : inout bit);
end ljdrhfqam;

architecture muq of ljdrhfqam is
  signal zudnpoos : integer;
  signal wllaibt : time;
  signal pfrtogb : integer;
  signal nyaxipa : time;
begin
  fsxcwo : entity work.vsioe
    port map (h => nyaxipa, ta => pfrtogb);
  ngakysc : entity work.vsioe
    port map (h => wllaibt, ta => zudnpoos);
  
  -- Single-driven assignments
  pfrtogb <= pfrtogb;
  zudnpoos <= pfrtogb;
  bz <= '0';
end muq;

entity tn is
  port (qny : inout integer);
end tn;

architecture vicbr of tn is
  signal cwnnfe : integer;
  signal yzwbpukyv : time;
  signal xwjioqwvgw : bit;
  signal uhtjz : time_vector(3 downto 0);
  signal axoujwrzgc : time;
  signal uy : time;
begin
  n : entity work.vsioe
    port map (h => uy, ta => qny);
  jogke : entity work.vsioe
    port map (h => axoujwrzgc, ta => qny);
  gpzipyuwl : entity work.ljdrhfqam
    port map (c => uhtjz, bz => xwjioqwvgw);
  pgncav : entity work.vsioe
    port map (h => yzwbpukyv, ta => cwnnfe);
end vicbr;



-- Seed after: 7211810156719499966,1238525327552258959
