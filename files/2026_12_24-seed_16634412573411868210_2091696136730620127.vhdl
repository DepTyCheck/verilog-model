-- Seed: 16634412573411868210,2091696136730620127

entity rfcbne is
  port (rf : linkage real; bmzcwkcbpm : inout real_vector(2 downto 1));
end rfcbne;

architecture nscs of rfcbne is
  
begin
  -- Single-driven assignments
  bmzcwkcbpm <= (16#A04.10E0#, 16#A.4#);
end nscs;

entity kmqusn is
  port (gqyecwf : out boolean; cv : out time);
end kmqusn;

architecture qttgjfpiog of kmqusn is
  
begin
  -- Single-driven assignments
  cv <= 16#7_F.E# ms;
end qttgjfpiog;

entity qwbvdpcpb is
  port (oev : buffer severity_level; hxdsm : in integer; pnldibdp : inout real);
end qwbvdpcpb;

architecture yrlojzmgkn of qwbvdpcpb is
  signal alswrhxv : time;
  signal bynlp : boolean;
begin
  gdbqgzyg : entity work.kmqusn
    port map (gqyecwf => bynlp, cv => alswrhxv);
  
  -- Single-driven assignments
  oev <= oev;
  pnldibdp <= pnldibdp;
end yrlojzmgkn;

entity sjogbtdth is
  port (kptyxrbxr : inout real);
end sjogbtdth;

architecture lpymqeba of sjogbtdth is
  signal w : integer;
  signal snvdszud : severity_level;
  signal xg : real;
  signal hkm : integer;
  signal matr : severity_level;
  signal ixbqxffbsg : time;
  signal mvmd : boolean;
begin
  aokdaewbm : entity work.kmqusn
    port map (gqyecwf => mvmd, cv => ixbqxffbsg);
  hfxc : entity work.qwbvdpcpb
    port map (oev => matr, hxdsm => hkm, pnldibdp => xg);
  p : entity work.qwbvdpcpb
    port map (oev => snvdszud, hxdsm => w, pnldibdp => kptyxrbxr);
  
  -- Single-driven assignments
  hkm <= w;
  w <= 0134;
end lpymqeba;



-- Seed after: 1132509253263883057,2091696136730620127
