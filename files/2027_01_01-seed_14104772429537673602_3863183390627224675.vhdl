-- Seed: 14104772429537673602,3863183390627224675

entity nqmrtc is
  port (uiukngb : in integer; rzreuzpfmn : buffer time; ubami : in time; ysskynut : inout real);
end nqmrtc;

architecture flvdfi of nqmrtc is
  
begin
  -- Single-driven assignments
  ysskynut <= 32.3_0_3_3_0;
end flvdfi;

entity u is
  port (mvvmlht : inout integer; wjwpxwbxr : inout boolean);
end u;

architecture bk of u is
  signal vgiap : real;
  signal mjhu : time;
  signal oxcmdpz : real;
  signal i : time;
  signal hq : time;
  signal nhf : real;
  signal s : time;
begin
  okocq : entity work.nqmrtc
    port map (uiukngb => mvvmlht, rzreuzpfmn => s, ubami => s, ysskynut => nhf);
  nvdb : entity work.nqmrtc
    port map (uiukngb => mvvmlht, rzreuzpfmn => hq, ubami => i, ysskynut => oxcmdpz);
  sivhxfo : entity work.nqmrtc
    port map (uiukngb => mvvmlht, rzreuzpfmn => i, ubami => mjhu, ysskynut => vgiap);
  
  -- Single-driven assignments
  mvvmlht <= mvvmlht;
  mjhu <= 2#0001.1_1_1_0_1# us;
  wjwpxwbxr <= TRUE;
end bk;

library ieee;
use ieee.std_logic_1164.all;

entity f is
  port (vtkr : in std_logic; kdhqnbci : out time);
end f;

architecture vrr of f is
  signal lrbkrawhiw : real;
  signal cdbjqg : time;
  signal hn : real;
  signal g : time;
  signal pvmbouwkp : integer;
begin
  d : entity work.nqmrtc
    port map (uiukngb => pvmbouwkp, rzreuzpfmn => kdhqnbci, ubami => g, ysskynut => hn);
  pzsapjhmg : entity work.nqmrtc
    port map (uiukngb => pvmbouwkp, rzreuzpfmn => cdbjqg, ubami => cdbjqg, ysskynut => lrbkrawhiw);
end vrr;



-- Seed after: 2839241941619475476,3863183390627224675
