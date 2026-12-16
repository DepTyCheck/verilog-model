-- Seed: 699242301170434526,10850445930471280403

entity afg is
  port (fehmwj : out real; yrt : linkage time; la : in integer_vector(3 downto 1); iirbgfgtnv : out integer_vector(3 to 0));
end afg;

architecture wrmm of afg is
  
begin
  -- Single-driven assignments
  iirbgfgtnv <= iirbgfgtnv;
  fehmwj <= fehmwj;
end wrmm;

entity dvtcf is
  port (cxk : out time; nupthbrs : buffer real_vector(1 to 0));
end dvtcf;

architecture dqqp of dvtcf is
  signal chehu : integer_vector(3 to 0);
  signal umqv : time;
  signal kzsyxirrht : real;
  signal l : integer_vector(3 to 0);
  signal vzikphq : real;
  signal ylhtlmhu : integer_vector(3 to 0);
  signal txlkglurdz : integer_vector(3 downto 1);
  signal iwrdrim : time;
  signal efmqwddf : real;
  signal eanhysv : integer_vector(3 to 0);
  signal qrqmoodf : integer_vector(3 downto 1);
  signal okpmkwnfe : time;
  signal wtmrs : real;
begin
  u : entity work.afg
    port map (fehmwj => wtmrs, yrt => okpmkwnfe, la => qrqmoodf, iirbgfgtnv => eanhysv);
  zkv : entity work.afg
    port map (fehmwj => efmqwddf, yrt => iwrdrim, la => txlkglurdz, iirbgfgtnv => ylhtlmhu);
  fiyqwbdo : entity work.afg
    port map (fehmwj => vzikphq, yrt => cxk, la => qrqmoodf, iirbgfgtnv => l);
  rqapqymu : entity work.afg
    port map (fehmwj => kzsyxirrht, yrt => umqv, la => txlkglurdz, iirbgfgtnv => chehu);
end dqqp;

entity oq is
  port (ujorhjo : inout time);
end oq;

architecture jcvtsqnfgf of oq is
  signal mbwrznu : integer_vector(3 to 0);
  signal hkywgmzyuj : integer_vector(3 downto 1);
  signal znj : real;
  signal wwcfnrw : integer_vector(3 to 0);
  signal iqells : time;
  signal jptplf : real;
  signal ggynhpwb : integer_vector(3 to 0);
  signal nsnhd : integer_vector(3 downto 1);
  signal vnr : time;
  signal xsdhon : real;
  signal uiadk : real_vector(1 to 0);
  signal m : time;
begin
  ztbcn : entity work.dvtcf
    port map (cxk => m, nupthbrs => uiadk);
  vi : entity work.afg
    port map (fehmwj => xsdhon, yrt => vnr, la => nsnhd, iirbgfgtnv => ggynhpwb);
  bzqmaaa : entity work.afg
    port map (fehmwj => jptplf, yrt => iqells, la => nsnhd, iirbgfgtnv => wwcfnrw);
  mivcqpi : entity work.afg
    port map (fehmwj => znj, yrt => ujorhjo, la => hkywgmzyuj, iirbgfgtnv => mbwrznu);
  
  -- Single-driven assignments
  hkywgmzyuj <= nsnhd;
  nsnhd <= (2#0#, 8#3#, 2#0#);
end jcvtsqnfgf;



-- Seed after: 13545552335310378630,10850445930471280403
