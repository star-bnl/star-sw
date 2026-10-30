#include "StarParticleData.h"
ClassImp(StarParticleData);

#include "TDatabasePDG.h"
#include "TCollection.h"
#include "THashList.h"
#include "assert.h"
#include <iostream>
#include <map>

#include "AgStarParticle.h"

using namespace std;

/// Helper function to define PDG ids for heavy ions
/// @param z Charge of the heavy ion
/// @param a Atomic number of the heavy ion
/// @param l Number of lambdas in a hypernucleus
Int_t hid( Int_t z, Int_t a, Int_t l=0 )
{
  //         10LZZZAAAI
  return (   1000000000
	 +     10000000*l					       
	 +        10000*z					
         +           10*a );
}









// Functor class which converts PDG code to STAR definition.
class StarTrackingCode { 
public: 
  virtual Int_t operator()(Int_t pdgcode)=0; 
};
class G3TrackingCode : public StarTrackingCode { 
public:
  virtual Int_t operator()( Int_t ipdg )
  { 
    int g3id = TDatabasePDG::Instance()->ConvertPdgToGeant3(ipdg); 
    if ( ipdg == 12 || ipdg == -12 ) g3id = 4; // nu_e
    if ( ipdg == 14 || ipdg == -14 ) g3id = 4; // nu_mu
    if ( ipdg == 16 || ipdg == -16 ) g3id = 4; // nu_tau
    return g3id;
  }
};

// Instance should exist from the start
StarParticleData* StarParticleData::sInstance = nullptr;

// ---------------------------------------------------------------------------------------------
StarParticleData::~StarParticleData()
{

}
// ---------------------------------------------------------------------------------------------
StarParticleData::StarParticleData( const Char_t *_name, TDataSet *parent ) :
  TObjectSet(_name)
{


  if ( parent )                Shunt(parent); 

  // Particle list will own the particles added to it, and is responsible for
  // cleaning up their memory.
  mParticleList.SetOwner();

  //
  // Intiailze the particle data from TDatabasePDG
  //
  TDatabasePDG *pdg = TDatabasePDG::Instance();
  pdg -> ReadPDGTable(); // because it's too much to expect from a singleton


  //
  // Next create typical heavy ions used in beams at RHIC... "hid" is defined
  // to help define PDG ids for the heavy ions.
  //  hid(Z,A,l)

#define CHARGE *3
  TParticlePDG *D     = pdg->AddParticle( "D",     "Deuteron", /* mass */ 1.876,        true,  0., 1.0 CHARGE, "heavyion",       hid(1,2,0),   -1, 45 );
  TParticlePDG *T     = pdg->AddParticle( "T",     "Triton",   /* mass */ 2.809,        true,  0., 1.0 CHARGE, "heavyion",       hid(1,3,0),   -1, 46 );

  TParticlePDG *He    = pdg->AddParticle( "alpha", "Alpha"   , /* mass */ 3.7273794118, true,  0., 2.0 CHARGE, "heavyion",       hid(2,4,0),   -1, 47 );
  TParticlePDG *He3   = pdg->AddParticle( "He3",   "Helium-3", /* mass */ 2.809,        true,  0., 2.0 CHARGE, "heavyion",       hid(2,3,0),   -1, 49 );

  TParticlePDG* Li    = pdg->AddParticle( "Li", "Lithium", /* mass */ 6.015,            true,  0., 3.0 CHARGE, "heavyion", hid(3,3,0), -1, 303 );

  TParticlePDG *Cu    = pdg->AddParticle( "Cu",    "Copper",   /* mass */ 0.0,          true,  0., 29. CHARGE,  "heavyion",         hid(29,64,0),  0, 0 );
  TParticlePDG *Au    = pdg->AddParticle( "Au",    "Gold",     /* mass */ 0.0,          true,  0., 79. CHARGE,  "heavyion",         hid(79,197,0), 0, 0 );
  TParticlePDG *U     = pdg->AddParticle( "U",     "Uranium",  /* mass */ 0.0,          true,  0., 92. CHARGE,  "heavyion",         hid(92,238,0), 0, 0 );

  TParticlePDG *D_bar     = pdg->AddParticle( "antiD",     "Anti-Deuteron", /* mass */ 1.876,        true,  0., -1.0 CHARGE, "heavyion",       -hid(1,2,0),   -1, 53 ); // defined in gstar
  TParticlePDG *T_bar     = pdg->AddParticle( "antiT",     "Anti-Triton",   /* mass */ 2.809,        true,  0., -1.0 CHARGE, "heavyion",       -hid(1,3,0),   -1, 54 ); // defined in gstar

  TParticlePDG *He_bar    = pdg->AddParticle( "antiAlpha", "Anti-Alpha"   , /* mass */ 3.7273794118, true,  0., -2.0 CHARGE, "heavyion",       -hid(2,4,0),   -1, 55 ); // unused in gstar
  TParticlePDG *He3_bar   = pdg->AddParticle( "antiHe3",   "Anti-Helium-3", /* mass */ 2.809,        true,  0., -2.0 CHARGE, "heavyion",       -hid(2,3,0),   -1, 56 ); // unused in gstar

#undef CHARGE

  //  AddParticle("D",   D);
  //  AddParticle("He3", He3);
  //  AddParticle("Cu",  Cu);
  //  AddParticle("Au",  Au);
  //  AddParticle("U",   U);





  //
  // Iterate over all particles in the PDG database, and add them to the local list.
  // Set the tracking code according to the G3 standard.  TODO:  Allow user to select
  // differnt tracking code standard.
  //
  TIter Next( pdg->ParticleList() );

  G3TrackingCode G3ID;

  TParticlePDG *particle = 0;

  //Int_t g3new = 100;
  while(  (particle=(TParticlePDG *)Next())  )
    {

      //
      // Clone the particle and add in the tracking code, which maps the PDG ID to the ID 
      // used in the simulation package.
      //
      TString   name   = particle->GetName();
      TString   title  = particle->GetTitle();
      Double_t  mass   = particle->Mass();
      Bool_t    stable = particle->Stable();
      Double_t  width  = particle->Width();
      Double_t  charge = particle->Charge();
      TString   class_ = particle->ParticleClass();

      Int_t   code = particle->PdgCode();
      Int_t   anti = 0; if ( particle->AntiParticle() == particle ) anti = -code;

      Int_t g3id = G3ID( code );
      if ( g3id == 0 ) {
	g3id = particle->TrackingCode();
      }
      
      TParticlePDG *myparticle = new TParticlePDG( name, title, mass, stable, width, charge, class_, code, anti, g3id );
      
      mParticleList. Add( myparticle );   
      mParticleNameMap[ name ] = myparticle;
      mParticleIdMap[ code ]   = myparticle; 
      mParticleG3IdMap[ g3id ] = myparticle;

    }
	

 
  //
  // Register the object array with the dataset
  //
  AddObject( &mParticleList, false );

  //
  // Create aliases for typical beam particles to handle differences
  // between event generator names and TDatabasePDG names... shouldn't
  // need e+ or pbar, but who knows...
  //
  AddAlias("electron",   "e-");
  AddAlias("positron",   "e+");
  AddAlias("p",    "proton");
  AddAlias("pbar", "antiproton");

  //
  // TODO: Add in the hypertriton and its antiparticles
  //

#undef hid

  

}
// ---------------------------------------------------------------------------------------------
//
// ---------------------------------------------------------------------------------------------
TParticlePDG *StarParticleData::GetParticle( const Char_t *name )
{
  return mParticleNameMap[ name ];
}
// ---------------------------------------------------------------------------------------------
//
// ---------------------------------------------------------------------------------------------
TParticlePDG *StarParticleData::GetParticle( const Int_t id )
{
  return mParticleIdMap[id];
}
TParticlePDG *StarParticleData::GetParticleG3( const Int_t id )
{
  return mParticleG3IdMap[id];
}
// ---------------------------------------------------------------------------------------------
//
// ---------------------------------------------------------------------------------------------
void StarParticleData::AddParticle( const Char_t *name, TParticlePDG *particle )
{
  Int_t   code = particle->PdgCode();
  mParticleList.Add( particle );
  if ( mParticleNameMap[ name ] ) {    Warning( "AddParticle()", Form("Overwriting entry %s",name) );  }
  mParticleNameMap[ name ] = particle;
  if ( mParticleIdMap[ code ] ) {    Warning( "AddParticle()", Form("Overwriting entry %i",code) );  }
  mParticleIdMap[code]     = particle;
  G3TrackingCode G3ID; 
  int g3id = G3ID(code);
  if ( g3id == 0 ) {
    g3id = particle->TrackingCode();
  }
  mParticleG3IdMap[ g3id ] = particle;

  std::cout << "AddParticle: " << name << " " << " w/ G3id = " << g3id << std::endl;
  particle->Print() ;

  return;
}
// ---------------------------------------------------------------------------------------------
//
// ---------------------------------------------------------------------------------------------

// ---------------------------------------------------------------------------------------------
//
// ---------------------------------------------------------------------------------------------
TParticlePDG *StarParticleData::AddParticle( const Char_t *name, const Char_t *title, Double_t mass, 
Bool_t stable, Double_t width, Double_t charge3, const char* particleClass, Int_t PdgCode, Int_t Anti, Int_t geantCode )
{
  // Create the particle
  TParticlePDG *part = new TParticlePDG(name,title,mass,stable,width,charge3,particleClass,PdgCode,Anti,geantCode); 
  // Register the particle
  AddParticle( name, part );
  // And return a pointer to it
  return part;
}
// ---------------------------------------------------------------------------------------------
//
// ---------------------------------------------------------------------------------------------
TParticlePDG *StarParticleData::AddParticleToG3( TParticlePDG *part, int g3code )
{
  TString name = part->GetName();
  TString type = part->ParticleClass();
  type.ToLower();
  double mass = part->Mass();
  double life = part->Lifetime();
  double charge = part->Charge() / 3.0;
  int pdgcode = part->PdgCode();

  int tracktype = 0;
  if ( type.Contains("meson") || type.Contains("baryon") || type.Contains("hadron") )
    {
      if ( charge == 0 ) tracktype = AgStarParticle::kGtNeut;
      else               tracktype = AgStarParticle::kGtHadr;
    }
  if ( type.Contains("photon") || type.Contains("gamma") )
    {
      tracktype = AgStarParticle::kGtGama;
    }
  if ( type.Contains("lepton") )
    {
      if ( charge == 0 ) tracktype = AgStarParticle::kGtNeut;
      else               tracktype = AgStarParticle::kGtHadr;
    }
  if ( name == "e-" || name == "e+" )
    {
      tracktype = AgStarParticle::kGtElec;
    }
  if ( name == "mu-" || name == "mu+" )
    {
      tracktype = AgStarParticle::kGtMuon;
    }
  if ( type.Contains("heavyion") )
    {
      tracktype = AgStarParticle::kGtHion;
    }

  return AddParticleToG3( name.Data(), mass, life, charge, tracktype, pdgcode, g3code );

  
}
// ---------------------------------------------------------------------------------------------
//
// ---------------------------------------------------------------------------------------------
TParticlePDG *StarParticleData::AddParticleToG3( const char* name, 
						 const double mass, 
						 const double lifetime, 
						 const double charge, 
						 const int type, 
						 const int pdgcode, 
						 const int g3code,
						 const double *bratio,
						 const int    *mode
						 

 )
{

  static std::map< int, TString > ParticleClass =
    {
      { 1, "Photon" },
      { 2, "Leptom" },
      { 3, "Hadron" }, 
      { 4, "Hadron" },
      { 5, "Lepton" },
      { 6, "Geantino" },
      { 7, "Cherenkov" },
      { 8, "Heavyion" },
      { 9, "Monopole" }
    };

  const double kHbar = 6.58211889e-25; // GeV s
  double width   = (lifetime > 0 )? kHbar / lifetime : 0.;
  double charge3 = 3*charge;

  bool stable = (lifetime<=0);

  TParticlePDG *part = AddParticle( name, Form("%s [geant3 id=%i]",name,g3code), mass, stable, width, charge3, ParticleClass[type], pdgcode, 0, g3code );
  /// TODO: Add decay channels to PDG particle

  /// Register particle and its decay modes with G3
  float fbratio[6]; 
  if ( bratio ) { for ( int i=0;i<6;i++ ) fbratio[i] = bratio[i];
    AgStarParticle::Add( name, g3code, type, float(mass), float(charge), float(lifetime), fbratio, mode, pdgcode );
  }
  else {
    AgStarParticle::Add( name, g3code, type, float(mass), float(charge), float(lifetime), 0, 0, pdgcode );
  }

  TParticlePDG *myparticle = part;
  mParticleList. Add( myparticle );   
  mParticleNameMap[ name ] = myparticle;
  mParticleIdMap[ pdgcode ]   = myparticle; 
  mParticleG3IdMap[ g3code ] = myparticle;

  return part;
  
}

// ---------------------------------------------------------------------------------------------
//
// ---------------------------------------------------------------------------------------------
void StarParticleData::AddAlias( const Char_t *alias, const Char_t *name )
{
  TParticlePDG *particle = GetParticle(name);
  AddParticle( alias, particle );
}
// ---------------------------------------------------------------------------------------------
//
// ---------------------------------------------------------------------------------------------
TParticlePDG *StarParticleData::SetTrackingCode( const int pdgid, const int g3id )
{
  TParticlePDG *particle = GetParticle(pdgid);

  TString   name   = particle->GetName();
  TString   title  = particle->GetTitle();
  double    mass   = particle->Mass();
  bool      stable = particle->Stable();
  double    width  = particle->Width();
  double    charge = particle->Charge();
  TString   class_ = particle->ParticleClass();
  
  int   code = particle->PdgCode();
  int   anti = 0; if ( particle->AntiParticle() == particle ) anti = -code;
      
  TParticlePDG *myparticle = new TParticlePDG( name, title, mass, stable, width, charge, class_, code, anti, g3id );
      
  mParticleList. Add( myparticle );   
  mParticleNameMap[ name ] = myparticle;
  mParticleIdMap[ code ]   = myparticle; 
  mParticleG3IdMap[ g3id ] = myparticle;

  return myparticle;

}
//_______________________________________________________________________________________________
StarParticleData& StarParticleData::instance()
{ return (sInstance)? *sInstance : *(sInstance = new StarParticleData()); }
//_______________________________________________________________________________________________
TParticlePDG* StarParticleData::operator()(const char* name){ return instance().GetParticle(name); }
TParticlePDG* StarParticleData::operator()(const int   id  ){ return instance().GetParticle(id  ); }
//_______________________________________________________________________________________________


