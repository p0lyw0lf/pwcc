use proc_macro2::Span as Span2;
use proc_macro2::TokenStream as TokenStream2;
use quote::ToTokens;
use quote::TokenStreamExt;
use quote::quote;
use syn::Ident;

use crate::emitter::BodyEmitter;
use crate::nodes::ANodes;
use crate::nodes::AVariant;

/// Emits a module `prefix` (visit), with functions `prefix_*` (visit_*) for a trait `trait_name`
/// (Visit), for reference types `ref_ty` (&'ast), using `associated_method` (foldl_impl) to map
/// inside fields.
pub(super) struct Emitter<'a> {
    pub prefix: &'a str,
    pub trait_name: &'a str,
    pub ref_ty: TokenStream2,
    pub associated_method: Ident,
    pub has_lifetime: bool,
}

impl<'a> Emitter<'a> {
    /// Converts a type name like "TypeName" into something like "visit_type_name"
    fn to_method(&self, ty: &Ident) -> Ident {
        let type_name = ty.to_string();
        let mut out = String::with_capacity(self.prefix.len() + 1 + type_name.len());
        out.push_str(self.prefix);
        let mut last_end = 0;
        for (start, c) in type_name.match_indices(|c| char::is_ascii_uppercase(&c)) {
            out.push_str(unsafe { type_name.get_unchecked(last_end..start) });
            out.push('_');
            out.push_str(&c.to_ascii_lowercase());
            last_end = start + c.len();
        }
        out.push_str(unsafe { type_name.get_unchecked(last_end..type_name.len()) });
        Ident::new(&out, Span2::call_site())
    }

    /// Converts a type name like "TypeName" into 3 identifiers needed for doing recursion:
    ///
    /// + "visit_type_name_pre"
    /// + "visit_type_name"
    /// + "visit_type_name_post"
    ///
    /// The middle one is the one that will actually run the recursion, and the other ones are the
    /// only ones that should be overridden by implementors (for composability).
    fn to_methods(&self, ty: &Ident) -> (Ident, Ident) {
        let prefix = self.to_method(ty);
        let make_ident =
            |suffix: &str| Ident::new(&format!("{prefix}_{suffix}"), Span2::call_site());
        (make_ident("pre"), make_ident("post"))
    }

    /// The base name of the trait that external types will implement.
    fn trait_name(&self) -> TokenStream2 {
        let trait_name = &Ident::new(self.trait_name, Span2::call_site());
        if self.has_lifetime {
            quote! { #trait_name<'ast> }
        } else {
            trait_name.to_token_stream()
        }
    }

    /// Used to add helper functions to the trait, without allowing implementors to override them.
    fn extension_trait_name(&self) -> TokenStream2 {
        let extension_trait_name =
            &Ident::new(&format!("{}Ext", self.trait_name), Span2::call_site());
        if self.has_lifetime {
            quote! { #extension_trait_name<'ast> }
        } else {
            extension_trait_name.to_token_stream()
        }
    }

    fn generics(&self, extra: impl ToTokens) -> TokenStream2 {
        if self.has_lifetime {
            quote! { <'ast, FunctionalMacros, #extra> }
        } else {
            quote! { <FunctionalMacros, #extra> }
        }
    }

    /// Given the set of nodes, emits a definition for the Visit trait.
    fn emit_trait<'ast>(&self, nodes: &ANodes<'ast>) -> TokenStream2 {
        let mut body = TokenStream2::new();
        let ref_ty = &self.ref_ty;

        for node in nodes.values() {
            let ident = &node.ident();
            let (impl_generics, ty_generics, where_clause) = node.generics().split_for_impl();
            let (pre, post) = self.to_methods(ident);

            body.append_all(quote! {
                fn #pre #impl_generics (&mut self, _node: #ref_ty #ident #ty_generics) #where_clause {}
                fn #post #impl_generics (&mut self, _node: #ref_ty #ident #ty_generics) #where_clause {}
            });
        }

        let trait_name = self.trait_name();
        quote! {
            pub trait #trait_name {
                #body
            }
        }
    }

    fn emit_extension<'ast>(&self, nodes: &ANodes<'ast>) -> TokenStream2 {
        let trait_name = self.trait_name();
        let extension_trait_name = self.extension_trait_name();
        let generics = self.generics(TokenStream2::new());

        let recur_impl = self.emit_extension_recur(nodes);
        let (chain_def, chain_impl) = self.emit_extension_chain(nodes);

        quote! {
            mod private {
                pub trait Sealed {}
            }

            pub trait #extension_trait_name: #trait_name + private::Sealed {
                #recur_impl
                #chain_def
            }

            #chain_impl

            impl #generics private::Sealed for FunctionalMacros where FunctionalMacros: #trait_name {}
            impl #generics #extension_trait_name for FunctionalMacros where FunctionalMacros: #trait_name {}
        }
    }

    /// Given the set of nodes, emits all the `visit_*` functions needed to implement the Visit trait.
    fn emit_extension_recur<'ast>(&self, nodes: &ANodes<'ast>) -> TokenStream2 {
        let mut out = TokenStream2::new();
        let ref_ty = &self.ref_ty;

        for node in nodes.values() {
            let ident = &node.ident();
            let (_, ty_generics, where_clause) = node.generics().split_for_impl();
            let method = self.to_method(ident);
            let (pre, post) = self.to_methods(ident);

            let body = self.emit_body(quote! { node }, node, &());

            out.append_all(quote! {
                #[allow(unused_mut, unused_variables)]
                fn #method (mut self: &mut Self, node: #ref_ty #ident #ty_generics) #where_clause {
                    self.#pre(node);
                    #body
                    self.#post(node);
                }
            });
        }

        out
    }

    /// Given the set of nodes, emit a helper function that allows for chaining of different
    /// visitors.
    fn emit_extension_chain<'ast>(&self, nodes: &ANodes<'ast>) -> (TokenStream2, TokenStream2) {
        let trait_name = self.trait_name();
        let def = quote! {
            fn chain<FunctionalMacros2: #trait_name>(self, other: FunctionalMacros2) -> Tuple<Self, FunctionalMacros2>
            where
                Self: Sized
            {
                Tuple {
                    fst: self,
                    snd: other,
                }
            }
        };

        let mut body = TokenStream2::new();
        let ref_ty = &self.ref_ty;

        for node in nodes.values() {
            let ident = &node.ident();
            let (impl_generics, ty_generics, where_clause) = node.generics().split_for_impl();
            let (pre, post) = self.to_methods(ident);
            body.append_all(quote! {
                fn #pre #impl_generics (&mut self, node: #ref_ty #ident #ty_generics) #where_clause {
                    self.fst.#pre(node);
                    self.snd.#pre(node);
                }
                fn #post #impl_generics (&mut self, node: #ref_ty #ident #ty_generics) #where_clause {
                    self.fst.#post(node);
                    self.snd.#post(node);
                }
            });
        }

        let generics = self.generics(quote! { FunctionalMacros2 });

        let r#impl = quote! {
            impl #generics #trait_name for Tuple<FunctionalMacros, FunctionalMacros2>
            where
                FunctionalMacros: #trait_name,
                FunctionalMacros2: #trait_name,
            {
                #body
            }
        };

        (def, r#impl)
    }

    pub fn emit<'ast>(&self, nodes: &ANodes<'ast>) -> TokenStream2 {
        let prefix = Ident::new(self.prefix, Span2::call_site());
        let def_trait = self.emit_trait(nodes);
        let def_extension = self.emit_extension(nodes);

        quote! {
            pub mod #prefix {
                use super::*;
                #def_trait
                #def_extension
            }
        }
    }
}

impl<'ast> BodyEmitter<'ast> for Emitter<'_> {
    type Context = ();
    fn emit_variant_body(&self, variant: &AVariant<'ast>, _: &(), _in_enum: bool) -> TokenStream2 {
        let mut out = TokenStream2::new();
        let associated_method = &self.associated_method;

        for field in variant.fields.iter() {
            let field_ident = &field.ident;
            for ty in field.tys.iter() {
                let method = self.to_method(ty.ident);
                // It's a little strange, but it works! We do need something to go into wrapper
                // types like Box and Option, so this is that.
                out.append_all(quote! {
                    self = #field_ident.#associated_method(&mut |v: &mut Self, n| { v.#method(n); v }, self, RecursiveCall::None);
                });
            }
        }

        out
    }
}

pub fn emit<'ast>(nodes: &ANodes<'ast>) -> TokenStream2 {
    Emitter {
        prefix: "visit",
        trait_name: "Visit",
        ref_ty: quote! { &'ast },
        associated_method: Ident::new("foldl_impl", Span2::call_site()),
        has_lifetime: true,
    }
    .emit(nodes)
}
